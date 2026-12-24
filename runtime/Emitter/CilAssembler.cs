namespace DotCL.Emitter;

/// <summary>
/// Emit-free half of CilAssembler: the function registry, constant pool, and
/// runtime-code-generation guards. This half compiles on every target,
/// including netstandard2.0, where it has no dependency on
/// System.Reflection.Emit. The IL-emitting half lives in CilAssembler.Emit.cs
/// (Compile Remove'd on netstandard2.0). A precompiled .fasl image, already
/// IL, reaches GetFunction*/RegisterFunction*/GetConstant here at load/run
/// time without ever touching the emitter.
/// </summary>
public partial class CilAssembler
{
    // Function registry is per-symbol (sym.Function / sym.SetfFunction).
    // The former flat `_functions` ConcurrentDictionary was removed;
    // Startup.Sym(name).Function is now the sole source of truth.

    // Constant pool for non-inline literals. Stored as a raw object[] so
    // indexed reads are lock-free (one volatile load of the array reference
    // then a plain array access). Additions go through AddConstant which
    // copy-on-writes a new array under _constantsLock.
    private static object[] _constants = Array.Empty<object>();
    private static int _constantsSize;
    private static readonly object _constantsLock = new();

    // --- Per-compilation-unit constant store for closure DynamicMethods ---
    //
    // Closure inner-lambda DynamicMethods used to go into the global _constants
    // pool (via AddConstant) and were rooted forever, so the unmanaged JIT code
    // behind each one never freed: the dominant RSS driver on large loads
    // (Coalton / SBCL XC). The fix routes those DMs through a store keyed by the
    // compilation unit (one AssembleAndRunSingle = one unit) so a later phase can
    // make whole units collectible once the enclosing compiled function is
    // unreachable.
    //
    // S3 is the scaffolding only: the unit store is a permanent global root
    // (entries are never removed), so this is behavior-equivalent to the old
    // global pool: a pure refactor whose acceptance test is zero regression and
    // an unchanged dynamic-method count from dotcl:emit-pool-stats. S4 makes the
    // store collectible.
    //
    // The map holds each unit's closure-DM list only *weakly* : the
    // strong owners are the LispFunctions that can call MakeClosure into that
    // unit (the enclosing defun/lambda and the closures it builds: they pin the
    // holder via LispFunction.RetainUnit), plus AssembleAndRunSingle's own local
    // for the duration of the unit's first run. Once all of those die, the holder
    // (a List<object>) is collected, its DynamicMethods become unreferenced, and
    // the unmanaged JIT code behind them frees: the RSS leak.
    //
    // Concurrency: a unit's list is appended only during that unit's assembly
    // walk (single-threaded: Assemble emits IL, it does not run Lisp), and the
    // unit's MakeClosure calls cannot execute until after that IL is created, so
    // the list is frozen by the time any reader touches it. The map is a
    // ConcurrentDictionary so a runtime thread building a closure can read while
    // another thread compiles a *different* unit.
    private static readonly System.Collections.Concurrent.ConcurrentDictionary<int, WeakReference<List<object>>> _unitStore = new();
    private static int _nextUnitId;
    private static int _unitRegistrations;

    // The compilation unit being assembled on this thread. The holder collects
    // the unit's closure body DMs; both are set only during the IL walk (which
    // never runs Lisp) and restored after, so a re-entrant assembly triggered by
    // the toplevel form's execution gets its own unit. Declared here (emit-free
    // half) so AddConstant, which roots parent functions, can pin the holder
    // onto them; the field is plain data and is harmless on netstandard2.0 where
    // the emit half is compiled out.
    [ThreadStatic] internal static int _currentUnitId;
    [ThreadStatic] internal static List<object>? _currentUnitDms;

    /// <summary>Append a closure body DynamicMethod to the unit being assembled
    /// and return its index within that unit. The (unitId, index) pair is baked
    /// into the MakeClosure call.</summary>
    internal static int AddUnitConstant(object value)
    {
        var holder = _currentUnitDms!;
        int idx = holder.Count;
        holder.Add(value);
        return idx;
    }

    /// <summary>Allocate a fresh compilation-unit id. Called once per
    /// AssembleAndRunSingle; the id is baked into the unit's MakeClosure call
    /// sites as a literal so closures resolve their body DM at runtime.</summary>
    internal static int BeginUnit() => System.Threading.Interlocked.Increment(ref _nextUnitId);

    /// <summary>Publish a unit's holder into the weak map so MakeClosure can
    /// resolve it by id at runtime. Called once, after the unit is assembled,
    /// only when it actually produced closure DMs. Opportunistically prunes map
    /// entries whose holder has already been collected.</summary>
    internal static void RegisterUnit(int unitId, List<object> holder)
    {
        _unitStore[unitId] = new WeakReference<List<object>>(holder);
        if ((System.Threading.Interlocked.Increment(ref _unitRegistrations) & 1023) == 0)
            PruneDeadUnits();
    }

    private static void PruneDeadUnits()
    {
        foreach (var kv in _unitStore)
            if (!kv.Value.TryGetTarget(out _))
                ((System.Collections.Generic.ICollection<System.Collections.Generic.KeyValuePair<int, WeakReference<List<object>>>>)_unitStore)
                    .Remove(kv);
    }

    /// <summary>Resolve a unit's live holder, or null if it has been collected
    /// (which only happens once no function can still call into it).</summary>
    internal static List<object>? TryGetUnitHolder(int unitId) =>
        _unitStore.TryGetValue(unitId, out var wr) && wr.TryGetTarget(out var holder) ? holder : null;

    /// <summary>Load a unit-scoped constant (e.g. a MAKE-FUNCTION lambda object)
    /// from emitted IL: the per-unit, collectible counterpart of GetConstant.
    /// The holder is live whenever this runs: the loading code either runs once
    /// under AssembleAndRunSingle's GC.KeepAlive, or is a rooted function that
    /// pins the holder via RetainUnit.
    /// Not inlined: the callers are in-memory methods, JIT-compiled with full
    /// optimization on first call, and inlining the unit table lookup into each
    /// of them cost more JIT time than the call it saves.</summary>
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
    public static object GetUnitConstant(int unitId, int index) =>
        (TryGetUnitHolder(unitId)
            ?? throw new LispErrorException(new LispProgramError(
                "internal: compilation-unit constant was collected while still loadable")))
        [index];

    /// <summary>Precompiled-only mode: when true, any attempt to generate code at
    /// runtime (eval/compile of compound forms, dotnet:define-class, native FFI
    /// thunks) throws instead of emitting. Lets a host run a precompiled-only
    /// image and fail loudly if something tries to JIT: the same constraint an
    /// AOT/IL2CPP target imposes. Running already-compiled code is unaffected.</summary>
    public static bool PrecompiledOnly;

    /// <summary>Throws if <see cref="PrecompiledOnly"/> is set. Call at runtime
    /// code-generation entry points.</summary>
    internal static void EnsureEmitAllowed(string what)
    {
        if (PrecompiledOnly)
            throw new LispErrorException(new LispProgramError(
                $"precompiled-only mode (dotcl:precompiled-only): {what} requires runtime " +
                "code generation, which is disabled; only precompiled code can run here"));
#if NET5_0_OR_GREATER
        // The build has an emitter but the HOST forbids using it: a NativeAOT
        // publish, or `dotnet run app.cs`, whose file-based-app defaults turn
        // dynamic code off. Reflection.Emit answers that with a raw
        // PlatformNotSupportedException from inside AssemblyBuilder, which names
        // neither the Lisp form nor anything the caller can act on.
        if (!System.Runtime.CompilerServices.RuntimeFeature.IsDynamicCodeSupported)
            throw new LispErrorException(new LispProgramError(
                $"{what} requires runtime code generation, which this host does not " +
                "support (a NativeAOT publish, or a file-based app -- `dotnet run app.cs` " +
                "disables dynamic code unless the file says #:property PublishAot=false). " +
                "Precompiled .fasl code runs here; new code cannot be compiled"));
#endif
    }

    // --- Public API ---

    public static LispObject AssembleAndRun(LispObject instrList)
    {
#if DOTCL_EMIT
        // Check for :toplevel-boundary markers: split and run each segment
        // individually so that defvar values are available for subsequent
        // macro expansion within the same eval-when block.
        var segments = SplitAtBoundaries(instrList);
        if (segments != null)
        {
            LispObject result = Nil.Instance;
            foreach (var segment in segments)
                result = AssembleAndRunSingle(segment);
            return result;
        }
        return AssembleAndRunSingle(instrList);
#else
        throw new LispErrorException(new LispProgramError(
            "this runtime was built without System.Reflection.Emit; eval/compile of new " +
            "code is unavailable; only precompiled .fasl code can run here"));
#endif
    }

    /// <summary>
    /// Parse a "(SETF NAME)" flat function name. compile-named-call emits
    /// (:ldstr "(SETF NAME)") (:call "CilAssembler.GetFunction") for non-symbol
    /// names like (setf foo); after removing the _functions fallback these must
    /// route to SetfFunction explicitly.
    /// </summary>
    private static bool TryParseSetfName(string name, out string targetName)
    {
        if (name.StartsWith("(SETF ", StringComparison.Ordinal) && name.EndsWith(")", System.StringComparison.Ordinal))
        {
            targetName = name.Substring(6, name.Length - 7);
            return true;
        }
        targetName = "";
        return false;
    }

    /// <summary>
    /// True when a mangled function-name string denotes a compound name;
    /// "(SETF X)", "(CAS X)", etc.: which registers on a target symbol's slot
    /// rather than as an ordinary symbol-function. Such names both start with
    /// '(' and end with ')'. A plain symbol whose print-name merely starts with
    /// '(' (e.g. SB-FORMAT::|(-COMPILER|, the ~( format directive handler) is NOT
    /// compound and must register on its own symbol like any other DEFUN; using
    /// StartsWith("(") alone silently dropped its registration.
    /// </summary>
    internal static bool IsCompoundFunctionName(string name) =>
        name.Length >= 2 && name[0] == '(' && name[name.Length - 1] == ')';

    /// <summary>Build the (SETF name) function-name list for LispUndefinedFunction.</summary>
    private static Cons SetfNameCons(Symbol targetSym) =>
        new Cons(Startup.Sym("SETF"), new Cons(targetSym, Nil.Instance));

    /// <summary>
    /// Cross-package bridge for plain function lookup: search dotcl's own packages
    /// (Package.IsBridgeSource) for a same-named symbol whose Function slot is set;
    /// replaces the old _functions flat table. A library's package is never
    /// asked, so an undefined function stays undefined instead of silently
    /// resolving to an unrelated same-named one. The symbol's home package is
    /// skipped (its own Function slot was already checked by the caller). The hit
    /// is never written back to sym.Function: caching it there would make the
    /// caller's symbol permanently FBOUNDP to a function it does not name, which
    /// is how a later DEFGENERIC on that symbol came to warn about "redefining an
    /// ordinary function". Returns null if no package has the function.
    /// </summary>
    internal static LispFunction? FindFunctionAcrossPackages(Symbol sym, bool skipStandardNames = false)
    {
        foreach (var pkg in Package.AllPackages)
        {
            if (pkg == sym.HomePackage || !pkg.IsBridgeSource) continue;
            var (other, status) = pkg.FindSymbol(sym.Name);
            // A name that COMMON-LISP exports is the standard operator and no other: QQ::CAR of a
            // package that does not use COMMON-LISP is not CL:CAR.
            if (skipStandardNames && status != SymbolStatus.None && ReferenceEquals(other.HomePackage, Startup.CL)
                && Startup.CL.IsExternalSymbol(other.Name)) continue;
            if (status != SymbolStatus.None && other.Function is LispFunction otherFn)
            {
                if (Startup.TraceBridge)
                    Console.Error.WriteLine($"[FnAcross bridge] {sym.HomePackage?.Name}::{sym.Name} -> {pkg.Name}::{sym.Name}");
                return otherFn;
            }
        }
        return null;
    }

    /// <summary>
    /// The symbol NAME names in the package the current form is being defined in.
    /// The :defmethod path registers a function on NAME interned in *PACKAGE*
    /// (see HandleDefmethod), which for a mangled uninterned name, the
    /// "(SETF G123)" that DEFUN of (setf #:g) produces, is neither CL nor
    /// DOTCL-INTERNAL, the only packages Startup.Sym consults. The string-based
    /// lookups below have to mirror the registration or the uninterned-fixup
    /// round trip cannot find what it just registered. Returns null if *PACKAGE*
    /// is unavailable or has no such symbol.
    /// </summary>
    private static Symbol? FindInDefiningPackage(string name)
    {
        if (DynamicBindings.Get(Startup.Sym("*PACKAGE*")) is not Package cur) return null;
        var (sym, status) = cur.FindSymbol(name);
        return status == SymbolStatus.None ? null : sym;
    }

    /// <summary>
    /// Cross-package bridge for (SETF name) lookup: search dotcl's own packages
    /// (Package.IsBridgeSource) for a symbol by this name with SetfFunction set,
    /// since the defun may have been registered in a package other than CL or
    /// DOTCL-INTERNAL. Unlike the plain bridge, the symbol's own package is not
    /// skipped. The hit is never cached. Returns null if not found.
    /// </summary>
    private static LispFunction? FindSetfFunctionAcrossPackages(string targetName)
    {
        foreach (var pkg in Package.AllPackages)
        {
            if (!pkg.IsBridgeSource) continue;
            var (other, status) = pkg.FindSymbol(targetName);
            if (status != SymbolStatus.None && other.SetfFunction is LispFunction setfFn)
            {
                if (Startup.TraceBridge)
                    Console.Error.WriteLine($"[SetfAcross bridge] (SETF {targetName}) -> {pkg.Name}");
                return setfFn;
            }
        }
        return null;
    }

    public static LispFunction GetFunction(string name)
    {
        // (SETF NAME) form: look up SetfFunction on the target symbol.
        if (TryParseSetfName(name, out var targetName))
        {
            // Try current-package symbol first
            var targetSym = Startup.Sym(targetName);
            if (targetSym.SetfFunction is LispFunction setfFn0) return setfFn0;
            if (FindInDefiningPackage(targetName) is Symbol defSym
                && defSym.SetfFunction is LispFunction setfFnPkg) return setfFnPkg;
            if (FindSetfFunctionAcrossPackages(targetName) is LispFunction setfFn) return setfFn;
            return Runtime.UndefinedFunctionError(SetfNameCons(targetSym));
        }
        var sym = Startup.Sym(name);
        if (sym.Function is LispFunction symFn) return symFn;
        if (FindInDefiningPackage(name) is Symbol pkgSym
            && pkgSym.Function is LispFunction pkgFn) return pkgFn;
        // Cross-package bridge: uninterned-fixup calls this during FASL loading when
        // *PACKAGE* may differ from the package where the function was registered
        // (e.g. LEXICAL-CONTEXTS vs DOTCL-INTERNAL). Searches dotcl's own packages
        // only, same as CoerceToFunction. Note: sym.Name == name here
        // (Startup.Sym resolves by exact name, no transformation).
        if (FindFunctionAcrossPackages(sym) is LispFunction otherFn)
            return otherFn;
        return Runtime.UndefinedFunctionError(sym);
    }

    /// <summary>
    /// Symbol-based function lookup: authoritative for package-qualified
    /// compiled calls. Returns sym.Function or signals UNDEFINED-FUNCTION.
    /// Unqualified compiled calls resolve via Startup.Sym's bare-name bridge
    /// at symbol-resolution time (emit :load-sym), so sym.Function is already
    /// the registered function when reached here. The cross-package bridge
    /// (FindFunctionAcrossPackages) is NOT applied here: a package-qualified
    /// call to an unbound symbol is undefined (matches SBCL semantics).
    /// </summary>
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static LispFunction GetFunctionBySymbol(Symbol sym)
        => sym._callee ?? ThrowUndefinedFunction(sym);

    public static bool IsSameFileFunction(Symbol sym, LispFunction? fn)
        => fn != null && ReferenceEquals(sym._callee, fn);

    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
    private static LispFunction ThrowUndefinedFunction(Symbol sym) =>
        Runtime.UndefinedFunctionError(sym);

    /// <summary>Symbol-based setf function lookup: sym.SetfFunction is authoritative.</summary>
    public static LispFunction GetSetfFunctionBySymbol(Symbol sym)
    {
        if (sym.SetfFunction is LispFunction setfFn) return setfFn;
        // Fallback: check GF registry in case sym.SetfFunction was not set but the GF
        // was registered via RegisterGF (can happen when cil-out.sil is generated by
        // an older dotcl host that produces slightly different DEFGENERIC output).
        var setfName = SetfNameCons(sym);
        if (Runtime.FindGF(setfName) is LispFunction gfFn)
        {
            sym.SetfFunction = gfFn; // cache for subsequent lookups
            return gfFn;
        }
        return Runtime.UndefinedFunctionError(setfName);
    }

    /// <summary>
    /// Try to get a function without signaling any conditions.
    /// Returns null if not found. Safe to call even with active handler-binds.
    /// </summary>
    public static LispFunction? TryGetFunction(string name)
    {
        if (TryParseSetfName(name, out var targetName))
        {
            if (Startup.Sym(targetName).SetfFunction is LispFunction fn) return fn;
            return FindSetfFunctionAcrossPackages(targetName);
        }
        // Plain names deliberately check only sym.Function: no cross-package
        // search (historical asymmetry with GetFunction, preserved as-is).
        return Startup.Sym(name).Function as LispFunction;
    }

    public static void UnregisterFunction(string name)
    {
        Startup.Sym(name).Function = null;
    }

    /// <summary>Register a function on a specific Symbol object (package-aware).</summary>
    public static void RegisterFunctionOnSymbol(Symbol sym, LispFunction fn)
    {
        // GenericFunctions may replace CL symbols (e.g. for gray-streams wrapping).
        // The DEFGENERIC macro already warns when replacing a CL standard function.
        if (fn is not GenericFunction)
            Runtime.CheckPackageLock(sym, "DEFUN");
        Runtime.ForgetMacroOnFunctionDefinition(sym);
        sym.Function = fn;
    }

    /// <summary>
    /// Package-aware function registration that protects inherited CL symbols.
    /// If the symbol's home package is CL but defPkg is different, skip function slot update
    /// (a foreign-package defun must not overwrite an inherited CL symbol).
    /// </summary>
    public static void RegisterFunctionOnSymbolGuarded(Symbol sym, LispFunction fn, string defPkg)
    {
        Runtime.CheckPackageLock(sym, "DEFUN");
        var homePkg = sym.HomePackage;
        bool isForeignCL = homePkg != null && homePkg.Name != defPkg
            && homePkg.Name == "COMMON-LISP";
        // Both branches set sym.Function so the current symbol reference dispatches
        // correctly. The "isForeignCL" case used to skip the flat-table write to
        // protect host built-ins; with sym.Function as the sole source, the guard
        // is implicit (the CL symbol still has its own Function slot intact).
        Runtime.ForgetMacroOnFunctionDefinition(sym);
        sym.Function = fn;
    }

    /// <summary>
    /// Register a (setf name) function on the target Symbol object.
    /// sym.SetfFunction is authoritative storage.
    /// </summary>
    public static void RegisterSetfFunctionOnSymbol(Symbol sym, LispFunction fn)
    {
        sym.SetfFunction = fn;
    }

    public static void RegisterFunction(string name, LispFunction fn)
    {
        // Anonymous C# builtins have no Name (that field also drives the InvokeSlow
        // frame push); remember the registered name for the InvokeSlow statistics so
        // they are attributed per symbol rather than per registration method.
        fn.StatsName ??= name;
        // Handle (SETF NAME) functions: register on the target symbol's SetfFunction
        // slot so that #'(setf name) / GetSetfFunctionBySymbol can find them.
        if (name.StartsWith("(SETF ", StringComparison.Ordinal) && name.EndsWith(")", System.StringComparison.Ordinal))
        {
            var targetName = name.Substring(6, name.Length - 7);
            var targetSym = Startup.Sym(targetName);
            targetSym.SetfFunction = fn;
            return;
        }
        // Use bridge-free lookup: only CL + DOTCL-INTERNAL.
        // Prevents RegisterFunction from silently overwriting another package's
        // Function slot via the cross-package bridge.
        var checkedSym = Startup.SymForRegistration(name);
        Runtime.CheckPackageLock(checkedSym, "DEFUN");  // may throw if locked
        checkedSym.Function = fn;
    }

    // Pool slots for package-qualified symbols, keyed by the symbol itself. A
    // symbol is interned and immortal, so every site naming it can share one
    // slot -- and must: giving each site its own slot made redefining a function
    // grow the pool once per definition (the regression the collectible unit
    // store was introduced for), while the object being pointed at was already
    // permanent.
    private static readonly Dictionary<Symbol, int> _symbolConstantIndex = new();

    internal static int AddSymbolConstant(Symbol sym)
    {
        lock (_constantsLock)
        {
            if (_symbolConstantIndex.TryGetValue(sym, out var idx)) return idx;
        }
        int added = AddConstant(sym);
        lock (_constantsLock)
        {
            // Racing threads may both have added one; keep the first.
            if (_symbolConstantIndex.TryGetValue(sym, out var existing)) return existing;
            _symbolConstantIndex[sym] = added;
            return added;
        }
    }

    // Name-keyed resolve caches (SymSite / SymFnSite) hold no per-site state,
    // so one pool slot per (name, package) serves every site.
    private static Dictionary<(string, string?), int>? _lz__symSiteIndex;
    private static Dictionary<(string, string?), int> _symSiteIndex => System.Threading.Volatile.Read(ref _lz__symSiteIndex) ?? System.Threading.Interlocked.CompareExchange(ref _lz__symSiteIndex, new(), null) ?? _lz__symSiteIndex!;
    private static Dictionary<(string, string?), int>? _lz__symFnSiteIndex;
    private static Dictionary<(string, string?), int> _symFnSiteIndex => System.Threading.Volatile.Read(ref _lz__symFnSiteIndex) ?? System.Threading.Interlocked.CompareExchange(ref _lz__symFnSiteIndex, new(), null) ?? _lz__symFnSiteIndex!;

    internal static int AddSiteConstant(Dictionary<(string, string?), int> index,
                                        string name, string? pkg, Func<object> make)
    {
        lock (_constantsLock)
        {
            if (index.TryGetValue((name, pkg), out var idx)) return idx;
        }
        int added = AddConstant(make());
        lock (_constantsLock)
        {
            // Racing threads may both have added one; keep the first.
            if (index.TryGetValue((name, pkg), out var existing)) return existing;
            index[(name, pkg)] = added;
            return added;
        }
    }

    // --- Data constants owned by a compilation unit ---
    //
    // A literal (list, string, number, uninterned symbol) or a call-site cache
    // that an in-memory unit loads from the pool is "data": nothing needs it once
    // the unit's code is gone. Such a slot is recorded on the unit's token. The
    // token is attached (ConditionalWeakTable) to every DynamicMethod the unit
    // made, and a delegate keeps its DynamicMethod alive, so the token lives
    // exactly as long as any code of the unit can still run, whichever object
    // (a LispFunction, a bare delegate, a closure) is what keeps that code
    // reachable. When the token is collected its slots are queued, and the next
    // AddConstant that needs a slot clears them and reuses them. Reads are the
    // same indexed array read as before.
    internal sealed class UnitDataToken
    {
        private int[] _slots = new int[8];
        private int _n;
        internal int Count => _n;
        internal void Add(int idx)
        {
            if (_n == _slots.Length) Array.Resize(ref _slots, _n * 2);
            _slots[_n++] = idx;
        }
        ~UnitDataToken()
        {
            if (_n == 0) return;
            var a = new int[_n];
            Array.Copy(_slots, a, _n);
            _deadSlots.Enqueue(a);
        }
    }

    private static readonly System.Collections.Concurrent.ConcurrentQueue<int[]> _deadSlots = new();
    private static readonly Stack<int> _freeSlots = new();
    private static readonly System.Runtime.CompilerServices.ConditionalWeakTable<object, UnitDataToken>
        _dmTokens = new();

    [ThreadStatic] internal static UnitDataToken? _currentToken;
    [ThreadStatic] internal static List<object>? _unitPendingDms;

    /// <summary>Open the data-constant scope of a unit about to be assembled on
    /// this thread. Returns the state to give to EndUnitData.</summary>
    internal static (UnitDataToken? token, List<object>? dms) BeginUnitData()
    {
        var saved = (_currentToken, _unitPendingDms);
        _currentToken = new UnitDataToken();
        _unitPendingDms = new List<object>();
        return saved;
    }

    /// <summary>Close the scope: attach the token to the unit's methods when it
    /// owns any slot, and restore the enclosing scope.</summary>
    internal static void EndUnitData((UnitDataToken? token, List<object>? dms) saved)
    {
        var tok = _currentToken;
        var dms = _unitPendingDms;
        _currentToken = saved.token;
        _unitPendingDms = saved.dms;
        if (tok == null || dms == null || tok.Count == 0) return;
        foreach (var dm in dms) _dmTokens.GetValue(dm, _ => tok);
    }

    /// <summary>AddConstant for a value only the current unit's code reads. Falls
    /// back to the permanent pool when no unit is open, and for values that must
    /// stay (interned symbols, functions).</summary>
    internal static int AddDataConstant(object value)
    {
        // An interned symbol is immortal, so every site naming it shares one slot.
        if (value is Symbol sym && sym.HomePackage != null) return AddSymbolConstant(sym);
        var tok = _currentToken;
        if (tok == null || value is LispFunction)
            return AddConstant(value);
        int idx = AddConstantCore(value, reuse: true);
        tok.Add(idx);
        return idx;
    }

    public static int AddConstant(object value)
    {
        // A function rooted in the global pool (defun re-registration, anonymous
        // lambda) whose body built closures must keep that unit's closure DMs
        // alive as long as it can call MakeClosure into the unit: otherwise the
        // weak unit map would let the holder collect and a later call would fault.
        // This is the single chokepoint every rooted parent function passes
        // through, so retention is set here rather than at each emit site. The
        // closures themselves are pinned in MakeClosure.
        if (value is LispFunction lf && lf.RetainUnit == null
            && _currentUnitDms is { Count: > 0 } holder)
            lf.RetainUnit = holder;
        return AddConstantCore(value, reuse: false);
    }

    private static int AddConstantCore(object value, bool reuse)
    {
        lock (_constantsLock)
        {
            // Slots of collected units go back to the free list here (not in the
            // finalizer, which must not take the lock).
            while (_deadSlots.TryDequeue(out var dead))
                foreach (var d in dead) { _constants[d] = null!; _freeSlots.Push(d); }
            if (reuse && _freeSlots.Count > 0)
            {
                int free = _freeSlots.Pop();
                _constants[free] = value;
                return free;
            }
            int idx = _constantsSize;
            if (idx >= _constants.Length)
            {
                // Copy-on-write grow: allocate new array, copy old, assign.
                // Readers holding an old reference still see a consistent
                // snapshot (old array contents are never mutated, array
                // reference swap is atomic on CLR).
                int newCap = _constants.Length == 0 ? 16 : _constants.Length * 2;
                var grown = new object[newCap];
                Array.Copy(_constants, grown, _constantsSize);
                grown[idx] = value;
                System.Threading.Volatile.Write(ref _constants, grown);
            }
            else
            {
                _constants[idx] = value;
            }
            System.Threading.Volatile.Write(ref _constantsSize, idx + 1);
            return idx;
        }
    }

    // Lock-free indexed read. Takes one volatile load of the array reference
    // (to observe any grow-related swap) and then a plain array access.
    // Reclaims a per-call Monitor acquire on every global function call
    // (LOAD-SYM -> GetConstant), which was a measurable bottleneck.
    [System.Runtime.CompilerServices.MethodImpl(
        System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static object GetConstant(int index) =>
        System.Threading.Volatile.Read(ref _constants)[index];

    /// <summary>GetConstant for an INDEX the emitter added a LispObject at.</summary>
    [System.Runtime.CompilerServices.MethodImpl(
        System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static LispObject GetConstantObject(int index) =>
        System.Runtime.CompilerServices.Unsafe.As<LispObject>(ConstantAt(index));

    /// <summary>GetConstant for an INDEX the emitter added a Symbol at.</summary>
    [System.Runtime.CompilerServices.MethodImpl(
        System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static Symbol GetConstantSymbol(int index) =>
        System.Runtime.CompilerServices.Unsafe.As<Symbol>(ConstantAt(index));

    /// <summary>The symbol of the SymFnSite at INDEX of the constant pool.</summary>
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static Symbol FnSiteSymbol(int index) =>
        System.Runtime.CompilerServices.Unsafe.As<Startup.SymFnSite>(ConstantAt(index)).Resolve();

    // INDEX came from AddConstant, and the pool only grows: no bounds check.
    [System.Runtime.CompilerServices.MethodImpl(
        System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    private static object ConstantAt(int index)
    {
#if NET5_0_OR_GREATER
        return System.Runtime.CompilerServices.Unsafe.Add(
            ref System.Runtime.InteropServices.MemoryMarshal.GetArrayDataReference(
                System.Threading.Volatile.Read(ref _constants)), index);
#else
        return System.Threading.Volatile.Read(ref _constants)[index];
#endif
    }

    /// <summary>How many nodes CollectSharedLiteralNodes has looked at, over the process.
    /// A diagnostic (DOTCL::LITERAL-WALK-COUNT) for a test that the walk stays linear in
    /// the size of what is saved, which a time limit cannot tell on a slow machine.</summary>
    internal static long SharedLiteralVisits;

    /// <summary>Diagnostic snapshot of the global constant pool. Returns
    /// the live entry count, how many are retained DynamicMethods: each roots a
    /// JIT-compiled body whose unmanaged code never frees because the static pool
    /// is never reset: and the remaining data literals. The DynamicMethod count
    /// is the proxy for the off-GC-heap JIT memory that drives RSS growth on large
    /// loads (SBCL XC / Coalton). Used to size the per-compilation-unit pool work.</summary>
    public static (int total, int dynamicMethods, int data) ConstantsPoolStats()
    {
        var arr = System.Threading.Volatile.Read(ref _constants);
        int size = System.Threading.Volatile.Read(ref _constantsSize);
        int dm = 0, freed = 0;
        int unitTotal = 0, unitDm = 0;
#if DOTCL_EMIT
        for (int i = 0; i < size; i++)
        {
            if (arr[i] == null) { freed++; continue; }   // a freed slot
            if (arr[i] is System.Reflection.Emit.DynamicMethod) dm++;
        }
        // Closure body DMs live in the per-unit store, not the global
        // pool. Count the live ones (a weak holder may already be collected) so
        // the dynamic-method total reflects what is still rooted: the figure
        // that should now *fall* when closure-producing functions are dropped.
        foreach (var wr in _unitStore.Values)
        {
            if (!wr.TryGetTarget(out var list)) continue;
            foreach (var v in list)
            {
                unitTotal++;
                if (v is System.Reflection.Emit.DynamicMethod) unitDm++;
            }
        }
#endif
        size -= freed;
        return (size + unitTotal, dm + unitDm, (size - dm) + (unitTotal - unitDm));
    }
}

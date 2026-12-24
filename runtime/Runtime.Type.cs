namespace DotCL;

public static partial class Runtime
{
    // --- Type expanders (registered by deftype) ---
    // A type is named by a symbol, not by a string. The key is the plain name
    // for COMMON-LISP-homed symbols and "PKG::NAME" for every other package
    // (TypeExpanderKey), so each DEFTYPE answers for its own symbol only:
    // - a non-CL deftype whose name matches a built-in type (e.g. SBCL's
    //   host-side SB-XC:COMPLEX -> COMPLEXNUM) shadows the built-in for ITS
    //   symbol only;
    // - a same-named deftype in another package (UIOP's
    //   (deftype timestamp () '(or real boolean))) never answers for an
    //   unrelated symbol such as a user's TIMESTAMP class.
    // Always look up through TryGetTypeExpander(Symbol), never by sym.Name.
    // ConcurrentDictionary: runtime DEFTYPE writes this (TypeExpanders[key]=...) while
    // typep/subtypep/etc. read it (TryGetValue/ContainsKey). A concurrent DEFTYPE on
    // one thread and a type test on another otherwise corrupts a plain Dictionary.
    // All uses are TryGetValue / indexer-set / ContainsKey, which ConcurrentDictionary
    // supports with identical signatures.
    public static readonly System.Collections.Concurrent.ConcurrentDictionary<string, LispObject> TypeExpanders = new();

    public static string TypeExpanderKey(Symbol sym)
        => sym.HomePackage is Package p && p.Name != "COMMON-LISP"
           ? p.Name + "::" + sym.Name : sym.Name;

    public static bool TryGetQualifiedTypeExpander(Symbol sym, out LispObject expander)
    {
        expander = Nil.Instance;
        if (sym.HomePackage is not Package p || p.Name == "COMMON-LISP") return false;
        // For a symbol outside COMMON-LISP the qualified key is TypeExpanderKey's.
        var found = TypeNameInfo(sym).Expander;
        if (found == null) return false;
        expander = found;
        return true;
    }

    /// <summary>The DEFTYPE expander registered for exactly this symbol.</summary>
    public static bool TryGetTypeExpander(Symbol sym, out LispObject expander)
    {
        var found = TypeNameInfo(sym).Expander;
        expander = found ?? Nil.Instance;
        return found != null;
    }

    /// <summary>Bumped by every DEFTYPE registration; invalidates Symbol.TypeMemo.</summary>
    internal static int TypeExpanderEpoch;

    /// <summary>What the type tables say about SYM as a type name, cached on the
    /// symbol. TYPEP asks this for the same symbols on every call, and the
    /// lookup key is a freshly concatenated "PKG::NAME" string. The cache is
    /// dropped when a DEFTYPE is registered or the symbol's home package (or
    /// that package's name) is no longer the one the key was built from.</summary>
    internal static Symbol.TypeNameMemo TypeNameInfo(Symbol sym)
    {
        int epoch = System.Threading.Volatile.Read(ref TypeExpanderEpoch);
        var pkg = sym.HomePackage;
        var pkgName = pkg?.Name;
        var memo = sym.TypeMemo;
        if (memo != null && memo.Epoch == epoch && ReferenceEquals(memo.Package, pkg)
            && ReferenceEquals(memo.PackageName, pkgName))
            return memo;
        TypeExpanders.TryGetValue(TypeExpanderKey(sym), out var expander);
        memo = new Symbol.TypeNameMemo(epoch, pkg, pkgName, expander,
                                       memo?.Builtin ?? IsBuiltinTypeName(sym.Name));
        sym.TypeMemo = memo;
        return memo;
    }

    /// <summary>The expansion of the bare symbol SYM as a type specifier, by its
    /// DEFTYPE expander EXPANDER. Kept with the symbol's type-name memo, so it is
    /// recomputed after any DEFTYPE, and after any change to the class table
    /// (DEFCLASS, DEFSTRUCT, (SETF FIND-CLASS)): an expander may choose its
    /// expansion by whether a class exists. TYPEP of a DEFTYPE'd name otherwise
    /// calls the expander on every test.</summary>
    internal static LispObject ExpandTypeSymbol(Symbol sym, LispObject expander)
    {
        var memo = TypeNameInfo(sym);
        if (!ReferenceEquals(memo.Expander, expander)) return Funcall(expander);
        int ce = System.Threading.Volatile.Read(ref ClassRegistry.Epoch);
        var cached = memo.Expansion;
        if (cached != null && cached.ClassEpoch == ce) return cached.Expansion;
        var expansion = Funcall(expander);
        memo.Expansion = new Symbol.ExpansionMemo(expansion, ce);
        return expansion;
    }

    /// <summary>IsBuiltinTypeName of the symbol's name, cached on the symbol.</summary>
    internal static bool IsBuiltinTypeSymbol(Symbol sym) => TypeNameInfo(sym).Builtin;

    /// <summary>
    /// Type names dotcl adds beyond CL, which the compiler gates on symbol
    /// identity (see the DOTCL package check in KnownTypeNameP).
    /// </summary>
    private static readonly HashSet<string> DotclExtensionTypeNames =
        new HashSet<string> { "DECIMAL", "WEAK-POINTER" };

    /// <summary>
    /// (dotcl:known-type-name-p symbol): NIL if SYMBOL names no type, else a
    /// keyword saying HOW it is known:
    ///   :DEFTYPE  a DEFTYPE expander registered for this exact symbol
    ///   :BUILTIN  a built-in type name: matched by NAME, so a same-named
    ///             symbol from any package answers here
    ///   :CLASS    a class
    ///
    /// Mirrors the order CType.ParseSymbol resolves a symbol specifier in, so a
    /// NIL answer means exactly "ParseSymbol falls back to an opaque NamedType";
    /// a declaration the compiler then drops on the floor without a word.
    ///
    /// The distinction between :DEFTYPE/:CLASS (identity) and :BUILTIN
    /// (name) is what lets a caller notice that e.g. CL-USER::DECIMAL satisfies
    /// TYPEP by name while the compiler's declaration-driven decimal
    /// arithmetic, which is keyed on the DOTCL symbol, will not fire.
    /// </summary>
    public static LispObject KnownTypeNameP(LispObject[] args)
    {
        if (args.Length < 1) return Nil.Instance;
        // T and NIL are type specifiers but are not Symbols in this object model.
        if (args[0] is T || args[0] is Nil) return Startup.Keyword("BUILTIN");
        if (args[0] is not Symbol sym) return Nil.Instance;
        var name = sym.Name;
        if (TryGetQualifiedTypeExpander(sym, out _)) return Startup.Keyword("DEFTYPE");
        // dotcl's own extension types are identity-gated. TYPEP matches built-in
        // names by name, so CL-USER::DECIMAL passes (typep x 'decimal): but the
        // compiler's declaration-driven native paths key on the DOTCL symbol, so
        // a declaration written with any other same-named symbol buys nothing.
        // Answering NIL here is what lets a caller say so instead of the
        // declaration disappearing without a word.
        if (DotclExtensionTypeNames.Contains(name))
            return sym.HomePackage is Package hp && hp.Name == "DOTCL"
                ? Startup.Keyword("BUILTIN") : Nil.Instance;
        if (IsBuiltinTypeName(name) || name == "T" || name == "NIL" || name == "*")
            return Startup.Keyword("BUILTIN");
        if (TryGetTypeExpander(sym, out _)) return Startup.Keyword("DEFTYPE");
        if (FindClassOrNil(sym) is LispClass)
            return Startup.Keyword("CLASS");
        // A class a DEFCLASS earlier in the file being compiled names: COMPILE-FILE
        // does not create it, but CLHS DEFCLASS has the name recognized as a type
        // for the declarations after it.
        if (FindCompileTimeClass(sym) is LispClass)
            return Startup.Keyword("CLASS");
        return Nil.Instance;
    }

    // --- Typep ---

    public static bool IsTrueTypep(LispObject obj, LispObject typeSpec)
    {
        // TYPEP, answered as a bool and with the structure test made once.
        if (LispStruct.TryAs(obj, out var st) && ReferenceEquals(st.TypeName, typeSpec)) return true;
        if (typeSpec is Symbol sym && SymbolTypeTest(sym) is { } test) return test.Test(obj);
        if (typeSpec is Cons cs && ConsSpecTest(cs) is { } ctest) return ctest.Test(obj);
        return TypepGeneral(obj, typeSpec) is not Nil;
    }

    /// <summary>Whether a generic function object is one because its class says so.
    /// A funcallable instance of a user class shares the representation without being
    /// a generic function; its StoredClass is that user class.</summary>
    private static bool IsGenericFunctionClass(GenericFunction gf)
    {
        if (gf.StoredClass is not { } cls) return true;
        foreach (var c in cls.ClassPrecedenceList)
            if (c.Name.Name == "GENERIC-FUNCTION") return true;
        return false;
    }

    // True for (FUNCTION), (FUNCTION *), (FUNCTION * *), (FUNCTION (&REST T) *), (FUNCTION * T) ...:
    // an argument list that is * or (&rest t), and a value type that is * or T.
    private static bool IsUnconstrainedFunctionType(Cons compound)
    {
        static bool Wild(LispObject o) => o is Symbol { Name: "*" } || o is T;
        var rest = compound.Cdr;
        if (rest is Nil) return true;
        if (rest is not Cons c1) return false;
        var args = c1.Car;
        bool argsWild = args is Symbol { Name: "*" }
            || (args is Cons ac && ac.Car is Symbol { Name: "&REST" } && ac.Cdr is Cons ac2 && ac2.Car is T && ac2.Cdr is Nil);
        if (!argsWild) return false;
        if (c1.Cdr is Nil) return true;
        return c1.Cdr is Cons c2 && Wild(c2.Car) && c2.Cdr is Nil;
    }

    public static LispObject Typep(LispObject obj, LispObject typeSpec)
    {
        if (LispStruct.TryAs(obj, out var st) && ReferenceEquals(st.TypeName, typeSpec)) return T.Instance;
        if (typeSpec is Symbol sym && SymbolTypeTest(sym) is { } test)
            return test.Test(obj) ? T.Instance : Nil.Instance;
        if (typeSpec is Cons cs && ConsSpecTest(cs) is { } ctest)
            return ctest.Test(obj) ? T.Instance : Nil.Instance;
        return TypepGeneral(obj, typeSpec);
    }

    // A compound specifier written in the code ((SIMPLE-ARRAY (UNSIGNED-BYTE 8) (81)),
    // (INTEGER 0 80), (OR NULL FOO)) is the same constant cons at every call of its
    // site. TYPEP used to interpret it from the cons each time (about 120 ns and 230 B
    // for the array specifier above); its test is built once per cons instead. The
    // tests of BuildTypeTest read the class and DEFTYPE tables at test time or carry
    // their epochs, so one built from a cons stays right. A specifier only the
    // general TYPEP can answer is remembered as such (null) and takes that path.
    private static readonly System.Runtime.CompilerServices.ConditionalWeakTable<Cons, SpecTestBox> s_consSpecTests = new();
    // The key is the cons, but a specifier built with LIST can be written into later (SETF of a bound, NCONC on a
    // MEMBER), so a test is used only while the conses it was built from still hold what they held.
    private sealed class SpecTestBox { internal volatile SpecTestEntry? Entry; }

    // What every cons of a specifier held when something was derived from it.
    internal sealed class ConsTreeSnapshot
    {
        // The most conses a snapshot covers.
        private const int MaxConses = 4096;
        private readonly Cons[] _conses;
        private readonly LispObject[] _parts;   // the CAR and CDR of each, as they were

        private ConsTreeSnapshot(Cons[] conses, LispObject[] parts)
        { _conses = conses; _parts = parts; }

        internal static readonly ConsTreeSnapshot Empty = new(Array.Empty<Cons>(), Array.Empty<LispObject>());

        internal bool StillHolds()
        {
            var conses = _conses;
            var parts = _parts;
            for (int i = 0; i < conses.Length; i++)
                if (!ReferenceEquals(conses[i].Car, parts[2 * i]) || !ReferenceEquals(conses[i].Cdr, parts[2 * i + 1]))
                    return false;
            return true;
        }

        // Null when the tree is too large to keep.
        internal static ConsTreeSnapshot? Take(Cons spec)
        {
            // Every cons of the tree, each once (a MEMBER element may be a circular list).
            var conses = new List<Cons> { spec };
            HashSet<Cons>? seen = null;
            var parts = new List<LispObject>();
            for (int i = 0; i < conses.Count && conses.Count <= MaxConses; i++)
            {
                var c = conses[i];
                LispObject car = c.Car, cdr = c.Cdr;
                parts.Add(car);
                parts.Add(cdr);
                if (car is Cons a) Visit(a);
                if (cdr is Cons d) Visit(d);
            }
            return conses.Count > MaxConses ? null : new ConsTreeSnapshot(conses.ToArray(), parts.ToArray());

            void Visit(Cons next)
            {
                seen ??= new HashSet<Cons>(ReferenceEqualityComparer.Instance) { spec };
                if (seen.Add(next)) conses.Add(next);
            }
        }
    }

    private sealed class SpecTestEntry
    {
        private readonly ConsTreeSnapshot _snapshot;
        internal readonly TypeTest? Test;

        private SpecTestEntry(ConsTreeSnapshot snapshot, TypeTest? test)
        { _snapshot = snapshot; Test = test; }

        internal bool StillHolds() => _snapshot.StillHolds();

        internal static SpecTestEntry Build(Cons spec)
        {
            var snapshot = ConsTreeSnapshot.Take(spec);
            if (snapshot == null) return new SpecTestEntry(ConsTreeSnapshot.Empty, null);

            TypeTest? built = null;
            try { if (WellFormedCachedSpec(spec)) built = BuildTypeTest(spec); }
            catch (LispErrorException) { built = null; }
            return new SpecTestEntry(snapshot, built is GeneralTypeTest ? null : built);
        }
    }

    [System.ThreadStatic] private static Cons? t_lastSpec;
    [System.ThreadStatic] private static SpecTestEntry? t_lastSpecEntry;

    // Only a specifier whose every part is one the built tests answer exactly as the
    // general TYPEP does is cached. Anything malformed (a dotted list, a part that is not
    // a specifier, a bad bound) stays with the general TYPEP, which signals for it.
    private static bool WellFormedCachedSpec(LispObject spec)
    {
        if (spec is Symbol) return true;
        if (spec is not Cons c || c.Car is not Symbol head) return false;
        if (head.HomePackage != Startup.CL)
        {
            // (NAME arg...) for a DEFTYPE'd NAME: its test expands it once and again after a DEFTYPE or class change
            // (CompoundDeftypeTypeTest), where the general TYPEP calls the expander at every test.
            if (head.HomePackage is not Package hp || hp == Startup.CL || !TryGetTypeExpander(head, out _)) return false;
            LispObject rest = c.Cdr;
            while (rest is Cons rc) rest = rc.Cdr;
            return rest is Nil;
        }
        int n = 0;
        LispObject cur = c.Cdr;
        for (; cur is Cons pc; cur = pc.Cdr) n++;
        if (cur is not Nil) return false;
        switch (head.Name)
        {
            case "OR":
            case "AND":
                for (var p = c.Cdr; p is Cons pc; p = pc.Cdr)
                    if (!WellFormedCachedSpec(pc.Car)) return false;
                return true;
            case "NOT":
                return n == 1 && WellFormedCachedSpec(((Cons)c.Cdr).Car);
            case "MEMBER":
                return true;
            case "EQL":
                return n == 1;
            case "SATISFIES":
                return n == 1 && ((Cons)c.Cdr).Car is Symbol;
            case "INTEGER":
            case "UNSIGNED-BYTE":
            case "SIGNED-BYTE":
            case "SIMPLE-ARRAY":
            case "SIMPLE-VECTOR":
            case "SIMPLE-BIT-VECTOR":
                return BuildTypeTest(c) is not GeneralTypeTest;
            default:
                return false;
        }
    }

    // The conses this thread has met once and not yet recorded in a table of this file. A specifier made afresh at
    // each call ((TYPEP X (LIST 'INTEGER 0 N)), or the expansion of a DEFTYPE the general TYPEP just made) is never met
    // twice, and an entry in a ConditionalWeakTable for each of them is a dependent handle that every later collection
    // has to look through: millions of them made each gen0 collection of the process some thirty times slower, and
    // nothing frees them but the collection of their keys. A constant of the code is met at every call of its site and is
    // recorded the second time.
    [System.ThreadStatic] private static Cons?[]? t_seenSpecs;
    [System.ThreadStatic] private static Cons?[]? t_seenValidated;

    private static bool MetBefore(Cons spec, ref Cons?[]? table)
    {
        var seen = table ??= new Cons?[64];
        int slot = System.Runtime.CompilerServices.RuntimeHelpers.GetHashCode(spec) & 63;
        if (ReferenceEquals(seen[slot], spec) || ReferenceEquals(seen[slot ^ 1], spec)) return true;
        seen[slot ^ 1] = seen[slot];   // two ways: two constants that share a slot are both kept
        seen[slot] = spec;
        return false;
    }

    private static TypeTest? ConsSpecTest(Cons spec)
    {
        if (ReferenceEquals(spec, t_lastSpec) && t_lastSpecEntry!.StillHolds()) return t_lastSpecEntry.Test;
        if (!s_consSpecTests.TryGetValue(spec, out var known) && !MetBefore(spec, ref t_seenSpecs)) return null;
        var box = known ?? s_consSpecTests.GetValue(spec, static _ => new SpecTestBox());
        var entry = box.Entry;
        if (entry == null || !entry.StillHolds()) box.Entry = entry = SpecTestEntry.Build(spec);
        t_lastSpec = spec;
        t_lastSpecEntry = entry;
        return entry.Test;
    }

    // How many times the general interpretation ran (read by the regression tests: a class test that
    // answers from the instance must not come here).
    private static long s_typepGeneralCalls;
    public static long TypepGeneralCallCount() => System.Threading.Volatile.Read(ref s_typepGeneralCalls);

    /// <summary>TYPEP by interpreting the specifier. Typep answers a symbol
    /// from the test built for it (Runtime.TypeTest.cs) when there is one.</summary>
    private static LispObject TypepGeneral(LispObject obj, LispObject typeSpec)
    {
        s_typepGeneralCalls++;
        if (typeSpec is not (Symbol or Nil or T or Cons or LispClass))
            CheckTypeSpecifierObject(typeSpec);
        if (typeSpec is Symbol csym && ReferenceEquals(csym.HomePackage, Startup.CL)
            && csym.Name is "AND" or "OR" or "MEMBER" or "NOT" or "EQL" or "SATISFIES" or "MOD")
            throw InvalidCompoundTypeSpecifier(typeSpec);
        if (typeSpec is Symbol || typeSpec is Nil || typeSpec is T)
        {
            // Structure instance against a symbol naming a structure class: the
            // answer is the structure's class precedence list, which is what every
            // path below arrives at for this pair, after a string-keyed built-in
            // name lookup and up to three class registry lookups. A same-named
            // symbol from another package, or a structure whose class is missing,
            // still takes the general path below.
            if (LispStruct.TryAs(obj, out var fst) && typeSpec is Symbol fts)
            {
                if (ReferenceEquals(fst.TypeName, fts)) return T.Instance;
                if (FindClassOrNil(fts) is LispClass ftc && ftc.IsStructureClass
                    && FindClassOrNil(fst.TypeName) is LispClass fsc
                    && fst.TypeName.Name != fts.Name)
                {
                    foreach (var a in fsc.ClassPrecedenceList)
                        if (ReferenceEquals(a, ftc)) return T.Instance;
                    return Nil.Instance;
                }
            }
            // A structure or CLOS instance is matched against its class precedence
            // list by name further down. A symbol that names neither a class nor a
            // type must not match a same-named class from another package that way.
            // DOTCL-INTERNAL is exempt: fasls compiled by older cores load HANDLER-CASE
            // clause types by bare name, which lands them there, and they rely on the
            // name match.
            if (typeSpec is Symbol unkSym
                && (LispStruct.TryAs(obj, out var ls0) ? !ReferenceEquals(ls0.TypeName, unkSym)
                    : obj is LispInstance || obj is LispInstanceCondition)
                && IsUnknownTypeSymbol(unkSym))
                throw UnknownTypeSpecifier(unkSym);
            // A class whose name is a symbol outside COMMON-LISP that happens to
            // share a built-in type's name (magicl shadows VECTOR and defines
            // MAGICL:VECTOR as a class) is that class and nothing else. The
            // name-based dispatch below would otherwise answer for CL:VECTOR, so
            // every string and vector satisfied (typep x 'magicl:vector).
            if (typeSpec is Symbol shadowSym
                && shadowSym.HomePackage != Startup.CL
                && shadowSym.HomePackage != Startup.Internal
                && IsBuiltinTypeSymbol(shadowSym)
                && FindClassOrNil(shadowSym) is LispClass shadowCls
                && ReferenceEquals(shadowCls.Name, shadowSym)
                && !TryGetTypeExpander(shadowSym, out _))
            {
                if (ClassOf(obj) is LispClass objCls)
                    foreach (var c in objCls.ClassPrecedenceList)
                        if (ReferenceEquals(c, shadowCls)) return T.Instance;
                return Nil.Instance;
            }
            // Fast path: struct type check: avoid full switch when positive match
            if (typeSpec is Symbol typeSym && LispStruct.TryAs(obj, out var st))
            {
                // The name match is for callers that name a structure by a bare
                // symbol interned elsewhere. A COMMON-LISP symbol names the
                // built-in type, not a structure that shadows it (a structure
                // named FOO::ARRAY is not a CL:ARRAY).
                if (ReferenceEquals(st.TypeName, typeSym)
                    || (typeSym.HomePackage != Startup.CL && StructNameMatches(st.TypeName, typeSym)))
                    return T.Instance;
                // Check :include hierarchy
                var stCls = FindClassOrNil(st.TypeName) as LispClass;
                var tgtCls = FindClassOrNil(typeSym) as LispClass;
                if (stCls != null && tgtCls != null)
                {
                    foreach (var a in stCls.ClassPrecedenceList)
                        if (ReferenceEquals(a, tgtCls)) return T.Instance;
                    // Target is a known class but struct doesn't inherit from it.
                    // If target is a structure class, struct can't match: skip CheckSimpleType.
                    if (tgtCls.IsStructureClass) return Nil.Instance;
                }
                // Fall through: type might be T, ATOM, STRUCTURE-OBJECT, etc.
            }
            string name = typeSpec switch
            {
                T => "T",
                Nil => "NIL",
                Symbol sym => sym.Name,
                _ => ""
            };
            if (name == "VALUES")
                throw new LispErrorException(new LispTypeError("TYPEP: VALUES is not a valid type specifier", typeSpec));
            // Package-aware CLOS instance check: resolve symbol to a LispClass to avoid
            // cross-package false positives from bare-name ClassMatchesCPL in CheckSimpleType.
            if (typeSpec is Symbol clsSym && (obj is LispInstance || obj is LispInstanceCondition))
            {
                var resolvedCls = FindClassOrNil(clsSym) as LispClass;
                if (resolvedCls != null)
                {
                    if (obj is LispInstance liPkg)
                    {
                        foreach (var c in liPkg.Class.ClassPrecedenceList)
                            if (ReferenceEquals(c, resolvedCls)) return T.Instance;
                        return Nil.Instance;
                    }
                    if (obj is LispInstanceCondition licPkg)
                    {
                        foreach (var c in licPkg.Instance.Class.ClassPrecedenceList)
                            if (ReferenceEquals(c, resolvedCls)) return T.Instance;
                        return Nil.Instance;
                    }
                }
            }
            // Slot-definition metaobjects dispatch by their (possibly customized)
            // CLOS class: walk its CPL so (typep slotd 'standard-effective-slot-
            // definition) and dispatch on a custom slot-def class both work.
            if (typeSpec is Symbol sdClsSym && obj is SlotDefinition)
            {
                var resolvedCls = FindClassOrNil(sdClsSym) as LispClass;
                if (resolvedCls != null && ClassOf(obj) is LispClass sdClass)
                {
                    foreach (var c in sdClass.ClassPrecedenceList)
                        if (ReferenceEquals(c, resolvedCls)) return T.Instance;
                    // No match against a known class: fall through (could be T/ATOM).
                }
            }
            // Method combination and EQL specializer metaobjects: neither is a
            // LispInstance, so the CPL of CLASS-OF is what answers (typep s
            // 'eql-specializer) and (typep s 'dotcl-mop:specializer).
            if (typeSpec is Symbol mcSym && (obj is MethodCombinationObject || obj is EqlSpecializer))
            {
                var resolvedCls = FindClassOrNil(mcSym) as LispClass;
                if (resolvedCls != null && ClassOf(obj) is LispClass mcClass)
                {
                    foreach (var c in mcClass.ClassPrecedenceList)
                        if (ReferenceEquals(c, resolvedCls)) return T.Instance;
                }
            }
            // A class metaobject's type is its metaclass: walk (class-of class)'s CPL so
            // (typep (find-class 'foo) 'my-meta) and 'standard-class agree with CLASS-OF
            // when FOO was defined with a custom metaclass.
            if (typeSpec is Symbol clsObjSym && obj is LispClass)
            {
                var resolvedCls = FindClassOrNil(clsObjSym) as LispClass;
                if (resolvedCls != null && ClassOf(obj) is LispClass objMeta)
                {
                    foreach (var c in objMeta.ClassPrecedenceList)
                        if (ReferenceEquals(c, resolvedCls)) return T.Instance;
                    // No match against a known class: fall through (could be T/ATOM/etc.).
                }
            }
            // A symbol naming a class, tested against a .NET object: the .NET type's
            // class precedence list decides, by identity: the same rule dispatch and
            // (typep obj <class-object>) use. Without this the two disagreed:
            // (typep sb 'stringbuilder) was NIL while passing the class object, or
            // asking (subtypep 'stringbuilder ...), said otherwise.
            if (typeSpec is Symbol dnSym && obj is LispDotNetObject dnObj)
            {
                // Register the object's type (and its supers) first: the class the
                // symbol names may not exist yet, since .NET classes are created
                // lazily. Otherwise the first (typep x 'stringbuilder) of a session
                // answered NIL and a later one answered T.
                var dnCls = EnsureDotNetTypeClass(dnObj.Type);
                if (FindClassOrNil(dnSym) is LispClass dnSpecCls)
                {
                    foreach (var c in dnCls.ClassPrecedenceList)
                        if (ReferenceEquals(c, dnSpecCls)) return T.Instance;
                    // Same variance rule dispatch uses: a covariant/contravariant
                    // generic is a supertype the CPL cannot enumerate.
                    if (DotNetVarianceApplicable(dnSpecCls, dnCls)) return T.Instance;
                }
            }
            // A non-CL deftype shadows built-ins for its own symbol
            if (typeSpec is Symbol qSym && TryGetQualifiedTypeExpander(qSym, out var qExp))
                return Typep(obj, ExpandTypeSymbol(qSym, qExp));
            if (CheckSimpleType(obj, name)) return T.Instance;
            // A symbol that names a class means that class.
            if (typeSpec is Symbol classNameSym && FindClassOrNil(classNameSym) is LispClass)
                return Nil.Instance;
            // Try user-defined type expander
            if (typeSpec is Symbol expSym && TryGetTypeExpander(expSym, out var expSymExpander))
            {
                var expanded = ExpandTypeSymbol(expSym, expSymExpander);
                return Typep(obj, expanded);
            }
            if (IsUnknownTypeSymbol(typeSpec)) throw UnknownTypeSpecifier(typeSpec);
            return Nil.Instance;
        }
        // LispClass as type specifier: check if obj is instance of this class
        if (typeSpec is LispClass lcSpec)
        {
            if (obj is LispInstance inst)
            {
                // The CPL (by object identity) is authoritative for a CLOS instance's
                // class membership. Do NOT fall through to the name-based CheckSimpleType:
                // two distinct class objects can share a name (e.g. after class
                // redefinition once the old class's proper name was cleared), and an
                // instance of the old class is NOT a member of the new one. ANSI
                // CLASS-0309.1 / CLASS-0311.1.
                foreach (var c in inst.Class.ClassPrecedenceList)
                    if (ReferenceEquals(c, lcSpec)) return T.Instance;
                return Nil.Instance;
            }
            else if (obj is LispDotNetObject dn)
            {
                var dnCls = EnsureDotNetTypeClass(dn.Type);
                foreach (var c in dnCls.ClassPrecedenceList)
                    if (ReferenceEquals(c, lcSpec)) return T.Instance;
                if (DotNetVarianceApplicable(lcSpec, dnCls)) return T.Instance;
            }
            return CheckSimpleType(obj, lcSpec.Name.Name) ? T.Instance : Nil.Instance;
        }
        if (typeSpec is Cons compound)
        {
            var head = compound.Car;
            string headName = head switch
            {
                Symbol sym => sym.Name,
                _ => ""
            };
            if (head is Symbol qHead && TryGetQualifiedTypeExpander(qHead, out var qCompExp))
            {
                var qArgs = ToList(compound.Cdr).ToArray();
                return Typep(obj, Funcall(qCompExp, qArgs));
            }
            // A COMMON-LISP symbol at the head of a list is a compound type only
            // with the arguments its specifier takes (CLHS 4.2.3). (T), (SYMBOL),
            // (INTEGER 0 1 2) and the like are not type specifiers and signal, as
            // on SBCL. They used to answer NIL, so a library probing for valid
            // specifiers by growing (T *...) never stopped (type-i).
            if (head is T || head is Nil)
                throw InvalidCompoundTypeSpecifier(typeSpec);
            if (head is Symbol clHead && ReferenceEquals(clHead.HomePackage, Startup.CL))
            {
                int nargs = 0;
                var tail = compound.Cdr;
                for (; tail is Cons tc; tail = tc.Cdr) nargs++;
                if (tail is not Nil) throw InvalidCompoundTypeSpecifier(typeSpec);
                if (CompoundTypeArgLimits.TryGetValue(clHead.Name, out var lim))
                {
                    if (nargs < lim.Min || nargs > lim.Max)
                        throw InvalidCompoundTypeSpecifier(typeSpec);
                    // (KEYWORD), (BOOLEAN) ...: the atomic type itself.
                    if (lim.Max == 0) return Typep(obj, clHead);
                    if (nargs == 0 && clHead.Name == "FUNCTION") return Typep(obj, clHead);
                    // The arguments must be what the specifier takes ((VECTOR 5 1.5),
                    // (INTEGER 1.5) and (CONS INTEGER 0) are not types). A specifier that
                    // passed is remembered by identity, so a quoted constant is checked once.
                    // The last specifier that passed is kept in a plain field, so a loop over one
                    // specifier pays one reference compare, not a table lookup.
                    if (!ReferenceEquals(s_lastValidatedSpec, compound) && !s_validatedTypeSpecs.TryGetValue(compound, out _))
                    {
                        // Only the heads whose arguments are numbers or lengths: a type argument
                        // naming a class defined later is not checked here, as before.
                        if (clHead.Name is "INTEGER" or "RATIONAL" or "REAL" or "FLOAT" or "SHORT-FLOAT" or "SINGLE-FLOAT"
                                or "DOUBLE-FLOAT" or "LONG-FLOAT" or "MOD" or "SIGNED-BYTE" or "UNSIGNED-BYTE"
                                or "STRING" or "SIMPLE-STRING" or "BASE-STRING" or "SIMPLE-BASE-STRING"
                                or "BIT-VECTOR" or "SIMPLE-BIT-VECTOR" or "SIMPLE-VECTOR"
                            && !VtsValid(compound, 0, false))
                            throw InvalidCompoundTypeSpecifier(typeSpec);
                        if (clHead.Name is "VECTOR" or "ARRAY" or "SIMPLE-ARRAY" && !ArrayTypeArgsValid(clHead.Name, compound))
                            throw InvalidCompoundTypeSpecifier(typeSpec);
                        // A type argument that is a number, string or character is no type.
                        if (clHead.Name is "AND" or "OR" or "NOT" or "CONS")
                            for (var ta = compound.Cdr; ta is Cons tac; ta = tac.Cdr)
                                if (tac.Car is Number or LispString or LispChar or LispVector
                                    || (tac.Car is Cons { Car: var th } && (th is not Symbol || th is Symbol { Name: "*" })))
                                    throw InvalidCompoundTypeSpecifier(typeSpec);
                        // GetValue, not Add: two threads that both miss the lookup above would
                        // both Add, and the second throws "An item with the same key has already
                        // been added".
                        if (MetBefore(compound, ref t_seenValidated)) s_validatedTypeSpecs.GetValue(compound, static _ => s_validatedMarker);
                        s_lastValidatedSpec = compound;
                    }
                    else s_lastValidatedSpec = compound;
                }
                else if (!TryGetTypeExpander(clHead, out _))
                    throw InvalidCompoundTypeSpecifier(typeSpec);
            }
            switch (headName)
            {
                case "OR":
                {
                    var cur = compound.Cdr;
                    while (cur is Cons c)
                    {
                        if (IsTruthy(Typep(obj, c.Car))) return T.Instance;
                        cur = c.Cdr;
                    }
                    return Nil.Instance;
                }
                case "AND":
                {
                    var cur = compound.Cdr;
                    while (cur is Cons c)
                    {
                        if (!IsTruthy(Typep(obj, c.Car))) return Nil.Instance;
                        cur = c.Cdr;
                    }
                    return T.Instance;
                }
                case "VALUES":
                    throw new LispErrorException(new LispTypeError("TYPEP: VALUES is not a valid type specifier", typeSpec));
                case "FUNCTION":
                    // (function *), (function * *), (function (&rest t) *) and the like say
                    // nothing about the signature: a function is of the type, anything else is
                    // not. A type that does constrain arguments or values cannot be tested.
                    if (IsUnconstrainedFunctionType(compound)) return obj is LispFunction ? T.Instance : Nil.Instance;
                    throw new LispErrorException(new LispTypeError("TYPEP: FUNCTION compound type specifier not supported in TYPEP", typeSpec));
                case "NOT":
                    return IsTruthy(Typep(obj, Car(Cdr(typeSpec)))) ? Nil.Instance : T.Instance;
                case "EQL":
                    return IsTrueEql(obj, Car(Cdr(typeSpec))) ? T.Instance : Nil.Instance;
                case "MEMBER":
                {
                    var cur = compound.Cdr;
                    while (cur is Cons c)
                    {
                        if (IsTrueEql(obj, c.Car)) return T.Instance;
                        cur = c.Cdr;
                    }
                    return Nil.Instance;
                }
                case "SATISFIES":
                {
                    var pred = Car(Cdr(typeSpec));
                    if (pred is Symbol predSym)
                    {
                        try { return MultipleValues.Alone(IsTruthy(Funcall(predSym, obj)) ? T.Instance : Nil.Instance); }
                        catch (LispErrorException) { }
                    }
                    else
                        throw new LispErrorException(new LispTypeError(
                            "SATISFIES: the predicate must be a symbol: " + FormatObject(pred, true),
                            pred, Startup.Sym("SYMBOL")));
                    return Nil.Instance;
                }
                case "STRING":
                case "SIMPLE-STRING":
                case "BASE-STRING":
                case "SIMPLE-BASE-STRING":
                {
                    // (string) or (string *) or (string N): check type then optional length
                    if (!CheckSimpleType(obj, headName)) return Nil.Instance;
                    var sizeSpec = compound.Cdr is Cons sc ? sc.Car : null;
                    if (sizeSpec == null || (sizeSpec is Symbol ss && ss.Name == "*"))
                        return T.Instance;
                    int expectedLen = sizeSpec is Fixnum sf ? SizeSpecInt(sf.Value) : -1;
                    int actualLen = obj is LispString ls ? ls.Length : (obj is LispVector lv ? VectorDimension(lv) : -1);
                    return actualLen == expectedLen ? T.Instance : Nil.Instance;
                }
                case "ARRAY":
                case "SIMPLE-ARRAY":
                {
                    // (array element-type dimension-spec)
                    // First check if it's an array at all
                    if (!(obj is LispVector || obj is LispString)) return Nil.Instance;
                    if (headName == "SIMPLE-ARRAY" && obj is LispVector av && !av.IsSimple) return Nil.Instance;
                    var rest2 = compound.Cdr;
                    // Element type check (skip if *)
                    if (rest2 is Cons etc)
                    {
                        var elemType = etc.Car;
                        if (!(elemType is Symbol es && es.Name == "*"))
                        {
                            if (!ArrayElementTypeMatches(obj, elemType)) return Nil.Instance;
                        }
                        // Dimension spec
                        if (etc.Cdr is Cons dimCons)
                        {
                            var dimSpec = dimCons.Car;
                            if (!(dimSpec is Symbol ds && ds.Name == "*"))
                            {
                                // Could be a list like (*) or (N) or just 1 or NIL (= rank-0)
                                if (dimSpec is Nil)
                                {
                                    // NIL = empty list = rank-0 array
                                    int actualRankNil = obj is LispVector vNil ? vNil.Rank : (obj is LispString ? 1 : 0);
                                    if (actualRankNil != 0) return Nil.Instance;
                                }
                                else if (dimSpec is Fixnum dimF)
                                {
                                    // rank check (integer = rank)
                                    int actualRankF = obj is LispVector vRank ? vRank.Rank : (obj is LispString ? 1 : 0);
                                    if (dimF.Value != actualRankF) return Nil.Instance;
                                }
                                else if (dimSpec is Cons)
                                {
                                    // list of dimension specs, e.g. (*) or (N) or (3 4 5)
                                    // Collect the list
                                    var dims = new List<LispObject>();
                                    var dc2 = dimSpec;
                                    while (dc2 is Cons dcc2) { dims.Add(dcc2.Car); dc2 = dcc2.Cdr; }
                                    int specRank = dims.Count;
                                    // Get actual rank and dimensions
                                    int actualRank = obj is LispVector vArr ? vArr.Rank : (obj is LispString ? 1 : 0);
                                    if (specRank != actualRank) return Nil.Instance;
                                    // Check each dimension
                                    for (int di = 0; di < specRank; di++)
                                    {
                                        if (dims[di] is Symbol dimStar && dimStar.Name == "*") continue;
                                        if (dims[di] is Fixnum dimFi)
                                        {
                                            int actualDim;
                                            if (obj is LispString sls2) actualDim = sls2.Length;
                                            else if (obj is LispVector slv2) actualDim = di < slv2.Dimensions.Length ? slv2.Dimensions[di] : -1;
                                            else return Nil.Instance;
                                            if (actualDim != SizeSpecInt(dimFi.Value)) return Nil.Instance;
                                        }
                                    }
                                }
                            }
                        }
                    }
                    return T.Instance;
                }
                case "BIT-VECTOR":
                case "SIMPLE-BIT-VECTOR":
                {
                    // (bit-vector size) or (bit-vector *): only size arg, no element-type
                    if (!CheckSimpleType(obj, headName)) return Nil.Instance;
                    if (compound.Cdr is Cons bvSizeCons)
                    {
                        var sizeSpec = bvSizeCons.Car;
                        if (!(sizeSpec is Symbol bvSS && bvSS.Name == "*"))
                        {
                            int expectedSize = sizeSpec is Fixnum sf2 ? SizeSpecInt(sf2.Value) : -1;
                            int actualSize = obj is LispVector sv3 ? VectorDimension(sv3) : -1;
                            if (actualSize != expectedSize) return Nil.Instance;
                        }
                    }
                    return T.Instance;
                }
                case "VECTOR":
                case "SIMPLE-VECTOR":
                {
                    // (vector element-type) or (vector element-type size) or (vector *)
                    if (!CheckSimpleType(obj, headName)) return Nil.Instance;
                    var vecRest = compound.Cdr;
                    // (simple-vector size): the only argument is the size, the
                    // element type is T.
                    if (headName == "SIMPLE-VECTOR")
                        vecRest = new Cons(T.Instance, vecRest);
                    if (vecRest is Cons vecEtCons)
                    {
                        var elemTypeSpec = vecEtCons.Car;
                        // * means any element type
                        if (!(elemTypeSpec is Symbol es && es.Name == "*"))
                        {
                            // Check element type matches stored ElementTypeName
                            string storedET = obj is LispVector vv ? vv.ElementTypeName : (obj is LispString ? "CHARACTER" : "T");
                            bool etMatch = MatchesElementType(elemTypeSpec, storedET);
                            if (!etMatch) return Nil.Instance;
                        }
                        // Optional size check
                        if (vecEtCons.Cdr is Cons vecSizeCons)
                        {
                            var sizeSpec = vecSizeCons.Car;
                            if (!(sizeSpec is Symbol ss2 && ss2.Name == "*"))
                            {
                                int expectedSize = sizeSpec is Fixnum sf2 ? SizeSpecInt(sf2.Value) : -1;
                                int actualSize = obj is LispVector sv3 ? VectorDimension(sv3) : (obj is LispString ls3 ? ls3.Length : -1);
                                if (actualSize != expectedSize) return Nil.Instance;
                            }
                        }
                    }
                    return T.Instance;
                }
                case "UNSIGNED-BYTE":
                case "SIGNED-BYTE":
                {
                    // (unsigned-byte n) or (signed-byte n) as element type specifier
                    // Used in typep on vectors via (typep vec '(vector (unsigned-byte n)))
                    // When used directly: (typep 3 '(unsigned-byte 8))
                    if (!CheckSimpleType(obj, headName)) return Nil.Instance;
                    if (compound.Cdr is Cons nbCons && nbCons.Car is Fixnum nbF)
                    {
                        int bits = nbF.Value > int.MaxValue ? int.MaxValue : nbF.Value < 1 ? 1 : (int)nbF.Value;
                        if (obj is Fixnum objF)
                        {
                            if (headName == "UNSIGNED-BYTE")
                            {
                                if (objF.Value < 0) return Nil.Instance;
                                if (bits < 63 && objF.Value >= (1L << bits)) return Nil.Instance;
                                // bits >= 63: fixnum max is 2^63-1 which fits in (unsigned-byte 63+)
                            }
                            else // SIGNED-BYTE
                            {
                                // A dotcl Fixnum is a full 64-bit signed long (most-positive-fixnum
                                // = 2^63-1). (signed-byte n) admits [-2^(n-1), 2^(n-1)-1]. For n < 64
                                // that range is narrower than the long range, so large fixnums can
                                // overflow it: e.g. 2^63-1 does NOT fit in (signed-byte 63).
                                if (bits < 64)
                                {
                                    long min = -(1L << (bits - 1)), max = (1L << (bits - 1)) - 1;
                                    if (objF.Value < min || objF.Value > max) return Nil.Instance;
                                }
                                // bits >= 64: (signed-byte 64) range == long range, all fixnums fit
                            }
                        }
                        else if (obj is Bignum objB)
                        {
                            // Bignum values require BigInteger range check
                            if (headName == "UNSIGNED-BYTE")
                            {
                                if (objB.Value < 0) return Nil.Instance;
                                if (bits <= 1_000_000 && objB.Value >= System.Numerics.BigInteger.Pow(2, bits)) return Nil.Instance;
                            }
                            else // SIGNED-BYTE
                            {
                                if (bits <= 1_000_000)
                                {
                                    var half = System.Numerics.BigInteger.Pow(2, bits - 1);
                                    if (objB.Value < -half || objB.Value >= half) return Nil.Instance;
                                }
                            }
                        }
                    }
                    return T.Instance;
                }
                case "MOD":
                {
                    // (mod n) = (integer 0 (n-1)); obj must be non-negative integer < n
                    if (obj is not Fixnum && obj is not Bignum) return Nil.Instance;
                    if (compound.Cdr is not Cons modArg) return T.Instance; // bare (mod) = non-neg int
                    if (modArg.Car is Symbol modStar && modStar.Name == "*") return T.Instance;
                    var modN = modArg.Car as Number;
                    if (modN == null) return Nil.Instance;
                    var numModObj = (Number)obj;
                    if (Arithmetic.Compare(numModObj, new Fixnum(0)) < 0) return Nil.Instance;
                    if (Arithmetic.Compare(numModObj, modN) >= 0) return Nil.Instance;
                    return T.Instance;
                }
                case "INTEGER":
                {
                    // Range type: (integer low high): use Arithmetic.Compare for exact comparison
                    if (!CheckSimpleType(obj, headName)) return Nil.Instance;
                    if (obj is not Number numObj) return Nil.Instance;
                    var rest = compound.Cdr;
                    var lowSpec = rest is Cons c1 ? c1.Car : null;
                    var highSpec = rest is Cons c2 && c2.Cdr is Cons c3 ? c3.Car : null;
                    if (lowSpec != null && !(lowSpec is Symbol s1 && s1.Name == "*") && !(lowSpec is Nil))
                    {
                        if (lowSpec is Number lowNum)
                        {
                            if (Arithmetic.Compare(numObj, lowNum) < 0) return Nil.Instance;
                        }
                        else if (lowSpec is Cons lowExcl && lowExcl.Car is Number lowExclNum)
                        {
                            if (Arithmetic.Compare(numObj, lowExclNum) <= 0) return Nil.Instance;
                        }
                    }
                    if (highSpec != null && !(highSpec is Symbol s2 && s2.Name == "*") && !(highSpec is Nil))
                    {
                        if (highSpec is Number highNum)
                        {
                            if (Arithmetic.Compare(numObj, highNum) > 0) return Nil.Instance;
                        }
                        else if (highSpec is Cons highExcl && highExcl.Car is Number highExclNum)
                        {
                            if (Arithmetic.Compare(numObj, highExclNum) >= 0) return Nil.Instance;
                        }
                    }
                    return T.Instance;
                }
                case "COMPLEX":
                {
                    // The parts are of the upgraded part type (CLHS 12.1.5.3):
                    // #C(1/2 2) is a (COMPLEX INTEGER), #C(1.5 2.5) is not a (COMPLEX RATIONAL).
                    return IsComplexOfParts(obj, compound.Cdr is Cons pt ? pt.Car : null)
                        ? T.Instance : Nil.Instance;
                }
                case "FLOAT":
                case "SINGLE-FLOAT":
                case "SHORT-FLOAT":
                case "DOUBLE-FLOAT":
                case "LONG-FLOAT":
                case "REAL":
                case "RATIONAL":
                {
                    // Range type: (float low high), etc.: use Arithmetic.Compare for exact comparison
                    if (!CheckSimpleType(obj, headName)) return Nil.Instance;
                    if (obj is not Number numObj) return Nil.Instance;
                    var rest = compound.Cdr;
                    var lowSpec = rest is Cons c1 ? c1.Car : null;
                    var highSpec = rest is Cons c2 && c2.Cdr is Cons c3 ? c3.Car : null;
                    // Check low bound (* means no bound)
                    if (lowSpec != null && !(lowSpec is Symbol s1 && s1.Name == "*") && !(lowSpec is Nil))
                    {
                        if (lowSpec is Number lowNum)
                        {
                            if (Arithmetic.Compare(numObj, lowNum) < 0) return Nil.Instance;
                        }
                        else if (lowSpec is Cons lowExcl && lowExcl.Car is Number lowExclNum)
                        {
                            // Exclusive bound: (low) means > low
                            if (Arithmetic.Compare(numObj, lowExclNum) <= 0) return Nil.Instance;
                        }
                    }
                    // Check high bound
                    if (highSpec != null && !(highSpec is Symbol s2 && s2.Name == "*") && !(highSpec is Nil))
                    {
                        if (highSpec is Number highNum)
                        {
                            if (Arithmetic.Compare(numObj, highNum) > 0) return Nil.Instance;
                        }
                        else if (highSpec is Cons highExcl && highExcl.Car is Number highExclNum)
                        {
                            // Exclusive bound: (high) means < high
                            if (Arithmetic.Compare(numObj, highExclNum) >= 0) return Nil.Instance;
                        }
                    }
                    return T.Instance;
                }
                case "CONS":
                {
                    if (obj is not Cons consObj) return Nil.Instance;
                    var carType = compound.Cdr is Cons carCons ? carCons.Car : T.Instance;
                    var cdrType = compound.Cdr is Cons cdrCons1 && cdrCons1.Cdr is Cons cdrCons2 ? cdrCons2.Car : T.Instance;
                    // * means match anything
                    if (carType is Symbol carStar && carStar.Name == "*") carType = T.Instance;
                    if (cdrType is Symbol cdrStar && cdrStar.Name == "*") cdrType = T.Instance;
                    // Check car and cdr types recursively
                    if (!IsTruthy(Typep(consObj.Car, carType))) return Nil.Instance;
                    if (!IsTruthy(Typep(consObj.Cdr, cdrType))) return Nil.Instance;
                    return T.Instance;
                }
            }
            // Unknown compound type: try user-defined type expander
            if (head is Symbol expHead && TryGetTypeExpander(expHead, out var expCompoundExpander))
            {
                var args2 = ToList(compound.Cdr).ToArray();
                var expanded2 = Funcall(expCompoundExpander, args2);
                return Typep(obj, expanded2);
            }
            if (IsUnknownTypeSymbol(head)) throw UnknownTypeSpecifier(typeSpec);
        }
        return Nil.Instance;
    }

    /// <summary>A type specifier that names nothing: neither a built-in type, a
    /// class, nor a DEFTYPE. Signalled when TYPEP (and so THE, CHECK-TYPE and
    /// TYPECASE) reaches it, rather than answering NIL, so a misspelt or not yet
    /// defined type is not silently a type with no members.</summary>
    /// <summary>The argument counts each COMMON-LISP compound type specifier takes
    /// (CLHS 4.2.3), and the atomic types SBCL also accepts as a one-element list.
    /// A COMMON-LISP head missing here is not a compound type specifier.</summary>
    /// <summary>The dimension (and, for VECTOR, size) argument of (ARRAY et dims), (SIMPLE-ARRAY et dims),
    /// (VECTOR et size) is * or a non-negative integer, or for ARRAY / SIMPLE-ARRAY a list of those.
    /// The element type is left to the type machinery (it may name a type defined later).</summary>
    private static bool ArrayTypeArgsValid(string head, Cons spec)
    {
        if (spec.Cdr is not Cons second) return true;
        if (second.Car is not (Symbol or Nil or T or Cons or LispClass)) return false;
        if (second.Cdr is not Cons third) return true;
        var dims = third.Car;
        static bool Dim(LispObject d) =>
            (d is Symbol { Name: "*" }) || (d is Fixnum f && f.Value >= 0);
        if (Dim(dims)) return true;
        if (head == "VECTOR") return false;
        if (dims is Nil) return true;
        for (var c = dims; c is Cons dc; c = dc.Cdr)
        {
            if (!Dim(dc.Car)) return false;
            if (dc.Cdr is not (Cons or Nil)) return false;
        }
        return dims is Cons;
    }

    private static readonly System.Runtime.CompilerServices.ConditionalWeakTable<Cons, object> s_validatedTypeSpecs = new();
    private static readonly object s_validatedMarker = new();
    private static Cons? s_lastValidatedSpec;

    private static readonly Dictionary<string, (int Min, int Max)> CompoundTypeArgLimits = new()
    {
        ["AND"] = (0, int.MaxValue), ["OR"] = (0, int.MaxValue), ["MEMBER"] = (0, int.MaxValue),
        ["NOT"] = (1, 1), ["EQL"] = (1, 1), ["SATISFIES"] = (1, 1), ["MOD"] = (1, 1),
        ["VALUES"] = (0, int.MaxValue), ["FUNCTION"] = (0, 2),
        ["ARRAY"] = (0, 2), ["SIMPLE-ARRAY"] = (0, 2), ["VECTOR"] = (0, 2),
        ["SIMPLE-VECTOR"] = (0, 1), ["STRING"] = (0, 1), ["SIMPLE-STRING"] = (0, 1),
        ["BASE-STRING"] = (0, 1), ["SIMPLE-BASE-STRING"] = (0, 1),
        ["BIT-VECTOR"] = (0, 1), ["SIMPLE-BIT-VECTOR"] = (0, 1),
        ["INTEGER"] = (0, 2), ["RATIONAL"] = (0, 2), ["REAL"] = (0, 2), ["FLOAT"] = (0, 2),
        ["SHORT-FLOAT"] = (0, 2), ["SINGLE-FLOAT"] = (0, 2), ["DOUBLE-FLOAT"] = (0, 2),
        ["LONG-FLOAT"] = (0, 2),
        ["UNSIGNED-BYTE"] = (0, 1), ["SIGNED-BYTE"] = (0, 1), ["COMPLEX"] = (0, 1),
        ["CONS"] = (0, 2),
        ["ATOM"] = (0, 0), ["BASE-CHAR"] = (0, 0), ["BIT"] = (0, 0), ["BOOLEAN"] = (0, 0),
        ["COMPILED-FUNCTION"] = (0, 0), ["EXTENDED-CHAR"] = (0, 0), ["KEYWORD"] = (0, 0),
        ["STANDARD-CHAR"] = (0, 0),
    };

    private static LispErrorException InvalidCompoundTypeSpecifier(LispObject spec) =>
        new LispErrorException(new LispError("invalid type specifier: " + FormatObject(spec, true)));

    private static LispErrorException UnknownTypeSpecifier(LispObject spec) =>
        new LispErrorException(new LispError("unknown type specifier: " + FormatObject(spec, true)));

    private static bool CheckSimpleType(LispObject obj, string typeName) => typeName switch
    {
        "T" or "*" => true,
        "NIL" => false,
        "NULL" => obj is Nil,
        "CONS" => obj is Cons,
        "LIST" => obj is Cons || obj is Nil,
        "SYMBOL" => obj is Symbol || obj is Nil || obj is T,
        "ATOM" => obj is not Cons,
        "BOOLEAN" => obj is Nil || obj is T,
        "UNSIGNED-BYTE" => (obj is Fixnum uf && uf.Value >= 0) || (obj is Bignum ub && ub.Value >= 0),
        "SIGNED-BYTE" => obj is Fixnum || obj is Bignum,
        "BIT" => obj is Fixnum bf && (bf.Value == 0 || bf.Value == 1),
        "KEYWORD" => obj is Symbol sym && sym.HomePackage?.Name == "KEYWORD",
        "NUMBER" => obj is Number || IsStructFloat(obj) || obj is LispComplex,
        "INTEGER" => obj is Fixnum || obj is Bignum,
        "FIXNUM" => obj is Fixnum,
        "BIGNUM" => obj is Bignum,
        "RATIONAL" => obj is Fixnum || obj is Bignum || obj is Ratio,
        "RATIO" => obj is Ratio,
        "REAL" => obj is Fixnum || obj is Bignum || obj is Ratio || obj is SingleFloat || obj is DoubleFloat || IsStructFloat(obj) || obj is LispDecimal,
        "DECIMAL" => obj is LispDecimal,
        "FLOAT" => obj is SingleFloat || obj is DoubleFloat,
        "SINGLE-FLOAT" or "SHORT-FLOAT" => obj is SingleFloat,
        "DOUBLE-FLOAT" or "LONG-FLOAT" => obj is DoubleFloat,
        "COMPLEX" => obj is LispComplex,
        "STRING" => obj is LispString || (obj is LispVector sv && sv.IsCharVector && sv.Rank == 1),
        "SIMPLE-STRING" => obj is LispString || (obj is LispVector ssv && ssv.IsCharVector && ssv.IsSimple && ssv.Rank == 1),
        "BASE-STRING" => obj is LispVector bsv && bsv.IsBaseCharVector && bsv.Rank == 1,
        "SIMPLE-BASE-STRING" => obj is LispVector sbsv && sbsv.IsBaseCharVector && sbsv.IsSimple && sbsv.Rank == 1,
        "CHARACTER" => obj is LispChar,
        "BASE-CHAR" => obj is LispChar bc && bc.Value < BaseCharCodeLimit,
        "STANDARD-CHAR" => obj is LispChar lc && IsStandardChar(lc.Value),
        "EXTENDED-CHAR" => obj is LispChar ec && ec.Value >= BaseCharCodeLimit,
        "FUNCTION" => obj is LispFunction,
        // A funcallable instance of a user class is represented as a generic function
        // (that is the callable object dotcl has), but it is not one: its class says
        // what it is. Only an object whose class is absent or actually a generic
        // function class answers to these.
        "GENERIC-FUNCTION" => obj is GenericFunction gfp && IsGenericFunctionClass(gfp),
        "STANDARD-GENERIC-FUNCTION" => obj is GenericFunction sgfp && IsGenericFunctionClass(sgfp),
        "COMPILED-FUNCTION" => obj is LispFunction && obj is not GenericFunction,
        "VECTOR" => (obj is LispVector vv && vv.Rank == 1) || obj is LispString,
        "BIT-VECTOR" => obj is LispVector bv && bv.IsBitVector && bv.Rank == 1,
        "SIMPLE-BIT-VECTOR" => obj is LispVector sbv && sbv.IsBitVector && sbv.Rank == 1 && sbv.IsSimple,
        "SIMPLE-VECTOR" => obj is LispVector sv2 && sv2.Rank == 1 && !sv2.IsCharVector && !sv2.IsBitVector && sv2.IsSimple && sv2.ElementTypeName == "T",
        "ARRAY" => obj is LispVector || obj is LispString,
        "SIMPLE-ARRAY" => obj is LispString || (obj is LispVector sav && sav.IsSimple),
        "SEQUENCE" => obj is Cons || obj is Nil || (obj is LispVector vsq && vsq.Rank == 1) || obj is LispString,
        "HASH-TABLE" => obj is LispHashTable,
        "PACKAGE" => obj is Package,
        "STREAM" => obj is LispStream,
        "FILE-STREAM" => obj is LispFileStream,
        "STRING-STREAM" => obj is LispStringInputStream || obj is LispStringOutputStream,
        "BROADCAST-STREAM" => obj is LispBroadcastStream,
        "CONCATENATED-STREAM" => obj is LispConcatenatedStream,
        "ECHO-STREAM" => obj is LispEchoStream,
        "SYNONYM-STREAM" => obj is LispSynonymStream,
        "TWO-WAY-STREAM" => obj is LispTwoWayStream,
        "PATHNAME" => obj is LispPathname,
        "LOGICAL-PATHNAME" => obj is LispLogicalPathname,
        "RANDOM-STATE" => obj is LispRandomState,
        "WEAK-POINTER" => obj is LispWeakPointer,
        "PPRINT-DISPATCH-TABLE" => obj is LispPprintDispatchTable,
        "READTABLE" => obj is LispReadtable || (obj is LispInstance ri && ClassMatchesCPL(ri.Class, "READTABLE")),
        "INPUT-STREAM" => obj is LispStream s1 && s1.IsInput,
        "OUTPUT-STREAM" => obj is LispStream s2 && s2.IsOutput,
        "RESTART" => obj is LispRestart,
        "CONDITION" => obj is LispCondition
            || (obj is LispInstance ci && ClassMatchesCPL(ci.Class, "CONDITION"))
            || (obj is LispInstanceCondition lici && ClassMatchesCPL(lici.Instance.Class, "CONDITION")),
        "SIMPLE-CONDITION" => (obj is LispCondition scc && (scc.ConditionTypeName == "SIMPLE-CONDITION" || scc.ConditionTypeName == "SIMPLE-ERROR" || scc.ConditionTypeName == "SIMPLE-WARNING"))
            || (obj is LispInstanceCondition scci && ClassMatchesCPL(scci.Instance.Class, "SIMPLE-CONDITION")),
        "SERIOUS-CONDITION" => obj is LispError || obj is LispStorageCondition
            || (obj is LispInstance sci && ClassMatchesCPL(sci.Class, "SERIOUS-CONDITION"))
            || (obj is LispInstanceCondition sci2 && ClassMatchesCPL(sci2.Instance.Class, "SERIOUS-CONDITION")),
        "STORAGE-CONDITION" => obj is LispStorageCondition
            || (obj is LispInstanceCondition stc && ClassMatchesCPL(stc.Instance.Class, "STORAGE-CONDITION")),
        "ERROR" => obj is LispError
            || (obj is LispInstance ei && ClassMatchesCPL(ei.Class, "ERROR"))
            || (obj is LispInstanceCondition ei2 && ClassMatchesCPL(ei2.Instance.Class, "ERROR")),
        "SIMPLE-ERROR" => (obj is LispError le && le.ConditionTypeName == "SIMPLE-ERROR")
            || (obj is LispInstanceCondition se && ClassMatchesCPL(se.Instance.Class, "SIMPLE-ERROR")),
        "TYPE-ERROR" => obj is LispTypeError
            || (obj is LispInstanceCondition te && ClassMatchesCPL(te.Instance.Class, "TYPE-ERROR")),
        "WARNING" => obj is LispWarning
            || (obj is LispInstanceCondition w && ClassMatchesCPL(w.Instance.Class, "WARNING")),
        "SIMPLE-WARNING" => (obj is LispWarning lw && lw.ConditionTypeName == "SIMPLE-WARNING")
            || (obj is LispInstanceCondition sw && ClassMatchesCPL(sw.Instance.Class, "SIMPLE-WARNING")),
        "PROGRAM-ERROR" => obj is LispProgramError
            || (obj is LispInstanceCondition pe && ClassMatchesCPL(pe.Instance.Class, "PROGRAM-ERROR")),
        "CONTROL-ERROR" => obj is LispControlError
            || (obj is LispInstanceCondition ce && ClassMatchesCPL(ce.Instance.Class, "CONTROL-ERROR")),
        "CELL-ERROR" => obj is LispCellError
            || (obj is LispInstanceCondition celc && ClassMatchesCPL(celc.Instance.Class, "CELL-ERROR")),
        "UNDEFINED-FUNCTION" => obj is LispUndefinedFunction
            || (obj is LispInstanceCondition ufc && ClassMatchesCPL(ufc.Instance.Class, "UNDEFINED-FUNCTION")),
        "UNBOUND-VARIABLE" => obj is LispUnboundVariable
            || (obj is LispInstanceCondition uvc && ClassMatchesCPL(uvc.Instance.Class, "UNBOUND-VARIABLE")),
        "STRUCTURE-OBJECT" => LispStruct.TryAs(obj, out _),
        "STRUCTURE-CLASS" => obj is LispClass lsc && lsc.IsStructureClass,
        "STANDARD-OBJECT" => (obj is LispInstance li2 && !li2.Class.IsBuiltIn) || obj is LispClass || obj is LispMethod || obj is LispCondition || obj is LispStream || obj is GenericFunction,
        // A forward-referenced placeholder is not a standard class yet; it becomes one
        // when the class is defined for real.
        "STANDARD-CLASS" => obj is LispClass lcs && !lcs.IsBuiltIn && !lcs.IsStructureClass
                            && !lcs.IsForwardReferenced,
        "FORWARD-REFERENCED-CLASS" => obj is LispClass lcf && lcf.IsForwardReferenced,
        "BUILT-IN-CLASS" => obj is LispClass lcb && lcb.IsBuiltIn,
        "CLASS" => obj is LispClass,
        "METHOD" => obj is LispMethod,
        "STANDARD-METHOD" => obj is LispMethod,
        // Fallback: check for struct type name, CLOS class hierarchy, or condition type hierarchy
        _ => (LispStruct.TryAs(obj, out var s) && StructTypeMatches(s, typeName))
          || (obj is LispInstance inst && ClassMatchesCPL(inst.Class, typeName))
          || (obj is LispInstanceCondition lic && ClassMatchesCPL(lic.Instance.Class, typeName))
          || (obj is LispCondition cond && ConditionTypeMatches(cond.ConditionTypeName, typeName))
          || (obj is GenericFunction gf2 && gf2.StoredClass != null && ClassMatchesCPL(gf2.StoredClass, typeName))
          || (obj is LispMethod lm2 && lm2.MetaClass != null && ClassMatchesCPL(lm2.MetaClass, typeName))
          // A generic function or method of the standard classes: its class is the system one, and
          // the metaobject classes above it (METAOBJECT, FUNCALLABLE-STANDARD-OBJECT) apply.
          || (obj is GenericFunction gf3 && gf3.StoredClass == null && IsGenericFunctionClass(gf3)
              && ClassOf(obj) is LispClass gfc && ClassMatchesCPL(gfc, typeName))
          || (obj is LispMethod lm3 && lm3.MetaClass == null
              && ClassOf(obj) is LispClass mc3 && ClassMatchesCPL(mc3, typeName))
    };

    /// <summary>Check if obj is a LispStruct that satisfies FLOAT type (for cross-compilation target-float structs).</summary>
    private static bool IsStructFloat(LispObject obj)
        => LispStruct.TryAs(obj, out var s) && (s.TypeName.Name is "SINGLE-FLOAT" or "DOUBLE-FLOAT"
            or "SHORT-FLOAT" or "LONG-FLOAT" or "FLOAT"
            || StructTypeMatches(s, "FLOAT"));

    /// <summary>Check if a struct's type matches a target type, considering :include hierarchy.</summary>
    private static bool StructTypeMatches(LispStruct s, string typeName)
    {
        if (s.TypeName.Name == typeName) return true;
        // Check class hierarchy for :include inheritance
        var cls = FindClassOrNil(s.TypeName) as LispClass;
        if (cls != null)
        {
            foreach (var ancestor in cls.ClassPrecedenceList)
            {
                if (ancestor.Name.Name == typeName) return true;
            }
        }
        return false;
    }

    // Check if an array object's element type matches a type specifier
    /// <summary>Check if a condition's type name matches a target type, considering the type hierarchy.</summary>
    private static bool ConditionTypeMatches(string condTypeName, string targetType)
    {
        if (condTypeName == targetType) return true;
        if (_typeAncestors.TryGetValue(condTypeName, out var ancestors))
            return ancestors.Contains(targetType);
        return false;
    }

    private static bool ArrayElementTypeMatches(LispObject obj, LispObject elemType)
    {
        // Expand deftype aliases in element type before matching
        if (elemType is Symbol etAS && TryGetTypeExpander(etAS, out var etAE))
            return ArrayElementTypeMatches(obj, Funcall(etAE));
        if (elemType is Cons etAC && etAC.Car is Symbol etAH && TryGetTypeExpander(etAH, out var etAE2))
        {
            var aa = ToList(etAC.Cdr).ToArray();
            return ArrayElementTypeMatches(obj, Funcall(etAE2, aa));
        }
        // A string holds CHARACTERs: the array is of the type when the element type upgrades to that.
        if (obj is LispString)
            return MatchesElementType(elemType, "CHARACTER");
        if (obj is LispVector v)
        {
            string et = v.ElementTypeName ?? "T";
            // T singleton means element-type T (not wildcard); wildcard is the Symbol "*"
            if (elemType is T) return et == "T";
            if (elemType is Symbol esym)
            {
                string etName = esym.Name;
                // (array t) only matches arrays with stored element type T
                if (etName == "T") return et == "T";
                return MatchesElementType(elemType, et);
            }
            // compound like (unsigned-byte 8)
            return MatchesElementType(elemType, et);
        }
        return false;
    }

    private static bool IsSpecializedIntegerElementType(string et) =>
        (et == "FIXNUM" || et.StartsWith("UNSIGNED-BYTE-", StringComparison.Ordinal)
                        || et.StartsWith("SIGNED-BYTE-", StringComparison.Ordinal))
        && LispVector.NumKindForElementType(et) != 0;

    /// <summary>The size a (VECTOR et SIZE) type speaks of: the dimension, not
    /// the fill pointer (CLHS VECTOR: SIZE is the array's dimension).</summary>
    private static int VectorDimension(LispVector v) => v.Rank == 1 ? v.Dimensions[0] : -1;

    // Check if a LispVector's ElementTypeName matches a compound element-type specifier like (unsigned-byte 8)
    private static bool MatchesElementType(LispObject elemTypeSpec, string storedET)
    {
        bool r = MatchesElementTypeCore(elemTypeSpec, storedET);
        // Upgrading an element type such as (or bit character) asks SUBTYPEP, which
        // publishes two values; TYPEP returns one.
        MultipleValues.Reset();
        return r;
    }

    private static bool MatchesElementTypeCore(LispObject elemTypeSpec, string storedET)
    {
        // Expand deftype aliases (e.g., unicode-char -> character) before matching
        if (elemTypeSpec is Symbol etAliasSym && TryGetTypeExpander(etAliasSym, out var etAliasExp))
            return MatchesElementType(Funcall(etAliasExp), storedET);
        if (elemTypeSpec is Cons etAliasCons && etAliasCons.Car is Symbol etAliasHead
            && TryGetTypeExpander(etAliasHead, out var etAliasExp2))
        {
            var aliasArgs = ToList(etAliasCons.Cdr).ToArray();
            return MatchesElementType(Funcall(etAliasExp2, aliasArgs), storedET);
        }
        // (array X) names the arrays whose element type is what X upgrades to
        // (CLHS 15.1.2.1): the same answer UPGRADED-ARRAY-ELEMENT-TYPE and MAKE-ARRAY give.
        // A specifier that cannot be upgraded (an unknown type name) keeps the rules below.
        if (!(elemTypeSpec is Symbol { Name: "*" }))
        {
            string? upgraded = null;
            try { upgraded = ParseElementTypeName(elemTypeSpec); }
            catch (LispErrorException) { }
            if (upgraded != null)
                return SameElementTypeName(upgraded, CanonicalElementTypeName(storedET));
        }
        // An array with specialized integer storage has exactly one element
        // type, and (array X) names it only when X upgrades to that same type
        // (CLHS 15.1.2.1): the specifier is asked what MAKE-ARRAY would build
        // for it. The loose rules below let a FIXNUM array pass as
        // (unsigned-byte 8) and an (unsigned-byte 8) array as FIXNUM, so a
        // TYPECASE picking a byte-vector writer took a FIXNUM vector.
        if (IsSpecializedIntegerElementType(storedET))
            return SameElementTypeName(ParseElementTypeName(elemTypeSpec), storedET);
        // NIL reads as the empty list, not as a symbol named NIL, so it would
        // otherwise fall past every case below to the "generic vector accepts
        // anything" line. It upgrades to NIL: an array of element type NIL can
        // hold nothing, and an ordinary vector is not one.
        if (elemTypeSpec is Nil) return storedET == "NIL";
        if (elemTypeSpec is Symbol esym)
        {
            string etName = esym.Name;
            return etName switch
            {
                "T" => storedET == "T",
                "CHARACTER" => storedET == "CHARACTER",
                "BASE-CHAR" or "STANDARD-CHAR" => storedET is "BASE-CHAR" or "STANDARD-CHAR",
                "BIT" => storedET == "BIT",
                "NIL" => storedET == "NIL",
                // FIXNUM has storage of its own. INTEGER, SIGNED-BYTE,
                // UNSIGNED-BYTE and FLOAT do not: they upgrade to T, so (array
                // integer) is (array t) and names neither a FIXNUM nor an
                // (unsigned-byte 8) array (SBCL answers the same).
                "FIXNUM" => storedET == "FIXNUM",
                "INTEGER" or "SIGNED-BYTE" or "UNSIGNED-BYTE" or "FLOAT" => storedET == "T",
                "SINGLE-FLOAT" or "SHORT-FLOAT" => storedET is "SINGLE-FLOAT" or "SHORT-FLOAT",
                "DOUBLE-FLOAT" or "LONG-FLOAT" => storedET is "DOUBLE-FLOAT" or "LONG-FLOAT",
                // Everything above is an element type arrays are specialized on
                // here, so what reaches this line is one that is not -- and an
                // element type with no specialization upgrades to T (CLHS
                // 15.1.2.1). (SIMPLE-ARRAY LOGGER-STATE *) therefore means
                // (SIMPLE-ARRAY T *) and an ordinary vector satisfies it: the
                // element type says what the array may hold, not what is in it.
                // NIL is excluded above, where it belongs -- it upgrades to NIL,
                // not to T.
                _ => storedET == etName || storedET == "T"
            };
        }
        if (elemTypeSpec is Cons etCons && etCons.Car is Symbol etHead)
        {
            string headN = etHead.Name;
            // Integer and float types: the array is of the type exactly when the
            // specifier upgrades to the array's element type.
            if (headN is "UNSIGNED-BYTE" or "SIGNED-BYTE" or "INTEGER" or "MOD" or "EQL"
                or "FLOAT" or "SHORT-FLOAT" or "SINGLE-FLOAT" or "DOUBLE-FLOAT" or "LONG-FLOAT")
                return SameElementTypeName(ParseElementTypeName(elemTypeSpec), storedET);
            if (headN == "COMPLEX")
            {
                // Arrays of (complex single-float) and (complex double-float) are
                // told apart (ARRAY-ELEMENT-TYPE reports each as itself); every
                // other complex element type upgrades to T, like general storage.
                string partName = etCons.Cdr is Cons pc && pc.Car is Symbol ps ? ps.Name : "*";
                char want = Runtime.ComplexElementPartClass("COMPLEX-" + partName);
                char have = storedET == "T" ? 'O'
                          : storedET == "COMPLEX" || storedET.StartsWith("COMPLEX-", System.StringComparison.Ordinal) ? Runtime.ComplexElementPartClass(storedET)
                          : '\0';
                return want == have;
            }
        }
        return storedET == "T"; // fallback: generic vector accepts anything
    }

    private static bool ClassMatchesCPL(LispClass cls, string typeName)
    {
        foreach (var c in cls.ClassPrecedenceList)
            if (c.Name.Name == typeName) return true;
        return false;
    }

    // --- Subtypep ---

    // Numeric type names that support interval type specifiers
    private static readonly HashSet<string> _numericTypeNames = new()
    {
        "INTEGER", "FIXNUM", "RATIONAL", "RATIO",
        "REAL", "NUMBER", "FLOAT",
        "SINGLE-FLOAT", "DOUBLE-FLOAT", "SHORT-FLOAT", "LONG-FLOAT"
        // Note: BIGNUM intentionally omitted: handled specially via CheckSubtype/BigNum logic
    };

    // Parse interval bound: * -> null (unbounded), (n) -> exclusive n, n -> inclusive n
    // Returns (value, inclusive) where null means unbounded
    private static (double? value, bool inclusive) ParseIntervalBound(LispObject? bound)
    {
        if (bound == null || (bound is Symbol bs && bs.Name == "*"))
            return (null, true);
        if (bound is Fixnum fi) return ((double)fi.Value, true);
        if (bound is Bignum bi) return ((double)bi.Value, true);
        if (bound is SingleFloat sf) return ((double)sf.Value, true);
        if (bound is DoubleFloat df) return (df.Value, true);
        if (bound is Cons bc && bc.Car != null)
        {
            // Exclusive bound: (n)
            if (bc.Car is Fixnum efi) return ((double)efi.Value, false);
            if (bc.Car is Bignum ebi) return ((double)ebi.Value, false);
            if (bc.Car is SingleFloat esf) return ((double)esf.Value, false);
            if (bc.Car is DoubleFloat edf) return (edf.Value, false);
        }
        return (null, true); // unknown -> treat as unbounded
    }

    // Extract numeric interval from type spec like (INTEGER 0 10) or (INTEGER * 10) etc.
    // Returns (baseType, low, lowInclusive, high, highInclusive) or null
    private static (string baseType, double? low, bool lowInc, double? high, bool highInc)? ParseNumericInterval(LispObject typeSpec)
    {
        if (typeSpec is Symbol sym)
        {
            // UNSIGNED-BYTE = (INTEGER 0 *), SIGNED-BYTE = (INTEGER * *)
            if (sym.Name == "UNSIGNED-BYTE") return ("INTEGER", 0, true, null, true);
            if (sym.Name == "SIGNED-BYTE") return ("INTEGER", null, true, null, true);
            // BIT = (INTEGER 0 1)
            if (sym.Name == "BIT") return ("INTEGER", 0, true, 1, true);
            // FIXNUM = (INTEGER most-negative-fixnum most-positive-fixnum)
            if (sym.Name == "FIXNUM") return ("INTEGER", (double)long.MinValue, true, (double)long.MaxValue, true);
            if (_numericTypeNames.Contains(sym.Name)) return (sym.Name, null, true, null, true);
            return null;
        }
        if (typeSpec is not Cons c) return null;
        if (c.Car is not Symbol headSym) return null;
        string head = headSym.Name;
        // (UNSIGNED-BYTE n) = (INTEGER 0 (2^n-1)), treat as (INTEGER 0 *)
        if (head == "UNSIGNED-BYTE")
        {
            var nb = c.Cdr is Cons nc ? nc.Car : null;
            if (nb == null || (nb is Symbol ss && ss.Name == "*")) return ("INTEGER", 0, true, null, true);
            if (nb is Fixnum nf) { double hi = Math.Pow(2, nf.Value) - 1; return ("INTEGER", 0, true, hi, true); }
            return ("INTEGER", 0, true, null, true);
        }
        if (head == "SIGNED-BYTE")
        {
            var nb = c.Cdr is Cons nc ? nc.Car : null;
            if (nb == null || (nb is Symbol ss && ss.Name == "*")) return ("INTEGER", null, true, null, true);
            if (nb is Fixnum nf) { double hi = Math.Pow(2, nf.Value - 1) - 1; double lo = -Math.Pow(2, nf.Value - 1); return ("INTEGER", lo, true, hi, true); }
            return ("INTEGER", null, true, null, true);
        }
        if (!_numericTypeNames.Contains(head)) return null;

        LispObject? lowSpec = c.Cdr is Cons lc ? lc.Car : null;
        LispObject? highSpec = c.Cdr is Cons lc2 && lc2.Cdr is Cons hc ? hc.Car : null;

        var (low, lowInc) = ParseIntervalBound(lowSpec);
        var (high, highInc) = ParseIntervalBound(highSpec);
        return (head, low, lowInc, high, highInc);
    }

    // Normalize exclusive bounds for integer types (discrete intervals):
    // (integer (n)) low-exclusive = integer > n = integer >= n+1
    // (integer * (n)) high-exclusive = integer < n = integer <= n-1
    private static (double? val, bool inc) NormalizeBound(double? val, bool inc, bool isLow, string baseType)
    {
        if (!val.HasValue || inc) return (val, inc);
        // exclusive bound for integer type: convert to inclusive
        if (baseType is "INTEGER" or "FIXNUM")
            return (isLow ? val.Value + 1.0 : val.Value - 1.0, true);
        return (val, inc);
    }

    // Check if numeric interval 1 is a subtype of numeric interval 2
    private static bool NumericIntervalSubtype(
        string base1, double? low1, bool lowInc1, double? high1, bool highInc1,
        string base2, double? low2, bool lowInc2, double? high2, bool highInc2)
    {
        // Check base type relationship
        if (!CheckSubtype(base1, base2)) return false;

        // For integer types, normalize exclusive bounds to inclusive
        (low1, lowInc1) = NormalizeBound(low1, lowInc1, true, base1);
        (high1, highInc1) = NormalizeBound(high1, highInc1, false, base1);
        (low2, lowInc2) = NormalizeBound(low2, lowInc2, true, base2);
        (high2, highInc2) = NormalizeBound(high2, highInc2, false, base2);

        // Now check interval containment: [low1,high1] subset-of [low2,high2]
        // low bound: low1 >= low2 (accounting for inclusive/exclusive)
        if (low2.HasValue)
        {
            if (!low1.HasValue) return false; // [*, ...] not subtype of [n, ...]
            double l1 = low1.Value, l2 = low2.Value;
            if (lowInc2)
            {
                // low2 is inclusive: need l1 >= l2
                if (l1 < l2) return false;
            }
            else
            {
                // low2 is exclusive: need l1 > l2, or l1 == l2 with l1 exclusive too
                if (l1 < l2) return false;
                if (l1 == l2 && lowInc1) return false; // inclusive doesn't fit in exclusive
            }
        }

        // high bound: high1 <= high2
        if (high2.HasValue)
        {
            if (!high1.HasValue) return false; // [..., *] not subtype of [..., n]
            double h1 = high1.Value, h2 = high2.Value;
            if (highInc2)
            {
                if (h1 > h2) return false;
            }
            else
            {
                if (h1 > h2) return false;
                if (h1 == h2 && highInc1) return false; // inclusive doesn't fit in exclusive
            }
        }

        return true;
    }

    // Per-thread set of type names expanded during a subtypep chain.
    // Once a type is expanded, it is NOT expanded again within the same subtypep call.
    // This prevents infinite recursion from circular deftypes like:
    //   (deftype rational (&optional lo hi) `(cl:rational ,lo ,hi))
    //   where cl:rational = rational, so expanding always produces the same compound type.
    // The set is cleared by Subtypep() at the top-level entry/exit.
    [ThreadStatic]
    private static HashSet<string>? s_expandingTypes;
    [ThreadStatic]
    private static int s_subtypepDepth;

    private static LispObject ExpandTypeSpecifier(LispObject typeSpec)
    {
        // Expand user-defined type specifiers (from deftype)
        if (typeSpec is Symbol sym && TryGetTypeExpander(sym, out var exp1))
        {
            var expanding = s_expandingTypes ??= new HashSet<string>();
            if (!expanding.Add(TypeExpanderKey(sym))) return typeSpec; // Already expanded in this chain
            return Funcall(exp1);
        }
        if (typeSpec is Cons cons)
        {
            if (cons.Car is Symbol sh && TryGetTypeExpander(sh, out var exp2))
            {
                var expanding = s_expandingTypes ??= new HashSet<string>();
                if (!expanding.Add(TypeExpanderKey(sh))) return typeSpec; // Already expanded in this chain
                var args2 = ToList(cons.Cdr).ToArray();
                return Funcall(exp2, args2);
            }
        }
        return typeSpec;
    }

    // Public entry point for typexpand-1: one step of deftype expansion.
    // Returns (expanded-type . expanded?) where expanded? is T if expansion happened.
    public static LispObject TypeExpand1(LispObject[] args)
    {
        if (args.Length < 1) throw new LispErrorException(new LispProgramError("TYPEXPAND-1: requires 1 argument"));
        var typeSpec = args[0];
        LispObject expanded;
        if (typeSpec is Symbol sym2 && TryGetTypeExpander(sym2, out var exp3))
            expanded = Funcall(exp3);
        else if (typeSpec is Cons cons2)
        {
            if (cons2.Car is Symbol sh2 && TryGetTypeExpander(sh2, out var exp4))
            {
                var args4 = ToList(cons2.Cdr).ToArray();
                expanded = Funcall(exp4, args4);
            }
            else
                expanded = typeSpec;
        }
        else
            expanded = typeSpec;
        bool didExpand = !ReferenceEquals(expanded, typeSpec) && !expanded.Equals(typeSpec);
        return new Cons(expanded, didExpand ? T.Instance : Nil.Instance);
    }

    // One DEFTYPE step: the expansion of TYPESPEC when its name (the symbol, or
    // the head of a compound specifier) has a DEFTYPE expander, else TYPESPEC.
    // EXPANDED says whether an expander ran, the same way MACROEXPAND-1 reports
    // that a macro function was called, so a DEFTYPE whose body returns an
    // EQUAL form still counts as an expansion.
    private static LispObject TypeExpandStep(LispObject typeSpec, out bool expanded)
    {
        if (typeSpec is Symbol sym && TryGetTypeExpander(sym, out var exp))
        {
            expanded = true;
            return Funcall(exp);
        }
        if (typeSpec is Cons cons && cons.Car is Symbol head && TryGetTypeExpander(head, out var cexp))
        {
            expanded = true;
            return Funcall(cexp, ToList(cons.Cdr).ToArray());
        }
        expanded = false;
        return typeSpec;
    }

    /// <summary>One step of DOTCL:TYPEXPAND-1: a DEFTYPE expansion, or else the
    /// built-in types SBCL defines as abbreviations of others: (MOD n),
    /// (UNSIGNED-BYTE n), (SIGNED-BYTE n) as INTEGER ranges and BOOLEAN as
    /// (MEMBER T NIL), with SB-EXT:TYPEXPAND-1's answers. type-i infers
    /// (INTEGER 0 4) from (MOD 5) this way.</summary>
    private static LispObject PublicTypeExpandStep(LispObject typeSpec, out bool expanded)
    {
        var result = TypeExpandStep(typeSpec, out expanded);
        if (expanded) return result;
        string? name = typeSpec is Symbol s0 && ReferenceEquals(s0.HomePackage, Startup.CL) ? s0.Name
                     : typeSpec is Cons c0 && c0.Car is Symbol h0 && ReferenceEquals(h0.HomePackage, Startup.CL) ? h0.Name
                     : null;
        LispObject? arg = typeSpec is Cons c1 && c1.Cdr is Cons a1 && a1.Cdr is Nil ? a1.Car : null;
        bool noArg = typeSpec is Symbol || (typeSpec is Cons c2 && (c2.Cdr is Nil || (arg is Symbol st && st.Name == "*")));
        LispObject? r = null;
        switch (name)
        {
            case "BOOLEAN" when typeSpec is Symbol || (typeSpec is Cons cb && cb.Cdr is Nil):
                r = List(Startup.Sym("MEMBER"), T.Instance, Nil.Instance);
                break;
            case "MOD" when arg is Fixnum mn && mn.Value > 0:
                r = List(Startup.Sym("INTEGER"), Fixnum.Make(0), Subtract(arg!, Fixnum.Make(1)));
                break;
            case "UNSIGNED-BYTE" when noArg:
                r = List(Startup.Sym("INTEGER"), Fixnum.Make(0));
                break;
            case "UNSIGNED-BYTE" when arg is Fixnum un && un.Value > 0:
                r = List(Startup.Sym("INTEGER"), Fixnum.Make(0),
                         Subtract(Ash(Fixnum.Make(1), un), Fixnum.Make(1)));
                break;
            case "SIGNED-BYTE" when noArg:
                r = Startup.Sym("INTEGER");
                break;
            case "SIGNED-BYTE" when arg is Fixnum sn && sn.Value > 0:
                var half = Ash(Fixnum.Make(1), Fixnum.Make(sn.Value - 1));
                r = List(Startup.Sym("INTEGER"), Negate(half), Subtract(half, Fixnum.Make(1)));
                break;
        }
        if (r == null) return typeSpec;
        expanded = true;
        return r;
    }

    private static void CheckTypexpandArgs(LispObject[] args, string name)
    {
        if (args.Length < 1 || args.Length > 2)
            throw new LispErrorException(new LispProgramError(
                $"{name}: wrong number of arguments: {args.Length} (expected 1 or 2)"));
    }

    // (dotcl:typexpand-1 type &optional env) => expansion, expandedp
    // Like MACROEXPAND-1 for type specifiers (SBCL's SB-EXT:TYPEXPAND-1). ENV is
    // accepted for the conventional signature; DEFTYPE expanders are global here,
    // so it does not change the result.
    public static LispObject TypexpandOne(LispObject[] args)
    {
        CheckTypexpandArgs(args, "TYPEXPAND-1");
        var result = PublicTypeExpandStep(args[0], out bool expanded);
        return MultipleValues.Values2(result, expanded ? T.Instance : Nil.Instance);
    }

    // (dotcl:typexpand type &optional env) => expansion, expandedp
    // Repeats TYPEXPAND-1 until the specifier is no longer a DEFTYPE form.
    // EXPANDEDP is true when at least one step ran. Only the top level is
    // expanded, as with MACROEXPAND: (or foo bar) is returned unchanged.
    public static LispObject Typexpand(LispObject[] args)
    {
        CheckTypexpandArgs(args, "TYPEXPAND");
        var type = args[0];
        bool ever = false;
        // A DEFTYPE that expands to itself (or grows without end) would loop here for
        // ever: an expansion seen before, or a very long chain, is an error.
        var seen = new System.Collections.Generic.List<LispObject>();
        while (true)
        {
            var next = PublicTypeExpandStep(type, out bool expanded);
            if (!expanded) break;
            ever = true;
            foreach (var prior in seen)
                if (Equal(prior, next) is not Nil)
                    throw new LispErrorException(new LispError(
                        "TYPEXPAND: the type specifier expands to itself: " + FormatObject(args[0], true)));
            if (seen.Count >= 256)
                throw new LispErrorException(new LispError(
                    "TYPEXPAND: too many expansions of " + FormatObject(args[0], true)));
            seen.Add(next);
            type = next;
        }
        return MultipleValues.Values2(type, ever ? T.Instance : Nil.Instance);
    }

    // Extract (car-type, cdr-type) strings from CONS compound type or null if not applicable
    private static (string car, string cdr)? ConsTypeArgs(LispObject typeSpec)
    {
        if (typeSpec is Cons c && c.Car is Symbol h && h.Name == "CONS")
        {
            var car = c.Cdr is Cons ca ? TypeSpecName(ca.Car) : "*";
            var cdr = c.Cdr is Cons cb && cb.Cdr is Cons cd ? TypeSpecName(cd.Car) : "*";
            return (car ?? "*", cdr ?? "*");
        }
        return null;
    }
    // Extract part type from COMPLEX compound type, or null if not COMPLEX
    // Returns "*" for bare COMPLEX, or the part type name for (COMPLEX type)
    private static string? ExtractComplexPartType(LispObject spec, string? name)
    {
        if (name == "COMPLEX") return "*"; // bare COMPLEX symbol
        if (spec is Cons c && c.Car is Symbol h && h.Name == "COMPLEX")
        {
            var arg = c.Cdr is Cons cc ? cc.Car : null;
            if (arg == null || (arg is Symbol ws && ws.Name == "*"))
                return "*";
            // For compound part types like (SINGLE-FLOAT 0.0 1.0), extract the head name
            return TypeSpecName(arg) ?? (arg is Cons ca && ca.Car is Symbol ch ? ch.Name : "REAL");
        }
        return null;
    }

    /// <summary>Extract the raw LispObject part type from a complex type specifier.</summary>
    private static LispObject? ExtractComplexPartTypeRaw(LispObject spec, string? name)
    {
        if (name == "COMPLEX") return null; // bare COMPLEX symbol -> no specific part type
        if (spec is Cons c && c.Car is Symbol h && h.Name == "COMPLEX")
        {
            var arg = c.Cdr is Cons cc ? cc.Car : null;
            if (arg == null || (arg is Symbol ws && ws.Name == "*"))
                return null;
            return arg;
        }
        return null;
    }

    // The upgraded part types of complexes, as a set of the three representations a
    // complex can have: rational parts, single-float parts, double-float parts.
    // (COMPLEX T1) holds the complexes whose parts are of the upgraded part type of T1
    // (CLHS 12.1.5.3, UPGRADED-COMPLEX-PART-TYPE), so (COMPLEX INTEGER) and
    // (COMPLEX RATIONAL) are the same type, and (COMPLEX FLOAT) is disjoint from both.
    //
    // Rational parts always upgrade to RATIONAL, float parts do not upgrade at
    // all: a part type that holds only some floats of a format, like
    // (FLOAT 0.0 1.0) or (SINGLE-FLOAT 0.0 1.0), is "exact": (COMPLEX X) then holds
    // the float complexes whose parts are both of type X (and every rational
    // complex if X holds a rational). Upgrading (FLOAT 0.0 1.0) to FLOAT, as SBCL
    // does, makes (COMPLEX SINGLE-FLOAT) a subtype of (COMPLEX (FLOAT 0.0 1.0)),
    // which ANSI SUBTYPEP-COMPLEX.8 rejects; upgrading only some ranges breaks
    // (COMPLEX T1) <: (COMPLEX T2) for T1 <: T2, which it requires too.
    internal const int ComplexRationalParts = 1, ComplexSingleParts = 2, ComplexDoubleParts = 4,
                       ComplexAllParts = 7;

    /// <summary>
    /// The set of complex representations that (COMPLEX PART-SPEC) holds. A part type
    /// that is not a subtype of REAL (T, NUMBER, ...) holds every complex.
    /// </summary>
    internal static int ComplexPartMask(LispObject? partSpec) => ComplexPartMask(partSpec, out _);

    /// <summary>
    /// Like ComplexPartMask; EXACT is true when PART-SPEC holds some but not all
    /// floats of a float format in the mask.
    /// </summary>
    internal static int ComplexPartMask(LispObject? partSpec, out bool exact)
    {
        exact = false;
        if (partSpec == null || partSpec is Symbol { Name: "*" }) return ComplexAllParts;
        if (partSpec is Nil) return 0;
        if (partSpec is T) return ComplexAllParts;
        string? head = partSpec is Symbol s ? s.Name
                     : partSpec is Cons c && c.Car is Symbol h ? h.Name : null;
        if (head != null && (partSpec is Symbol || IsBuiltinTypeName(head) || head is "MOD"))
        {
            int? m = head switch
            {
                "INTEGER" or "FIXNUM" or "BIGNUM" or "RATIONAL" or "RATIO" or "BIT"
                    or "SIGNED-BYTE" or "UNSIGNED-BYTE" or "MOD" => ComplexRationalParts,
                "SINGLE-FLOAT" or "SHORT-FLOAT" => ComplexSingleParts,
                "DOUBLE-FLOAT" or "LONG-FLOAT" => ComplexDoubleParts,
                "FLOAT" => ComplexSingleParts | ComplexDoubleParts,
                "REAL" => ComplexAllParts,
                "NUMBER" => ComplexAllParts,
                _ => null,
            };
            if (m is int known)
            {
                // (FLOAT 0.0 1.0), (SINGLE-FLOAT 0.0 1.0), (REAL 0 1): bounded, so
                // not all floats of a format.
                if (partSpec is Cons bc && (known & ~ComplexRationalParts) != 0 && HasNumericBound(bc.Cdr))
                    exact = true;
                return known;
            }
        }
        if (partSpec is Cons mc && mc.Car is Symbol { Name: "EQL" or "MEMBER" })
        {
            int m = 0;
            for (var p = mc.Cdr; p is Cons pc; p = pc.Cdr)
            {
                int part = ComplexPartClass(pc.Car);
                if (part == 0) return ComplexAllParts;
                m |= part;
            }
            exact = (m & ~ComplexRationalParts) != 0;
            return m;
        }
        // Anything else: the smallest set whose part type contains it.
        int found = ComplexAllParts;
        foreach (var (mask, spec) in s_complexPartSpecs.Value)
        {
            try
            {
                if (Subtypep(partSpec, spec) != Nil.Instance) { found = mask; break; }
            }
            catch { }
        }
        if (found != ComplexAllParts || IsRealSubtype(partSpec))
        {
            foreach (int r in new[] { ComplexSingleParts, ComplexDoubleParts })
            {
                if ((found & r) == 0) continue;
                try
                {
                    if (Subtypep(ComplexPartTypeSpec(r), partSpec) == Nil.Instance) exact = true;
                }
                catch { exact = true; }
            }
        }
        // The SUBTYPEP calls above publish two values; TYPEP returns one.
        MultipleValues.Reset();
        return found;
    }

    private static bool IsRealSubtype(LispObject spec)
    {
        try { return Subtypep(spec, Startup.Sym("REAL")) != Nil.Instance; }
        catch { return false; }
    }

    private static bool HasNumericBound(LispObject bounds)
    {
        for (var p = bounds; p is Cons pc; p = pc.Cdr)
            if (pc.Car is not Symbol { Name: "*" }) return true;
        return false;
    }

    private static readonly Lazy<(int, LispObject)[]> s_complexPartSpecs = new(() =>
        new (int, LispObject)[]
        {
            (0, Nil.Instance),
            (ComplexRationalParts, Startup.Sym("RATIONAL")),
            (ComplexSingleParts, Startup.Sym("SINGLE-FLOAT")),
            (ComplexDoubleParts, Startup.Sym("DOUBLE-FLOAT")),
            (ComplexSingleParts | ComplexDoubleParts, Startup.Sym("FLOAT")),
            (ComplexRationalParts | ComplexSingleParts, ComplexPartTypeSpec(ComplexRationalParts | ComplexSingleParts)),
            (ComplexRationalParts | ComplexDoubleParts, ComplexPartTypeSpec(ComplexRationalParts | ComplexDoubleParts)),
        });

    /// <summary>The representation of a real number as a complex part, or 0 for none.</summary>
    internal static int ComplexPartClass(LispObject part) => part switch
    {
        Fixnum or Bignum or Ratio => ComplexRationalParts,
        SingleFloat => ComplexSingleParts,
        DoubleFloat => ComplexDoubleParts,
        _ => 0,
    };

    /// <summary>The upgraded complex part type that a set of representations names.</summary>
    internal static LispObject ComplexPartTypeSpec(int mask) => mask switch
    {
        0 => Nil.Instance,
        ComplexRationalParts => Startup.Sym("RATIONAL"),
        ComplexSingleParts => Startup.Sym("SINGLE-FLOAT"),
        ComplexDoubleParts => Startup.Sym("DOUBLE-FLOAT"),
        ComplexSingleParts | ComplexDoubleParts => Startup.Sym("FLOAT"),
        ComplexRationalParts | ComplexSingleParts =>
            List(Startup.Sym("OR"), Startup.Sym("SINGLE-FLOAT"), Startup.Sym("RATIONAL")),
        ComplexRationalParts | ComplexDoubleParts =>
            List(Startup.Sym("OR"), Startup.Sym("DOUBLE-FLOAT"), Startup.Sym("RATIONAL")),
        _ => Startup.Sym("REAL"),
    };

    /// <summary>TYPEP of (COMPLEX PART-SPEC).</summary>
    internal static bool IsComplexOfParts(LispObject obj, LispObject? partSpec)
    {
        if (obj is not LispComplex cx) return false;
        int mask = ComplexPartMask(partSpec, out bool exact);
        if (exact)
        {
            if (ComplexPartClass(cx.Real) == ComplexRationalParts)
                return (mask & ComplexRationalParts) != 0;
            return IsTruthy(Typep(cx.Real, partSpec!)) && IsTruthy(Typep(cx.Imaginary, partSpec!));
        }
        if (mask == ComplexAllParts) return true;
        int have = ComplexPartClass(cx.Real) | ComplexPartClass(cx.Imaginary);
        return have != 0 && (have & ~mask) == 0;
    }

    // Extract raw LispObject car/cdr from CONS compound type
    private static (LispObject car, LispObject cdr)? ConsTypeArgsRaw(LispObject typeSpec)
    {
        if (typeSpec is Cons c && c.Car is Symbol h && h.Name == "CONS")
        {
            var car = c.Cdr is Cons ca ? ca.Car : (LispObject)Startup.Sym("*");
            var cdr = c.Cdr is Cons cb && cb.Cdr is Cons cd ? cd.Car : (LispObject)Startup.Sym("*");
            return (car, cdr);
        }
        return null;
    }
    private static string? TypeSpecName(LispObject obj) => obj switch
    {
        Symbol s => s.Name, T => "T", Nil => "NIL", _ => null
    };
    private static bool IsNilType(string? t) => t == "NIL";
    private static bool IsWildOrTop(string? t) => t == "*" || t == "T";
    private static bool SubtypepBool(string t1, string t2)
    {
        if (t1 == t2) return true;
        if (t2 == "T" || t2 == "*") return true;
        return CheckSubtype(t1, t2);
    }

    // Array type info: (elementType, rank) where rank=-1 means "*" (any rank)
    // Returns null if not an array/vector type
    /// <summary>
    /// Internal marker for STRING/SIMPLE-STRING element type.
    /// STRING accepts CHARACTER, BASE-CHAR, or NIL as element subtypes,
    /// but is not itself a subtype of any specific char type (asymmetric).
    /// </summary>
    private const string CharOrNilMarker = "CHAR-OR-NIL";

    private struct ArrayTypeInfo
    {
        public string ElemType; // "*", type name, or CharOrNilMarker
        public int Rank;        // -1 = any, else specific rank
        public List<int?>? Dims; // null = wildcard rank, else specific dims (null entry = *)
    }
    /// <summary>The element type name of a compound element specifier such as (UNSIGNED-BYTE 8)
    /// or (MEMBER 1 2): its upgraded name, so two specifiers meaning the same arrays compare
    /// equal. One that cannot be read gets a name no other element type has; it was
    /// treated as the wildcard "*" or as T, which made SUBTYPEP answer T for a vector of
    /// anything against (VECTOR (UNSIGNED-BYTE 8)).</summary>
    private static string ElementNameOfCompound(LispObject elemObj)
    {
        if (elemObj is Symbol { Name: "*" }) return "*";
        try { return ParseElementTypeName(elemObj); }
        catch (LispErrorException) { return "?" + FormatObject(elemObj, true); }
    }

    private static ArrayTypeInfo? ExtractArrayTypeInfo(LispObject spec)
    {
        string typeName;
        LispObject? rest = null;
        if (spec is Symbol sym) typeName = sym.Name;
        else if (spec is T) typeName = "T";
        else if (spec is Nil) typeName = "NIL";
        else if (spec is Cons c && c.Car is Symbol headSym)
        {
            typeName = headSym.Name;
            rest = c.Cdr;
        }
        else return null;

        string et = "*";
        LispObject? dimSpec = null;

        if (typeName is "ARRAY" or "SIMPLE-ARRAY")
        {
            if (rest is Cons r1)
            {
                // For element type: use TypeSpecName for symbols, but compound types
                // (like (INTEGER 0 0), (UNSIGNED-BYTE 8)) need to be upgraded too.
                // * means any; compound types that aren't * map to their upgraded name.
                var elemObj = r1.Car;
                // Compound element types like (INTEGER 0 0), (UNSIGNED-BYTE 8) upgrade to T
                et = TypeSpecName(elemObj) ?? ElementNameOfCompound(elemObj);
                if (r1.Cdr is Cons r2) dimSpec = r2.Car;
            }
        }
        else if (typeName == "VECTOR")
        {
            // (vector et) or (vector et size) = rank 1
            if (rest is Cons r1) { et = TypeSpecName(r1.Car) ?? ElementNameOfCompound(r1.Car); if (r1.Cdr is Cons r2) dimSpec = r2.Car; }
            return new ArrayTypeInfo { ElemType = et, Rank = 1, Dims = dimSpec == null ? null : ParseVectorDims(dimSpec) };
        }
        else if (typeName == "SIMPLE-VECTOR")
        {
            // SIMPLE-VECTOR = (SIMPLE-ARRAY T (*)); arg is size, not element type
            et = "T";
            if (rest is Cons r1) dimSpec = r1.Car; // (simple-vector size)
            return new ArrayTypeInfo { ElemType = et, Rank = 1, Dims = dimSpec == null ? null : ParseVectorDims(dimSpec) };
        }
        else if (typeName is "BIT-VECTOR" or "SIMPLE-BIT-VECTOR")
        {
            et = "BIT";
            if (rest is Cons r1) dimSpec = r1.Car;
            return new ArrayTypeInfo { ElemType = et, Rank = 1, Dims = dimSpec == null ? null : ParseVectorDims(dimSpec) };
        }
        // STRING/SIMPLE-STRING: element type is CHARACTER or BASE-CHAR or NIL (nil-vectors-are-strings).
        // Use special marker CharOrNilMarker so that CHARACTER/BASE-CHAR/NIL can be confirmed as subtypes
        // but CharOrNilMarker itself is NOT confirmed as subtype of specific char types (asymmetric).
        else if (typeName is "STRING" or "SIMPLE-STRING")
        {
            LispObject? sizeSpec = rest is Cons rs1 ? rs1.Car : null;
            return new ArrayTypeInfo { ElemType = CharOrNilMarker, Rank = 1,
                                       Dims = sizeSpec == null ? null : ParseVectorDims(sizeSpec) };
        }
        else if (typeName is "BASE-STRING" or "SIMPLE-BASE-STRING")
        {
            LispObject? sizeSpec = rest is Cons rs1 ? rs1.Car : null;
            return new ArrayTypeInfo { ElemType = "BASE-CHAR", Rank = 1,
                                       Dims = sizeSpec == null ? null : ParseVectorDims(sizeSpec) };
        }
        else return null;

        // Parse dimension spec for ARRAY/SIMPLE-ARRAY
        if (dimSpec == null || (dimSpec is Symbol ds0 && ds0.Name == "*"))
            return new ArrayTypeInfo { ElemType = et, Rank = -1, Dims = null };
        if (dimSpec is Nil) // NIL = 0-dimensional
            return new ArrayTypeInfo { ElemType = et, Rank = 0, Dims = new List<int?>() };
        if (dimSpec is Fixnum rf)
            return new ArrayTypeInfo { ElemType = et, Rank = SizeSpecInt(rf.Value), Dims = null };
        if (dimSpec is Cons dimList)
        {
            var dims = new List<int?>();
            LispObject cur = dimSpec;
            while (cur is Cons dc) {
                dims.Add(dc.Car is Fixnum df ? (int?)SizeSpecInt(df.Value) : null);
                cur = dc.Cdr;
            }
            return new ArrayTypeInfo { ElemType = et, Rank = dims.Count, Dims = dims };
        }
        return new ArrayTypeInfo { ElemType = et, Rank = -1, Dims = null };
    }
    /// <summary>A size, rank or dimension written in a type specifier, as an int that no real size
    /// equals when it is beyond the int range (a cast would wrap it onto a small real size).</summary>
    internal static int SizeSpecInt(long v) => v >= 0 && v <= int.MaxValue ? (int)v : (v < 0 ? -2 : int.MaxValue);

    private static List<int?> ParseVectorDims(LispObject dimSpec)
    {
        if (dimSpec is Symbol ds && ds.Name == "*") return new List<int?> { null };
        if (dimSpec is Fixnum df) return new List<int?> { SizeSpecInt(df.Value) };
        return new List<int?> { null };
    }
    private static bool ArrayDimsSubtype(ArrayTypeInfo a1, ArrayTypeInfo a2)
    {
        // a2.Rank == -1 means any rank -> always ok
        if (a2.Rank == -1) return true;
        // a1.Rank == -1 means any rank -> not necessarily subtype of specific rank
        if (a1.Rank == -1) return false;
        if (a1.Rank != a2.Rank) return false;
        // Same rank: check specific dimension sizes
        if (a2.Dims == null) return true; // a2 doesn't constrain sizes (rank-only spec)
        // a2.Dims is all-wildcards -> equivalent to no constraint
        if (a2.Dims.All(d => d == null)) return true;
        if (a1.Dims == null) return false; // a1 is unconstrained but a2 has specific sizes
        for (int i = 0; i < a1.Dims.Count && i < a2.Dims.Count; i++)
        {
            if (a2.Dims[i] == null) continue; // a2's dim is * -> ok
            if (a1.Dims[i] == null) return false; // a1's dim is * but a2 requires specific
            if (a1.Dims[i] != a2.Dims[i]) return false;
        }
        return true;
    }
    /// <summary>
    /// Upgrade an array element type name to the canonical upgraded type.
    /// Per CLHS 15.1.2.1, (ARRAY type1) is a subtype of (ARRAY type2) iff
    /// upgraded-array-element-type of both are the same type.
    /// </summary>
    private static string UpgradeArrayElemType(string et)
    {
        return et switch {
            "*" => "*",
            "BIT" => "BIT",
            "CHARACTER" => "CHARACTER",
            "BASE-CHAR" or "STANDARD-CHAR" => "BASE-CHAR",
            "NIL" => "NIL",
            CharOrNilMarker => CharOrNilMarker,
            _ => "T"
        };
    }

    private static bool ArrayElemSubtype(string et1, string et2)
    {
        if (et2 == "*") return true;    // et2 is wildcard -> always ok
        if (et1 == "*") return false;   // et1 is any but et2 requires specific
        // CHAR-OR-NIL is an internal type for STRING/SIMPLE-STRING element matching
        if (et2 == CharOrNilMarker) return et1 is "CHARACTER" or "BASE-CHAR" or "STANDARD-CHAR" or "NIL";
        if (et1 == CharOrNilMarker) return false;
        // Per CLHS 15.1.2.1: (ARRAY t1) <: (ARRAY t2) iff upgraded types are the same
        return UpgradeArrayElemType(et1) == UpgradeArrayElemType(et2);
    }

    // CType routing metrics, off unless asked for: (dotcl:%ctype-stats t) turns
    // collection on and resets, (dotcl:%ctype-stats) reports. Counting used to be
    // unconditional, which put an interlocked increment on every SUBTYPEP; a
    // measurement cost the shipping runtime paid forever for a diagnostic that was
    // written as temporary. Plain increments: a lost count under threads is
    // acceptable in a diagnostic, a lock prefix in SUBTYPEP is not.
    private static bool s_ctypeStatsOn;
    private static long s_ctypeHits;
    private static long s_ctypeMisses;
    private static long s_ctypeErrors;

    public static void SetCTypeStats(bool on)
    {
        s_ctypeHits = s_ctypeMisses = s_ctypeErrors = 0;
        s_ctypeStatsOn = on;
    }

    public static string CTypeStats() =>
        s_ctypeStatsOn || s_ctypeHits + s_ctypeMisses + s_ctypeErrors > 0
            ? $"hits={s_ctypeHits} misses={s_ctypeMisses} errors={s_ctypeErrors} " +
              $"rate={s_ctypeHits * 100 / Math.Max(1, s_ctypeHits + s_ctypeMisses)}%"
            : "collection off; (dotcl:%ctype-stats t) to start counting";

    // SUBTYPEP of two COMMON-LISP symbols (a library asking (SUBTYPEP 'CHARACTER 'BASE-CHAR) once per string,
    // UIOP's STRCAT among them) is a fact about the standard type lattice. The answer, both values, is kept
    // until a DEFTYPE is registered (TypeExpanderEpoch moves); a name outside COMMON-LISP is never cached.
    private static System.Collections.Concurrent.ConcurrentDictionary<(Symbol, Symbol), (LispObject, LispObject)>? _lz_s_clSubtypepCache;
    private static System.Collections.Concurrent.ConcurrentDictionary<(Symbol, Symbol), (LispObject, LispObject)> s_clSubtypepCache => System.Threading.Volatile.Read(ref _lz_s_clSubtypepCache) ?? System.Threading.Interlocked.CompareExchange(ref _lz_s_clSubtypepCache, new(), null) ?? _lz_s_clSubtypepCache!;
    private static int s_clSubtypepEpoch = -1;

    /// <summary>Counts the SUBTYPEP calls answered from the COMMON-LISP pair cache; a test reads it.</summary>
    [ThreadStatic] public static long SubtypepPairCacheHits;

    public static LispObject Subtypep(LispObject type1, LispObject type2)
    {
        if (type1 is Symbol a && type2 is Symbol b && s_subtypepDepth == 0
            && ReferenceEquals(a.HomePackage, Startup.CL) && ReferenceEquals(b.HomePackage, Startup.CL))
        {
            int epoch = System.Threading.Volatile.Read(ref TypeExpanderEpoch);
            if (epoch != System.Threading.Volatile.Read(ref s_clSubtypepEpoch))
            {
                s_clSubtypepCache.Clear();
                System.Threading.Volatile.Write(ref s_clSubtypepEpoch, epoch);
            }
            if (s_clSubtypepCache.TryGetValue((a, b), out var hit))
            {
                SubtypepPairCacheHits++;
                MultipleValues.SetPair(hit.Item1, hit.Item2);
                return hit.Item1;
            }
            var r = SubtypepUncached(type1, type2);
            var mv = MultipleValues.Get();
            if (mv.Length == 2 && epoch == System.Threading.Volatile.Read(ref TypeExpanderEpoch))
                s_clSubtypepCache[(a, b)] = (mv[0], mv[1]);
            return r;
        }
        return SubtypepUncached(type1, type2);
    }

    private static LispObject SubtypepUncached(LispObject type1, LispObject type2)
    {
        bool isTopLevel = s_subtypepDepth == 0;
        s_subtypepDepth++;
        try
        {
            return SubtypepImpl(type1, type2);
        }
        finally
        {
            if (--s_subtypepDepth == 0)
                s_expandingTypes?.Clear(); // Reset for next subtypep call
        }
    }

    /// <summary>The primary value of SUBTYPEP for a runtime entry that only wants the answer: the
    /// pair SUBTYPEP published is dropped, so a caller that returns a single value is not left with
    /// a stale second value.</summary>
    public static LispObject SubtypepClean(LispObject type1, LispObject type2)
    {
        var r = Primary(Subtypep(type1, type2));
        MultipleValues.Reset();
        return r;
    }

    public static LispObject SubtypepMv(LispObject type1, LispObject type2)
        => MultipleValues.Boxed(Subtypep(type1, type2));
    public static LispObject SubtypepPrimary(LispObject type1, LispObject type2)
        => MultipleValues.PrimaryAlone(Subtypep(type1, type2));
    public static LispObject SubtypepPair(LispObject type1, LispObject type2)
        => MultipleValues.Paired(Subtypep(type1, type2));
    /// <summary>SUBTYPEP at the tail of a body whose caller passed a value mode.</summary>
    public static LispObject SubtypepMode(LispObject type1, LispObject type2, int mode) =>
        mode == MultipleValues.ModePrimary ? SubtypepPrimary(type1, type2)
                                           : MultipleValues.PairMode(MultipleValues.Paired(Subtypep(type1, type2)), mode);

    /// <summary>An object that can never be a type specifier (a number, character,
    /// string, vector, hash table, package or function) given to TYPEP or SUBTYPEP.</summary>
    /// <summary>A COMMON-LISP compound type specifier given to SUBTYPEP with the wrong
    /// shape (a dotted argument list, the wrong number of arguments, a bare AND / OR /
    /// MEMBER / NOT / EQL / SATISFIES, or VALUES) signals, as TYPEP does.</summary>
    private static void CheckCompoundShape(LispObject spec, int depth)
    {
        if (depth > 20) return;
        if (spec is Symbol bare && ReferenceEquals(bare.HomePackage, Startup.CL)
            && bare.Name is "AND" or "OR" or "MEMBER" or "NOT" or "EQL" or "SATISFIES" or "MOD" or "VALUES")
            throw InvalidCompoundTypeSpecifier(spec);
        if (spec is not Cons c || c.Car is not Symbol head || !ReferenceEquals(head.HomePackage, Startup.CL))
            return;
        int n = 0;
        var tail = c.Cdr;
        for (; tail is Cons tc; tail = tc.Cdr) n++;
        if (tail is not Nil) throw InvalidCompoundTypeSpecifier(spec);
        if (CompoundTypeArgLimits.TryGetValue(head.Name, out var lim) && (n < lim.Min || n > lim.Max))
            throw InvalidCompoundTypeSpecifier(spec);
        if (head.Name is "AND" or "OR" or "NOT")
            for (var a = c.Cdr; a is Cons ac; a = ac.Cdr) CheckCompoundShape(ac.Car, depth + 1);
    }

    internal static LispObject TypeSpecifierType()
        => List(Startup.Sym("OR"), Startup.Sym("CONS"), Startup.Sym("SYMBOL"), Startup.Sym("CLASS"));

    private static void CheckTypeSpecifierObject(LispObject spec)
    {
        if (spec is Number or LispChar or LispString or LispVector or LispHashTable or Package or LispFunction
            or LispPathname or LispReadtable or LispRandomState or LispStream or LispInstance or LispCondition or LispMethod || (LispStruct.TryAs(spec, out _) && spec is not LispClass))
            throw new LispErrorException(new LispTypeError("invalid type specifier: " + FormatObject(spec, true), spec, TypeSpecifierType()));
    }

    private static LispObject SubtypepImpl(LispObject type1, LispObject type2)
    {
        if (type1 is not (Symbol or Nil or T or Cons or LispClass)) CheckTypeSpecifierObject(type1);
        if (type2 is not (Symbol or Nil or T or Cons or LispClass)) CheckTypeSpecifierObject(type2);
        CheckCompoundShape(type1, 0);
        CheckCompoundShape(type2, 0);
        type1 = ReplaceExactSatisfies(type1);
        type2 = ReplaceExactSatisfies(type2);
        // If both arguments are the same symbol, it's trivially a subtype of itself
        if (type1 is Symbol && ReferenceEquals(type1, type2))
        {
            MultipleValues.SetPair(T.Instance, T.Instance);
            return T.Instance;
        }

        // Expand user-defined types first
        var expanded1 = ExpandTypeSpecifier(type1);
        if (!ReferenceEquals(expanded1, type1)) return Subtypep(expanded1, type2);
        var expanded2 = ExpandTypeSpecifier(type2);
        if (!ReferenceEquals(expanded2, type2)) return Subtypep(type1, expanded2);

        // Normalize trivial compound types: (AND) -> T, (OR) -> NIL, (NOT T) -> NIL, (NOT NIL) -> T
        type1 = NormalizeTrivialCompound(type1);
        type2 = NormalizeTrivialCompound(type2);

        // Phase 2: CType-based subtypep routing
        try
        {
            var ct1 = TypeParser.Parse(type1);
            var ct2 = TypeParser.Parse(type2);
            var (result, certain) = CTypeOps.Subtypep(ct1, ct2);
            // A symbol that names no type says nothing about which objects it
            // holds, so only a YES is an answer (NIL <: X, X <: T, X <: X, ...).
            // Like SBCL, any NO is uncertain then.
            if (!result && (CTypeOps.ContainsUnknownName(ct1) || CTypeOps.ContainsUnknownName(ct2)))
            {
                if (!certain)
                {
                    try
                    {
                        if (SubtypepByName(type1, type2) != Nil.Instance)
                        {
                            MultipleValues.SetPair(T.Instance, T.Instance);
                            return T.Instance;
                        }
                    }
                    catch { }
                }
                MultipleValues.SetPair(Nil.Instance, Nil.Instance);
                return Nil.Instance;
            }
            if (certain)
            {
                if (s_ctypeStatsOn) s_ctypeHits++;
                MultipleValues.SetPair(result ? T.Instance : Nil.Instance, T.Instance);
                return result ? T.Instance : Nil.Instance;
            }
            if (CTypeOps.HasMemberWitness(ct1, ct2, type1, type2))
            {
                MultipleValues.SetPair(Nil.Instance, T.Instance);
                return Nil.Instance;
            }
            if (s_ctypeStatsOn) s_ctypeMisses++;
        }
        catch
        {
            if (s_ctypeStatsOn) s_ctypeErrors++;
        }
        return SubtypepByName(type1, type2);
    }

    /// <summary>The rules on type specifiers that the CType algebra does not cover.</summary>
    private static LispObject SubtypepByName(LispObject type1, LispObject type2)
    {
        string? name1 = TypeSpecToName(type1);
        string? name2 = TypeSpecToName(type2);

        // NIL is the bottom type: subtype of everything (CLHS 4.2.2)
        if (name1 == "NIL")
        {
            MultipleValues.SetPair(T.Instance, T.Instance);
            return T.Instance;
        }

        if (name1 != null && name2 != null)
        {
            // A symbol naming no type at all is compared by name below, which would
            // match a same-named class or type of some other package. Nothing is
            // known about it, so the answer is uncertain.
            if (name2 != "T" && (IsUnknownTypeSymbol(type1) || IsUnknownTypeSymbol(type2)))
            {
                MultipleValues.SetPair(Nil.Instance, Nil.Instance);
                return Nil.Instance;
            }
            bool result = CheckSubtype(name1, name2)
                || (ClassOfTypeSpecifier(type1) is LispClass cls1
                    && ClassSubtypeOfSpecifier(cls1, type2, name2));
            if (result)
            {
                MultipleValues.SetPair(T.Instance, T.Instance);
                return T.Instance;
            }
            // If name1 is not a known built-in type, not a registered user type (deftype),
            // and not a CLOS class, we cannot be certain it's not a subtype: return uncertain.
            // Per CLHS: subtypep may return (nil nil) when it cannot determine the relationship.
            bool type1Known = _typeAncestors.ContainsKey(name1)
                || (type1 is Symbol known1 && TryGetTypeExpander(known1, out _))
                || ClassOfTypeSpecifier(type1) != null;
            if (!type1Known)
            {
                MultipleValues.SetPair(Nil.Instance, Nil.Instance);
                return Nil.Instance;
            }
            MultipleValues.SetPair(Nil.Instance, T.Instance);
            return Nil.Instance;
        }

        // Handle numeric interval type specifiers
        var interval1 = ParseNumericInterval(type1);
        var interval2 = ParseNumericInterval(type2);
        if (interval1.HasValue && interval2.HasValue)
        {
            var (base1, low1, lowInc1, high1, highInc1) = interval1.Value;
            var (base2, low2, lowInc2, high2, highInc2) = interval2.Value;
            bool result = NumericIntervalSubtype(base1, low1, lowInc1, high1, highInc1,
                                                  base2, low2, lowInc2, high2, highInc2);
            MultipleValues.SetPair(result ? T.Instance : Nil.Instance, T.Instance);
            return result ? T.Instance : Nil.Instance;
        }
        // type1 is compound numeric but type2 is a plain name
        if (interval1.HasValue && name2 != null)
        {
            var (base1, _, _, _, _) = interval1.Value;
            // Special: BIGNUM = integers entirely outside FIXNUM range.
            // Must use raw cons bounds to avoid double-precision loss near fixnum boundaries.
            if (name2 == "BIGNUM" && base1 == "INTEGER" && type1 is Cons intCons)
            {
                var rawLow = intCons.Cdr is Cons lbc ? lbc.Car : null;
                var rawHigh = intCons.Cdr is Cons lbc2 && lbc2.Cdr is Cons hbc ? hbc.Car : null;
                bool unboundedLow = rawLow == null || (rawLow is Symbol ws1 && ws1.Name == "*");
                bool unboundedHigh = rawHigh == null || (rawHigh is Symbol ws2 && ws2.Name == "*");
                // (INTEGER n n) where n is Bignum: singleton bignum range
                if (rawLow is Bignum && rawHigh is Bignum)
                { MultipleValues.SetPair(T.Instance, T.Instance); return T.Instance; }
                // (INTEGER (max-fixnum) *): exclusive bound at MOST-POSITIVE-FIXNUM = positive bignums
                if (unboundedHigh && rawLow is Cons lowExcl && lowExcl.Car is Fixnum lef && lef.Value == long.MaxValue)
                { MultipleValues.SetPair(T.Instance, T.Instance); return T.Instance; }
                // (INTEGER * (min-fixnum)): exclusive bound at MOST-NEGATIVE-FIXNUM = negative bignums
                if (unboundedLow && rawHigh is Cons highExcl && highExcl.Car is Fixnum hef && hef.Value == long.MinValue)
                { MultipleValues.SetPair(T.Instance, T.Instance); return T.Instance; }
                // (INTEGER n n) where n is Fixnum: definitely not a bignum
                if (rawLow is Fixnum && rawHigh is Fixnum)
                { MultipleValues.SetPair(Nil.Instance, T.Instance); return Nil.Instance; }
                // Otherwise uncertain
                MultipleValues.SetPair(Nil.Instance, Nil.Instance);
                return Nil.Instance;
            }
            bool result = CheckSubtype(base1, name2);
            MultipleValues.SetPair(result ? T.Instance : Nil.Instance, T.Instance);
            return result ? T.Instance : Nil.Instance;
        }

        // type1 is a plain name, type2 is a numeric interval: check disjointness
        if (name1 != null && interval2.HasValue)
        {
            var (base2, low2, _, high2, _) = interval2.Value;
            // If name1's hierarchy doesn't include base2's hierarchy and vice versa, they're disjoint
            bool sub = CheckSubtype(name1, base2);
            bool super = CheckSubtype(base2, name1);
            if (sub)
            {
                // name1 subset-of base2, but we must also check if interval bounds constrain it.
                // BIGNUM and INTEGER are unbounded, so they're NOT subtypes of any bounded interval.
                // FIXNUM has a fixed range, so check against interval bounds.
                bool interval2Bounded = low2.HasValue || high2.HasValue;
                if (interval2Bounded && name1 is "BIGNUM" or "INTEGER")
                {
                    // BIGNUM/INTEGER can exceed any finite bound
                    MultipleValues.SetPair(Nil.Instance, T.Instance); return Nil.Instance;
                }
                if (interval2Bounded && name1 == "FIXNUM")
                {
                    // FIXNUM range: long.MinValue to long.MaxValue
                    bool fitsLow = !low2.HasValue || low2.Value <= (double)long.MinValue;
                    bool fitsHigh = !high2.HasValue || high2.Value >= (double)long.MaxValue;
                    bool fits = fitsLow && fitsHigh;
                    MultipleValues.SetPair(fits ? T.Instance : Nil.Instance, T.Instance);
                    return fits ? T.Instance : Nil.Instance;
                }
                MultipleValues.SetPair(T.Instance, T.Instance); return T.Instance;
            }
            if (!super) { MultipleValues.SetPair(Nil.Instance, T.Instance); return Nil.Instance; }
            // name1 is a supertype of base2: not a subtype of the interval
            MultipleValues.SetPair(Nil.Instance, T.Instance); return Nil.Instance;
        }

        // Handle ARRAY/VECTOR compound type specifiers
        var arr1 = ExtractArrayTypeInfo(type1);
        var arr2 = ExtractArrayTypeInfo(type2);
        if (arr1.HasValue && arr2.HasValue)
        {
            bool elemOk = ArrayElemSubtype(arr1.Value.ElemType, arr2.Value.ElemType);
            bool dimsOk = ArrayDimsSubtype(arr1.Value, arr2.Value);
            bool res = elemOk && dimsOk;
            // Also check simple-array constraint
            bool simple1 = type1 is Cons c1h && c1h.Car is Symbol cs1 && cs1.Name.Contains("SIMPLE");
            if (!simple1 && name1 != null) simple1 = name1.Contains("SIMPLE");
            bool simpleRequired = type2 is Cons c2h && c2h.Car is Symbol cs2 && cs2.Name.Contains("SIMPLE");
            if (!simpleRequired && name2 != null) simpleRequired = name2.Contains("SIMPLE");
            if (simpleRequired && !simple1) res = false;
            MultipleValues.SetPair(res ? T.Instance : Nil.Instance, T.Instance);
            return res ? T.Instance : Nil.Instance;
        }
        // arr1 is array type but arr2 is plain name (non-array)
        if (arr1.HasValue && name2 != null)
        {
            bool isRank1 = arr1.Value.Rank == 1;
            bool isCharElem = arr1.Value.ElemType is "CHARACTER" or "BASE-CHAR" or "STANDARD-CHAR" or "NIL";
            bool isBaseElem = arr1.Value.ElemType is "BASE-CHAR" or "STANDARD-CHAR";
            bool isSimple = type1 is Cons c1s && c1s.Car is Symbol cs1s && cs1s.Name.Contains("SIMPLE");
            if (!isSimple && name1 != null) isSimple = name1.Contains("SIMPLE");
            bool res = name2 is "ARRAY" or "T" or "ATOM" ? true :
                       (name2 is "SEQUENCE" && isRank1) ? true :
                       (name2 == "VECTOR" && isRank1) ? true :
                       (name2 == "STRING" && isRank1 && isCharElem) ? true :
                       (name2 == "SIMPLE-STRING" && isRank1 && isCharElem && isSimple) ? true :
                       (name2 == "BASE-STRING" && isRank1 && isBaseElem) ? true :
                       (name2 == "SIMPLE-BASE-STRING" && isRank1 && isBaseElem && isSimple) ? true :
                       (name2 == "SIMPLE-ARRAY" && arr1.Value.ElemType != "*") ? false : // conservative
                       false;
            MultipleValues.SetPair(res ? T.Instance : Nil.Instance, T.Instance);
            return res ? T.Instance : Nil.Instance;
        }
        // arr2 is array type but arr1 is plain name (non-compound)
        if (arr2.HasValue && name1 != null)
        {
            bool res = name1 is "ARRAY" or "SIMPLE-ARRAY" ?
                (arr2.Value.ElemType == "*" && arr2.Value.Rank == -1) :
                false;
            if (!res)
            {
                // Check if name1 is an array subtype that matches arr2
                var info1 = ExtractArrayTypeInfo(Startup.Sym(name1));
                if (info1.HasValue)
                {
                    bool elemOk = ArrayElemSubtype(info1.Value.ElemType, arr2.Value.ElemType);
                    bool dimsOk = ArrayDimsSubtype(info1.Value, arr2.Value);
                    res = elemOk && dimsOk;
                    // simple constraint: info1 must be simple if arr2 requires it
                    if (res && arr2.Value.ElemType != "*")
                    {
                        bool simpleRequired2 = type2 is Cons c2s && c2s.Car is Symbol cs2s && cs2s.Name.Contains("SIMPLE");
                        bool isSimple1 = name1.Contains("SIMPLE");
                        if (simpleRequired2 && !isSimple1) res = false;
                    }
                }
            }
            MultipleValues.SetPair(res ? T.Instance : Nil.Instance, T.Instance);
            return res ? T.Instance : Nil.Instance;
        }

        // Handle COMPLEX type specifiers: (COMPLEX T1) <: (COMPLEX T2) iff the
        // upgraded part type of T1 is a subtype of that of T2 (CLHS 12.1.5.3).
        {
            var cx1 = ExtractComplexPartType(type1, name1);
            var cx2 = ExtractComplexPartType(type2, name2);
            bool exact1 = false, exact2 = false;
            int? m1 = cx1 == null ? null : ComplexPartMask(ExtractComplexPartTypeRaw(type1, name1), out exact1);
            int? m2 = cx2 == null ? null : ComplexPartMask(ExtractComplexPartTypeRaw(type2, name2), out exact2);
            // An exact part type is compared by the algebra (CType) or not at all.
            if (exact1 || exact2) { m1 = null; m2 = null; cx1 = cx2 = null; }
            if (m1 is int a1 && m2 is int a2)
            {
                bool res = (a1 & ~a2) == 0;
                MultipleValues.SetPair(res ? T.Instance : Nil.Instance, T.Instance);
                return res ? T.Instance : Nil.Instance;
            }
            if (m1 is int b1 && name2 != null)
            {
                // (COMPLEX type) <: COMPLEX, NUMBER, T
                bool res = b1 == 0 || name2 is "COMPLEX" or "NUMBER" or "T" or "ATOM";
                MultipleValues.SetPair(res ? T.Instance : Nil.Instance, T.Instance);
                return res ? T.Instance : Nil.Instance;
            }
            if (m2 is int && name1 != null && name1 is not ("NIL" or "EXTENDED-CHAR"))
            {
                // A non-empty named type is not a subtype of a complex type smaller than COMPLEX.
                MultipleValues.SetPair(Nil.Instance, T.Instance);
                return Nil.Instance;
            }
        }

        // Handle CONS compound type specifiers
        // (CONS A B): car is of type A, cdr is of type B. * means any type (same as T).
        // (CONS NIL ...) or (CONS ... NIL) = empty type (subtype of everything)
        // (CONS * *) = (CONS T T) = CONS (all conses)
        var cons1 = ConsTypeArgs(type1); // null if not CONS compound
        var cons2 = ConsTypeArgs(type2);
        // Normalize: CONS symbol -> (CONS * *)
        var (car1, cdr1) = cons1 ?? (name1 == "CONS" ? ("*", "*") : (null!, null!));
        var (car2, cdr2) = cons2 ?? (name2 == "CONS" ? ("*", "*") : (null!, null!));
        if (car1 != null)
        {
            // (CONS NIL ...) or (CONS ... NIL) is empty type: subtype of everything
            if (IsNilType(car1) || IsNilType(cdr1))
            { MultipleValues.SetPair(T.Instance, T.Instance); return T.Instance; }

            if (car2 != null)
            {
                // type2 with NIL component: only empty types are subtypes
                if (IsNilType(car2) || IsNilType(cdr2))
                { MultipleValues.SetPair(Nil.Instance, T.Instance); return Nil.Instance; }

                // (CONS A B) <: (CONS C D) iff A <: C and B <: D (treating * as T)
                // Use raw LispObjects for compound type specifiers (OR, AND, etc.)
                var raw1 = ConsTypeArgsRaw(type1);
                var raw2 = ConsTypeArgsRaw(type2);
                bool carOk, cdrOk;
                bool certain = true;
                if (raw1.HasValue && raw2.HasValue)
                {
                    // Check wildcardness on the actual raw LispObject, not the string from ConsTypeArgs.
                    // ConsTypeArgs maps compound types (e.g. (satisfies foo)) to "*" which is
                    // indistinguishable from a true wildcard, causing false positives.
                    bool car2Wild = raw2.Value.car is Symbol sc2r && (sc2r.Name == "*" || sc2r.Name == "T");
                    bool cdr2Wild = raw2.Value.cdr is Symbol sd2r && (sd2r.Name == "*" || sd2r.Name == "T");
                    if (car2Wild)
                    {
                        carOk = true;
                    }
                    else
                    {
                        var carSub = Subtypep(raw1.Value.car, raw2.Value.car);
                        var carMv = MultipleValues.Get();
                        carOk = carSub != Nil.Instance;
                        if (!carOk && carMv[1] == Nil.Instance) certain = false;
                    }
                    if (cdr2Wild)
                    {
                        cdrOk = true;
                    }
                    else
                    {
                        var cdrSub = Subtypep(raw1.Value.cdr, raw2.Value.cdr);
                        var cdrMv = MultipleValues.Get();
                        cdrOk = cdrSub != Nil.Instance;
                        if (!cdrOk && cdrMv[1] == Nil.Instance) certain = false;
                    }
                }
                else
                {
                    carOk = IsWildOrTop(car1) || IsWildOrTop(car2) || SubtypepBool(car1, car2);
                    cdrOk = IsWildOrTop(cdr1) || IsWildOrTop(cdr2) || SubtypepBool(cdr1, cdr2);
                }
                bool res = carOk && cdrOk;
                if (!res && !certain)
                { MultipleValues.SetPair(Nil.Instance, Nil.Instance); return Nil.Instance; }
                MultipleValues.SetPair(res ? T.Instance : Nil.Instance, T.Instance);
                return res ? T.Instance : Nil.Instance;
            }
        }
        else if (car2 != null && name1 != null)
        {
            // type1 is a plain name (not CONS), type2 is CONS compound: name1 <: (CONS C D)?
            // Only if name1 is CONS (already handled above) or a subtype of CONS
            if (CheckSubtype(name1, "CONS"))
            {
                // Plain CONS <: (CONS * *) etc. handled via cons1 path above
                // Other CONS subtypes: conservatively return (NIL NIL)
            }
        }

        // Handle compound type specifiers
        // type2 is compound like (simple-array * (*)), (simple-array * 1), (array nil (*)), etc.
        if (name1 != null && type2 is Cons comp2)
        {
            string head2 = comp2.Car is Symbol sym2 ? sym2.Name : "";
            // (simple-array ...) or (array ...) as target type
            if (head2 is "SIMPLE-ARRAY" or "ARRAY")
            {
                // Check if name1 is a subtype of the compound array type
                // Extract element type and dimension spec from compound
                var elemSpec2 = comp2.Cdr is Cons ec2 ? ec2.Car : null;
                var dimSpec2 = comp2.Cdr is Cons ec2b && ec2b.Cdr is Cons dc2 ? dc2.Car : null;

                bool isSimpleRequired = head2 == "SIMPLE-ARRAY";
                string etName = elemSpec2 switch { Symbol esym2 => esym2.Name, Nil => "NIL", T => "T", _ => "*" };
                bool dimIsAny = dimSpec2 == null || (dimSpec2 is Symbol ds2 && ds2.Name == "*");
                bool dimIs1 = dimSpec2 is Fixnum df2 && df2.Value == 1;
                bool dimIs1List = dimSpec2 is Cons dc && !(dc.Car is Nil) && dc.Cdr is Nil; // (*)

                bool dimOk = dimIsAny || dimIs1 || dimIs1List;

                if (name1 is "SIMPLE-STRING" or "SIMPLE-BASE-STRING")
                {
                    if (!dimOk) { MultipleValues.SetPair(Nil.Instance, T.Instance); return Nil.Instance; }
                    if (isSimpleRequired)
                    {
                        // simple-string is subtype of (simple-array * (*)) if element type is * or character-compatible
                        // But NOT if element type is specifically "CHARACTER" or "BASE-CHAR" (nil arrays excluded)
                        if (etName is "*")
                        { MultipleValues.SetPair(T.Instance, T.Instance); return T.Instance; }
                        // CHARACTER/BASE-CHAR: nil element vectors are strings but not character-typed
                        MultipleValues.SetPair(Nil.Instance, T.Instance); return Nil.Instance;
                    }
                    else
                    {
                        if (etName is "*" or "CHARACTER" or "BASE-CHAR")
                        { MultipleValues.SetPair(Nil.Instance, T.Instance); return Nil.Instance; }
                        MultipleValues.SetPair(T.Instance, T.Instance); return T.Instance;
                    }
                }
                if (name1 is "STRING" or "BASE-STRING")
                {
                    // STRING is not necessarily simple
                    if (isSimpleRequired) { MultipleValues.SetPair(Nil.Instance, T.Instance); return Nil.Instance; }
                    if (!dimOk) { MultipleValues.SetPair(Nil.Instance, T.Instance); return Nil.Instance; }
                    if (etName is "*" or "CHARACTER" or "BASE-CHAR")
                    { MultipleValues.SetPair(Nil.Instance, T.Instance); return Nil.Instance; }
                    MultipleValues.SetPair(T.Instance, T.Instance); return T.Instance;
                }
            }

        }

        // type1 <: (AND t1 t2 ...): all members must be supertypes of type1
        // type1 <: (OR t1 t2 ...): if any member is a supertype of type1, return (T T)
        if (type2 is Cons comp2ao)
        {
            string head2ao = comp2ao.Car is Symbol sym2ao ? sym2ao.Name : "";
            if (head2ao == "AND")
            {
                var cur2 = comp2ao.Cdr;
                bool allSupertype = true;
                bool allCertain = true;
                while (cur2 is Cons ac)
                {
                    var sub2 = Subtypep(type1, ac.Car);
                    var mv2 = MultipleValues.Get();
                    if (sub2 == Nil.Instance)
                    {
                        allSupertype = false;
                        if (mv2[1] != Nil.Instance) { /* definite no */ }
                        else { allCertain = false; }
                    }
                    cur2 = ac.Cdr;
                }
                if (allSupertype)
                { MultipleValues.SetPair(T.Instance, T.Instance); return T.Instance; }
                if (allCertain)
                { MultipleValues.SetPair(Nil.Instance, T.Instance); return Nil.Instance; }
                MultipleValues.SetPair(Nil.Instance, Nil.Instance); return Nil.Instance;
            }
            if (head2ao == "OR")
            {
                // Special case: (OR A B) <: (OR C D) iff every member of LHS is <: RHS
                if (type1 is Cons comp1or && comp1or.Car is Symbol sym1or && sym1or.Name == "OR")
                {
                    var cur1 = comp1or.Cdr;
                    bool allSubtype = true;
                    while (cur1 is Cons oc1)
                    {
                        var sub1 = Subtypep(oc1.Car, type2);
                        if (sub1 == Nil.Instance) { allSubtype = false; break; }
                        cur1 = oc1.Cdr;
                    }
                    if (allSubtype)
                    { MultipleValues.SetPair(T.Instance, T.Instance); return T.Instance; }
                    MultipleValues.SetPair(Nil.Instance, Nil.Instance); return Nil.Instance;
                }
                var cur2 = comp2ao.Cdr;
                bool anySupertype = false;
                while (cur2 is Cons oc)
                {
                    if (Subtypep(type1, oc.Car) != Nil.Instance) { anySupertype = true; break; }
                    cur2 = oc.Cdr;
                }
                if (anySupertype)
                { MultipleValues.SetPair(T.Instance, T.Instance); return T.Instance; }
                // Can't conclude: type1 might still be subtype of the union
                // even if it's not a subtype of any individual member
                MultipleValues.SetPair(Nil.Instance, Nil.Instance); return Nil.Instance;
            }
        }

        // Handle (NOT inner) as type2
        if (type2 is Cons notCons && notCons.Car is Symbol notSym && notSym.Name == "NOT"
            && notCons.Cdr is Cons notBody && notBody.Cdr is Nil)
        {
            var inner = notBody.Car;
            // type1 <: (NOT inner): true iff type1 and inner are disjoint
            // First check: if type1 <: inner, then definitely NOT subtype of (NOT inner)
            var subOfInner = Subtypep(type1, inner);
            if (subOfInner != Nil.Instance)
            {
                // Only so if type1 holds something: an empty type is below (NOT inner) too.
                bool known = false, empty = false;
                try
                {
                    var ct1e = TypeParser.Parse(type1);
                    empty = CTypeOps.ProvablyEmpty(ct1e);
                    known = empty || CTypeOps.ProvablyNonEmpty(ct1e);
                }
                catch { }
                if (empty) { MultipleValues.SetPair(T.Instance, T.Instance); return T.Instance; }
                MultipleValues.SetPair(Nil.Instance, known ? T.Instance : Nil.Instance);
                return Nil.Instance;
            }
            // Use CType disjoint check (no recursive Subtypep: pure CType algebra)
            try
            {
                var ct1 = TypeParser.Parse(type1);
                var ctInner = TypeParser.Parse(inner);
                if (CTypeOps.AreDisjoint(ct1, ctInner))
                {
                    MultipleValues.SetPair(T.Instance, T.Instance);
                    return T.Instance;
                }
            }
            catch { /* Parse failed; return uncertain */ }
            MultipleValues.SetPair(Nil.Instance, Nil.Instance);
            return Nil.Instance;
        }

        // type1 is compound like (array nil (*)), (simple-array nil (*)), etc.
        if (type1 is Cons comp1 && name2 != null)
        {
            string head1 = comp1.Car is Symbol sym1 ? sym1.Name : "";
            if (head1 is "ARRAY" or "SIMPLE-ARRAY")
            {
                var elemSpec1 = comp1.Cdr is Cons ec1 ? ec1.Car : null;
                string etName1 = elemSpec1 switch { Symbol esym1 => esym1.Name, Nil => "NIL", T => "T", _ => "*" };
                bool isSimple1 = head1 == "SIMPLE-ARRAY";

                // (array nil (*)) and (simple-array nil (*)) are subtypes of string but NOT base-string
                if (etName1 == "NIL")
                {
                    if (name2 is "STRING" or "VECTOR" or "ARRAY" or "SEQUENCE" or "T")
                    { MultipleValues.SetPair(T.Instance, T.Instance); return T.Instance; }
                    if (name2 is "SIMPLE-STRING" or "SIMPLE-ARRAY")
                    {
                        if (isSimple1) { MultipleValues.SetPair(T.Instance, T.Instance); return T.Instance; }
                        MultipleValues.SetPair(Nil.Instance, T.Instance); return Nil.Instance;
                    }
                    // nil arrays are NOT base-string or simple-base-string
                    if (name2 is "BASE-STRING" or "SIMPLE-BASE-STRING" or "SIMPLE-VECTOR")
                    { MultipleValues.SetPair(Nil.Instance, T.Instance); return Nil.Instance; }
                }
            }
        }

        // (MEMBER e1 e2 ...) <: type2: true if every member satisfies typep(e, type2)
        if (type1 is Cons memberCons && name2 != null)
        {
            string head1m = memberCons.Car is Symbol sym1m ? sym1m.Name : "";
            if (head1m == "MEMBER")
            {
                var cur = memberCons.Cdr;
                bool allMatch = true;
                while (cur is Cons mc)
                {
                    if (Typep(mc.Car, type2) == Nil.Instance) { allMatch = false; break; }
                    cur = mc.Cdr;
                }
                if (allMatch)
                { MultipleValues.SetPair(T.Instance, T.Instance); return T.Instance; }
                else
                { MultipleValues.SetPair(Nil.Instance, T.Instance); return Nil.Instance; }
            }

            // (INTEGER low high) <: type2 handled via name lookup (both are names)
            // (OR ...) compound subtypep: all branches must be subtypes
            string head1o = memberCons.Car is Symbol sym1o ? sym1o.Name : "";
            if (head1o == "OR")
            {
                var cur2 = memberCons.Cdr;
                bool allSubtype = true;
                bool allCertain = true;
                while (cur2 is Cons oc)
                {
                    var sub2 = Subtypep(oc.Car, type2);
                    var mv2 = MultipleValues.Get();
                    if (sub2 == Nil.Instance)
                    {
                        allSubtype = false;
                        if (mv2[1] == Nil.Instance) allCertain = false;
                        break;
                    }
                    cur2 = oc.Cdr;
                }
                if (allSubtype)
                { MultipleValues.SetPair(T.Instance, T.Instance); return T.Instance; }
                if (allCertain)
                { MultipleValues.SetPair(Nil.Instance, T.Instance); return Nil.Instance; }
                MultipleValues.SetPair(Nil.Instance, Nil.Instance); return Nil.Instance;
            }

            // (AND t1 t2 ...) <: type2: if ANY member is subtype, then AND is subtype
            if (head1o == "AND")
            {
                var cur2 = memberCons.Cdr;
                bool anySubtype = false;
                while (cur2 is Cons ac)
                {
                    if (Subtypep(ac.Car, type2) != Nil.Instance) { anySubtype = true; break; }
                    cur2 = ac.Cdr;
                }
                if (anySubtype)
                { MultipleValues.SetPair(T.Instance, T.Instance); return T.Instance; }
                // Can't conclude: intersection of AND members might be empty
                // (disjoint types), making it a subtype of anything
                MultipleValues.SetPair(Nil.Instance, Nil.Instance); return Nil.Instance;
            }
        }

        // Can't determine the relationship
        MultipleValues.SetPair(Nil.Instance, Nil.Instance);
        return Nil.Instance;
    }

    private static string? TypeSpecToName(LispObject typeSpec)
    {
        switch (typeSpec)
        {
            case T: return "T";
            case Nil: return "NIL";
            case Symbol sym: return sym.Name;
            case LispClass cls: return cls.Name.Name;
            case Cons cons when cons.Car is Symbol head:
                // (COMPLEX), (COMPLEX *) -> "COMPLEX"
                if (head.Name == "COMPLEX")
                {
                    var arg = cons.Cdr is Cons cc ? cc.Car : null;
                    if (arg == null || (arg is Symbol ws && ws.Name == "*"))
                        return "COMPLEX";
                }
                return null;
            default: return null;
        }
    }

    private static readonly HashSet<string> _compoundTypeHeads = new()
        { "NOT", "OR", "AND", "MEMBER", "EQL", "CONS", "SATISFIES" };

    private static bool HasCompoundTypeSpecifier(LispObject type)
    {
        return type is Cons c && c.Car is Symbol s && _compoundTypeHeads.Contains(s.Name);
    }

    // (SATISFIES P) for a standard predicate whose CLHS entry says it tests exactly one
    // type is that type, so SUBTYPEP can answer for it instead of giving up with (NIL NIL).
    private static readonly Dictionary<string, string> s_exactPredicateTypes = new()
    {
        ["INTEGERP"] = "INTEGER", ["RATIONALP"] = "RATIONAL", ["REALP"] = "REAL",
        ["FLOATP"] = "FLOAT", ["NUMBERP"] = "NUMBER", ["COMPLEXP"] = "COMPLEX",
        ["SYMBOLP"] = "SYMBOL", ["KEYWORDP"] = "KEYWORD", ["LISTP"] = "LIST",
        ["CONSP"] = "CONS", ["ATOM"] = "ATOM", ["NULL"] = "NULL",
        ["STRINGP"] = "STRING", ["SIMPLE-STRING-P"] = "SIMPLE-STRING",
        ["CHARACTERP"] = "CHARACTER", ["VECTORP"] = "VECTOR", ["ARRAYP"] = "ARRAY",
        ["SIMPLE-VECTOR-P"] = "SIMPLE-VECTOR", ["BIT-VECTOR-P"] = "BIT-VECTOR",
        ["SIMPLE-BIT-VECTOR-P"] = "SIMPLE-BIT-VECTOR", ["FUNCTIONP"] = "FUNCTION",
        ["COMPILED-FUNCTION-P"] = "COMPILED-FUNCTION", ["PACKAGEP"] = "PACKAGE",
        ["HASH-TABLE-P"] = "HASH-TABLE", ["STREAMP"] = "STREAM", ["PATHNAMEP"] = "PATHNAME",
        ["RANDOM-STATE-P"] = "RANDOM-STATE", ["READTABLEP"] = "READTABLE",
    };

    private static LispObject ReplaceExactSatisfies(LispObject type)
    {
        if (type is not Cons c || c.Car is not Symbol head || head.HomePackage != Startup.CL) return type;
        switch (head.Name)
        {
            case "SATISFIES":
                if (c.Cdr is Cons sc && sc.Cdr is Nil && sc.Car is Symbol pred
                    && pred.HomePackage == Startup.CL
                    && s_exactPredicateTypes.TryGetValue(pred.Name, out var typeName))
                    return Startup.Sym(typeName);
                return type;
            case "AND":
            case "OR":
            case "NOT":
            {
                var items = new List<LispObject>();
                bool changed = false;
                LispObject cur = c.Cdr;
                for (; cur is Cons pc; cur = pc.Cdr)
                {
                    var r = ReplaceExactSatisfies(pc.Car);
                    if (!ReferenceEquals(r, pc.Car)) changed = true;
                    items.Add(r);
                }
                if (!changed || cur is not Nil) return type;
                LispObject tail = Nil.Instance;
                for (int i = items.Count - 1; i >= 0; i--) tail = new Cons(items[i], tail);
                return new Cons(head, tail);
            }
            default:
                return type;
        }
    }

    private static LispObject NormalizeTrivialCompound(LispObject type)
    {
        if (type is not Cons c || c.Car is not Symbol s) return type;
        switch (s.Name)
        {
            case "AND" when c.Cdr is Nil:
                return T.Instance;                    // (AND) = T
            case "OR" when c.Cdr is Nil:
                return Nil.Instance;                  // (OR) = NIL
            case "MEMBER" when c.Cdr is Nil:
                return Nil.Instance;                  // (MEMBER) = NIL
            case "AND" when c.Cdr is Cons ac && ac.Cdr is Nil:
                return NormalizeTrivialCompound(ac.Car);  // (AND x) = x
            case "OR" when c.Cdr is Cons oc && oc.Cdr is Nil:
                return NormalizeTrivialCompound(oc.Car);  // (OR x) = x
            case "NOT" when c.Cdr is Cons nc && nc.Cdr is Nil:
            {
                var inner = NormalizeTrivialCompound(nc.Car);
                if (inner is T) return Nil.Instance;          // (NOT T) = NIL (empty type)
                if (inner is Nil) return T.Instance;          // (NOT NIL) = T (universal type)
                if (inner is Cons { Car: Symbol { Name: "NOT" } } dn && dn.Cdr is Cons { Cdr: Nil } dnArg)
                    return NormalizeTrivialCompound(dnArg.Car);   // (NOT (NOT x)) = x
                if (!ReferenceEquals(inner, nc.Car))
                    return new Cons(s, new Cons(inner, Nil.Instance));
                return type;
            }
            default:
                return type;
        }
    }

    // Types that include CONSes (not subtypes of ATOM)
    private static readonly HashSet<string> _consContainingTypes = new()
        { "CONS", "LIST", "SEQUENCE" };

    /// <summary>Public accessor for CheckSubtype, used by CTypeOps.</summary>
    public static bool CheckSubtypeByName(string sub, string super) => CheckSubtype(sub, super);

    private static bool CheckSubtype(string sub, string super)
    {
        if (sub == super) return true;
        if (super == "T") return true;
        if (sub == "NIL") return true; // NIL is bottom type
        // ATOM = (not cons): any type that doesn't contain conses subtypep ATOM
        if (super == "ATOM" && !_consContainingTypes.Contains(sub))
            return true;
        if (_typeAncestors.TryGetValue(sub, out var ancestors))
            return ancestors.Contains(super);
        // Fall back to the class precedence list of dotcl's own classes. A name only
        // reaches here as a string, so a user class is not looked up by it (a user
        // class of the same name in an unrelated package would answer); callers
        // holding the symbol use ClassOfTypeSpecifier instead.
        if (FindSystemClassByName(sub) is LispClass subClass)
            return ClassHasNameInCpl(subClass, super);
        return false;
    }

    private static bool ClassHasNameInCpl(LispClass cls, string name)
    {
        foreach (var c in cls.ClassPrecedenceList)
            if (c.Name.Name == name) return true;
        return false;
    }

    /// <summary>Is CLS a subclass of the type SPEC (whose name is NAME)? A class
    /// designator is compared by identity; a built-in name by name.</summary>
    private static bool ClassSubtypeOfSpecifier(LispClass cls, LispObject spec, string name)
    {
        if (ClassOfTypeSpecifier(spec) is LispClass target)
        {
            foreach (var c in cls.ClassPrecedenceList)
                if (ReferenceEquals(c, target)) return true;
            return false;
        }
        if (IsUnknownTypeSymbol(spec)) return false;
        return ClassHasNameInCpl(cls, name);
    }

    /// <summary>A symbol outside CL (and outside DOTCL-INTERNAL, where bare-name
    /// placeholders live) that names no built-in type, class (including one a
    /// DEFCLASS earlier in the file being compiled names), or deftype.</summary>
    internal static bool IsUnknownTypeSymbolPublic(LispObject spec) => IsUnknownTypeSymbol(spec);

    private static bool IsUnknownTypeSymbol(LispObject spec) =>
        spec is Symbol s
        && s.HomePackage != Startup.CL
        && s.HomePackage != Startup.Internal
        && !IsBuiltinTypeSymbol(s)
        && FindClassOrNil(s) is not LispClass
        && FindCompileTimeClass(s) is not LispClass
        && !TryGetTypeExpander(s, out _);

    internal static readonly Dictionary<string, HashSet<string>> _typeAncestors = BuildTypeHierarchy();

    /// <summary>Check if a type name is a built-in type known to the hierarchy table.</summary>
    public static bool IsBuiltinTypeName(string name) => _typeAncestors.ContainsKey(name);

    /// <summary>
    /// Does SYM already name a type: a deftype expander, a class (defclass,
    /// defstruct, define-condition all register one), or a built-in type name?
    /// </summary>
    public static bool NamesAType(Symbol sym) =>
        TryGetTypeExpander(sym, out _)
        || IsBuiltinTypeSymbol(sym)
        || FindClassOrNil(sym) != Nil.Instance;

    /// <summary>
    /// CLHS TYPE: "A symbol cannot be both the name of a type and the name of a
    /// declaration. Defining a symbol as the name of a class, structure,
    /// condition, or type, when the symbol has been declared as a declaration
    /// name, or vice versa, signals an error."
    ///
    /// Called from both directions: the type definers check the declaration
    /// flag, PROCLAIM checks NamesAType.
    /// </summary>
    public static void CheckTypeNameAvailable(Symbol sym, string definer)
    {
        if (sym.IsDeclarationName)
            throw new LispErrorException(new LispProgramError(
                $"{definer}: {sym.Name} is already the name of a declaration, "
                + "so it cannot also name a type"));
    }

    private static Dictionary<string, HashSet<string>> BuildTypeHierarchy()
    {
        var parents = new Dictionary<string, string[]>
        {
            ["T"] = Array.Empty<string>(),
            ["NULL"] = new[] { "SYMBOL", "LIST", "SEQUENCE", "ATOM", "BOOLEAN", "T" },
            ["CONS"] = new[] { "LIST", "SEQUENCE", "T" },
            ["LIST"] = new[] { "SEQUENCE", "T" },
            ["SEQUENCE"] = new[] { "T" },
            ["SYMBOL"] = new[] { "T" },
            ["BOOLEAN"] = new[] { "SYMBOL", "T" },
            ["KEYWORD"] = new[] { "SYMBOL", "T" },
            ["ATOM"] = new[] { "T" },
            ["NUMBER"] = new[] { "T" },
            ["REAL"] = new[] { "NUMBER", "T" },
            ["RATIONAL"] = new[] { "REAL", "NUMBER", "T" },
            ["INTEGER"] = new[] { "SIGNED-BYTE", "RATIONAL", "REAL", "NUMBER", "T" },
            ["FIXNUM"] = new[] { "INTEGER", "SIGNED-BYTE", "RATIONAL", "REAL", "NUMBER", "T" },
            ["BIGNUM"] = new[] { "INTEGER", "SIGNED-BYTE", "RATIONAL", "REAL", "NUMBER", "T" },
            ["BIT"] = new[] { "UNSIGNED-BYTE", "SIGNED-BYTE", "FIXNUM", "INTEGER", "RATIONAL", "REAL", "NUMBER", "T" },
            ["UNSIGNED-BYTE"] = new[] { "SIGNED-BYTE", "INTEGER", "RATIONAL", "REAL", "NUMBER", "T" },
            ["SIGNED-BYTE"] = new[] { "INTEGER", "RATIONAL", "REAL", "NUMBER", "T" },
            ["RATIO"] = new[] { "RATIONAL", "REAL", "NUMBER", "T" },
            // dotcl extensions. DECIMAL sits under REAL but deliberately not
            // under RATIONAL or FLOAT: it is a third exactness category
            // (numberp/realp = T, rationalp/floatp = NIL). Listing them here is
            // what makes them answer as types: TYPEP knows them from
            // CheckSimpleType, but the hierarchy is what SUBTYPEP and
            // KnownTypeNameP consult.
            ["DECIMAL"] = new[] { "REAL", "NUMBER", "T" },
            ["WEAK-POINTER"] = new[] { "T" },
            ["FLOAT"] = new[] { "REAL", "NUMBER", "T" },
            // SHORT-FLOAT=SINGLE-FLOAT and DOUBLE-FLOAT=LONG-FLOAT in our .NET impl
            ["SINGLE-FLOAT"] = new[] { "SHORT-FLOAT", "FLOAT", "REAL", "NUMBER", "T" },
            ["SHORT-FLOAT"] = new[] { "SINGLE-FLOAT", "FLOAT", "REAL", "NUMBER", "T" },
            ["DOUBLE-FLOAT"] = new[] { "LONG-FLOAT", "FLOAT", "REAL", "NUMBER", "T" },
            ["LONG-FLOAT"] = new[] { "DOUBLE-FLOAT", "FLOAT", "REAL", "NUMBER", "T" },
            ["COMPLEX"] = new[] { "NUMBER", "T" },
            ["CHARACTER"] = new[] { "T" },
            ["BASE-CHAR"] = new[] { "CHARACTER", "T" },
            ["STANDARD-CHAR"] = new[] { "BASE-CHAR", "CHARACTER", "T" },
            ["EXTENDED-CHAR"] = new[] { "CHARACTER", "T" },
            ["STRING"] = new[] { "VECTOR", "ARRAY", "SEQUENCE", "T" },
            ["SIMPLE-STRING"] = new[] { "STRING", "SIMPLE-ARRAY", "VECTOR", "ARRAY", "SEQUENCE", "T" },
            ["BASE-STRING"] = new[] { "STRING", "VECTOR", "ARRAY", "SEQUENCE", "T" },
            ["SIMPLE-BASE-STRING"] = new[] { "SIMPLE-STRING", "BASE-STRING", "STRING", "SIMPLE-ARRAY", "VECTOR", "ARRAY", "SEQUENCE", "T" },
            ["SIMPLE-ARRAY"] = new[] { "ARRAY", "T" },
            ["SIMPLE-VECTOR"] = new[] { "VECTOR", "SIMPLE-ARRAY", "ARRAY", "SEQUENCE", "T" },
            ["VECTOR"] = new[] { "ARRAY", "SEQUENCE", "T" },
            ["BIT-VECTOR"] = new[] { "VECTOR", "ARRAY", "SEQUENCE", "T" },
            ["SIMPLE-BIT-VECTOR"] = new[] { "BIT-VECTOR", "VECTOR", "SIMPLE-ARRAY", "ARRAY", "SEQUENCE", "T" },
            ["ARRAY"] = new[] { "T" },
            ["FUNCTION"] = new[] { "T" },
            ["COMPILED-FUNCTION"] = new[] { "FUNCTION", "T" },
            ["GENERIC-FUNCTION"] = new[] { "FUNCTION", "T" },
            ["STANDARD-GENERIC-FUNCTION"] = new[] { "GENERIC-FUNCTION", "FUNCTION", "T" },
            ["HASH-TABLE"] = new[] { "T" },
            ["RANDOM-STATE"] = new[] { "T" },
            ["PPRINT-DISPATCH-TABLE"] = new[] { "T" },
            ["PACKAGE"] = new[] { "T" },
            ["STREAM"] = new[] { "STANDARD-OBJECT", "T" },
            ["INPUT-STREAM"] = new[] { "STREAM", "STANDARD-OBJECT", "T" },
            ["OUTPUT-STREAM"] = new[] { "STREAM", "STANDARD-OBJECT", "T" },
            ["PATHNAME"] = new[] { "T" },
            ["LOGICAL-PATHNAME"] = new[] { "PATHNAME", "T" },
            ["RESTART"] = new[] { "T" },
            ["CONDITION"] = new[] { "STANDARD-OBJECT", "T" },
            ["SERIOUS-CONDITION"] = new[] { "CONDITION", "STANDARD-OBJECT", "T" },
            ["SIMPLE-CONDITION"] = new[] { "CONDITION", "STANDARD-OBJECT", "T" },
            ["ERROR"] = new[] { "SERIOUS-CONDITION", "CONDITION", "STANDARD-OBJECT", "T" },
            ["SIMPLE-ERROR"] = new[] { "SIMPLE-CONDITION", "ERROR", "SERIOUS-CONDITION", "CONDITION", "STANDARD-OBJECT", "T" },
            ["SIMPLE-TYPE-ERROR"] = new[] { "SIMPLE-CONDITION", "TYPE-ERROR", "ERROR", "SERIOUS-CONDITION", "CONDITION", "STANDARD-OBJECT", "T" },
            ["TYPE-ERROR"] = new[] { "ERROR", "SERIOUS-CONDITION", "CONDITION", "STANDARD-OBJECT", "T" },
            ["PROGRAM-ERROR"] = new[] { "ERROR", "SERIOUS-CONDITION", "CONDITION", "STANDARD-OBJECT", "T" },
            ["FORMAT-ERROR"] = new[] { "ERROR", "SERIOUS-CONDITION", "CONDITION", "STANDARD-OBJECT", "T" },
            ["CONTROL-ERROR"] = new[] { "ERROR", "SERIOUS-CONDITION", "CONDITION", "STANDARD-OBJECT", "T" },
            ["CELL-ERROR"] = new[] { "ERROR", "SERIOUS-CONDITION", "CONDITION", "STANDARD-OBJECT", "T" },
            ["UNDEFINED-FUNCTION"] = new[] { "CELL-ERROR", "ERROR", "SERIOUS-CONDITION", "CONDITION", "STANDARD-OBJECT", "T" },
            ["UNBOUND-SLOT"] = new[] { "CELL-ERROR", "ERROR", "SERIOUS-CONDITION", "CONDITION", "STANDARD-OBJECT", "T" },
            ["UNBOUND-VARIABLE"] = new[] { "CELL-ERROR", "ERROR", "SERIOUS-CONDITION", "CONDITION", "STANDARD-OBJECT", "T" },
            ["WARNING"] = new[] { "CONDITION", "STANDARD-OBJECT", "T" },
            ["SIMPLE-WARNING"] = new[] { "SIMPLE-CONDITION", "WARNING", "CONDITION", "STANDARD-OBJECT", "T" },
            ["STYLE-WARNING"] = new[] { "WARNING", "CONDITION", "STANDARD-OBJECT", "T" },
            ["ARITHMETIC-ERROR"] = new[] { "ERROR", "SERIOUS-CONDITION", "CONDITION", "STANDARD-OBJECT", "T" },
            ["DIVISION-BY-ZERO"] = new[] { "ARITHMETIC-ERROR", "ERROR", "SERIOUS-CONDITION", "CONDITION", "STANDARD-OBJECT", "T" },
            ["FLOATING-POINT-INEXACT"] = new[] { "ARITHMETIC-ERROR", "ERROR", "SERIOUS-CONDITION", "CONDITION", "STANDARD-OBJECT", "T" },
            ["FLOATING-POINT-INVALID-OPERATION"] = new[] { "ARITHMETIC-ERROR", "ERROR", "SERIOUS-CONDITION", "CONDITION", "STANDARD-OBJECT", "T" },
            ["FLOATING-POINT-OVERFLOW"] = new[] { "ARITHMETIC-ERROR", "ERROR", "SERIOUS-CONDITION", "CONDITION", "STANDARD-OBJECT", "T" },
            ["FLOATING-POINT-UNDERFLOW"] = new[] { "ARITHMETIC-ERROR", "ERROR", "SERIOUS-CONDITION", "CONDITION", "STANDARD-OBJECT", "T" },
            ["PACKAGE-ERROR"] = new[] { "ERROR", "SERIOUS-CONDITION", "CONDITION", "STANDARD-OBJECT", "T" },
            ["PARSE-ERROR"] = new[] { "ERROR", "SERIOUS-CONDITION", "CONDITION", "STANDARD-OBJECT", "T" },
            ["READER-ERROR"] = new[] { "PARSE-ERROR", "STREAM-ERROR", "ERROR", "SERIOUS-CONDITION", "CONDITION", "STANDARD-OBJECT", "T" },
            ["READER-PACKAGE-ERROR"] = new[] { "READER-ERROR", "PARSE-ERROR", "STREAM-ERROR", "PACKAGE-ERROR", "ERROR", "SERIOUS-CONDITION", "CONDITION", "STANDARD-OBJECT", "T" },
            ["PRINT-NOT-READABLE"] = new[] { "ERROR", "SERIOUS-CONDITION", "CONDITION", "STANDARD-OBJECT", "T" },
            ["FILE-ERROR"] = new[] { "ERROR", "SERIOUS-CONDITION", "CONDITION", "STANDARD-OBJECT", "T" },
            ["STREAM-ERROR"] = new[] { "ERROR", "SERIOUS-CONDITION", "CONDITION", "STANDARD-OBJECT", "T" },
            ["END-OF-FILE"] = new[] { "STREAM-ERROR", "ERROR", "SERIOUS-CONDITION", "CONDITION", "STANDARD-OBJECT", "T" },
            ["STORAGE-CONDITION"] = new[] { "SERIOUS-CONDITION", "CONDITION", "STANDARD-OBJECT", "T" },
            ["INTERACTIVE-INTERRUPT"] = new[] { "SERIOUS-CONDITION", "CONDITION", "STANDARD-OBJECT", "T" },
            ["STANDARD-OBJECT"] = new[] { "T" },
            ["STANDARD-CLASS"] = new[] { "STANDARD-OBJECT", "CLASS", "T" },
            ["BUILT-IN-CLASS"] = new[] { "CLASS", "STANDARD-OBJECT", "T" },
            ["STRUCTURE-CLASS"] = new[] { "CLASS", "STANDARD-OBJECT", "T" },
            ["STRUCTURE-OBJECT"] = new[] { "T" },
            ["CLASS"] = new[] { "STANDARD-OBJECT", "T" },
            ["METHOD"] = new[] { "STANDARD-OBJECT", "T" },
            ["STANDARD-METHOD"] = new[] { "METHOD", "STANDARD-OBJECT", "T" },
            ["FILE-STREAM"] = new[] { "STREAM", "STANDARD-OBJECT", "T" },
            ["STRING-STREAM"] = new[] { "STREAM", "STANDARD-OBJECT", "T" },
            ["BROADCAST-STREAM"] = new[] { "STREAM", "STANDARD-OBJECT", "T" },
            ["CONCATENATED-STREAM"] = new[] { "STREAM", "STANDARD-OBJECT", "T" },
            ["ECHO-STREAM"] = new[] { "STREAM", "STANDARD-OBJECT", "T" },
            ["SYNONYM-STREAM"] = new[] { "STREAM", "STANDARD-OBJECT", "T" },
            ["TWO-WAY-STREAM"] = new[] { "STREAM", "STANDARD-OBJECT", "T" },
        };

        var result = new Dictionary<string, HashSet<string>>();
        foreach (var kv in parents)
            result[kv.Key] = new HashSet<string>(kv.Value);
        return result;
    }


}

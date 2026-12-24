using System.Linq;
using System.Numerics;

namespace DotCL;

public static class Startup
{
    // *macros* ends up in DOTCL-INTERNAL (via Startup.Sym during cross-compile)
    private static readonly string[] _macroTablePackages = { "DOTCL-INTERNAL", "DOTCL.CIL-COMPILER" };

    // The *MACROS* symbols themselves, once every package holding one exists.
    // Symbol identity is stable, so only the lookup is cached; the table is read
    // from Value on each call and a rebound *MACROS* is picked up as before.
    private static Symbol[]? _macroTableSyms;

    /// <summary>The compiler's *macros* entry for SYM as MACRO-FUNCTION and
    /// MACROEXPAND see it: null when SYM names a function. The compiler keeps
    /// rewrites of some function calls in that table (MAKE-INSTANCE, a generic
    /// function), which are compiler macros in CLHS terms (3.2.2.1), not macros:
    /// MACRO-FUNCTION has to answer NIL for them and MACROEXPAND leave the call
    /// alone.</summary>
    internal static LispFunction? LookupCompilerMacroAsMacro(Symbol sym) =>
        sym.Function is LispFunction ? null : LookupCompilerMacro(sym);

    /// <summary>A number that changes whenever an entry of the compiler's *MACROS*
    /// tables is stored or removed, or a table is replaced; -1 while those tables
    /// are not known yet. LookupCompilerMacro's answer for a symbol can only change
    /// when this does.</summary>
    internal static long MacroTablesVersion()
    {
        var syms = _macroTableSyms;
        if (syms == null) return -1;
        long v = 17;
        foreach (var macrosSym in syms)
        {
            if (macrosSym.Value is LispHashTable t)
                v = v * 1000003 + System.Runtime.CompilerServices.RuntimeHelpers.GetHashCode(t) * 65537L + t.Version;
            else
                v = v * 1000003;
        }
        return v;
    }

    /// <summary>Look up a macro expander in the compiler's *macros* hash table by symbol.
    /// Returns the LispFunction expander if found, null otherwise.</summary>
    internal static LispFunction? LookupCompilerMacro(Symbol sym)
    {
        var syms = _macroTableSyms;
        if (syms != null)
        {
            bool sawTable = false;
            foreach (var macrosSym in syms)
            {
                // *macros* uses symbol keys (eq test): look up directly by symbol identity
                if (macrosSym.Value is LispHashTable macrosTable)
                {
                    sawTable = true;
                    if (macrosTable.TryGet(sym, out var expander) && expander is LispFunction fn)
                        return fn;
                }
            }
            // A cache built before any *MACROS* was bound could be missing the package
            // the table later appears in. As long as no table is bound anywhere, keep
            // resolving; once one is, the set of packages holding it no longer changes.
            if (sawTable) return null;
            _macroTableSyms = null;
        }
        return LookupCompilerMacroResolving(sym);
    }

    /// <summary>LookupCompilerMacro's slow path: find the *MACROS* symbols by package
    /// name, cache them once one of them actually holds a table, and answer from them.</summary>
    private static LispFunction? LookupCompilerMacroResolving(Symbol sym)
    {
        List<Symbol>? found = null;
        LispFunction? result = null;
        bool sawTable = false;
        foreach (var pkgName in _macroTablePackages)
        {
            var pkg = Package.FindPackage(pkgName);
            if (pkg == null) continue;
            var (macrosSym, status) = pkg.FindSymbol("*MACROS*");
            if (macrosSym == null || status == SymbolStatus.None) continue;
            (found ??= new List<Symbol>()).Add(macrosSym);
            if (macrosSym.Value is LispHashTable macrosTable)
            {
                sawTable = true;
                if (result == null && macrosTable.TryGet(sym, out var expander)
                    && expander is LispFunction fn)
                    result = fn;
            }
        }
        if (sawTable && found != null) _macroTableSyms = found.ToArray();
        return result;
    }

    /// <summary>Look up a macro expander by name string (convenience overload).
    /// Searches CL package first, then current package.</summary>
    internal static LispFunction? LookupCompilerMacroByName(string name)
    {
        // Try CL symbol first (most macros are CL)
        var clPkg = Package.FindPackage("COMMON-LISP") ?? Package.FindPackage("CL");
        if (clPkg != null)
        {
            var (sym, symStatus) = clPkg.FindSymbol(name);
            if (sym != null && symStatus != SymbolStatus.None)
            {
                var result = LookupCompilerMacro(sym);
                if (result != null) return result;
            }
        }
        // Try current package
        var curPkg = DynamicBindings.Get(Startup.Sym("*PACKAGE*")) as Package;
        if (curPkg != null && curPkg != clPkg)
        {
            var (sym, symStatus) = curPkg.FindSymbol(name);
            if (sym != null && symStatus != SymbolStatus.None)
            {
                var result = LookupCompilerMacro(sym);
                if (result != null) return result;
            }
        }
        return null;
    }

    /// <summary>Return SingleFloat when original is not DoubleFloat, DoubleFloat otherwise.
    /// CL spec: trig/math functions preserve float type; integer/ratio/single-float -> single-float result.</summary>
    internal static LispObject MakeFloat(double value, LispObject original)
    {
        if (original is DoubleFloat) return new DoubleFloat(value);
        return new SingleFloat((float)value);
    }

    public static Package CL = null!;
    public static Package CLUser = null!;
    public static Package KeywordPkg = null!;
    public static Package Internal = null!;
    public static Package DotclPkg = null!;
    public static Package DotNetPkg = null!;

    /// <summary>Path of the core this image booted from (--asm / a .fasl core), or
    /// null when the core came from memory. Used only to identify the compiler
    /// generation that produced a .fasl.</summary>
    public static string? CorePath;

    private static string? _coreGeneration;
    private static bool _coreGenerationComputed;

    /// <summary>The core assembly this image booted from, when it booted from a
    /// .fasl PE. Null for the .sil text path. Carries the generation stamp.</summary>
    public static System.Reflection.Assembly? CoreAssembly;

    /// <summary>A short digest identifying the COMPILER a core embodies, or null when
    /// it cannot be determined. A .fasl records the value current when it was
    /// compiled; loading one whose value differs means its code was generated by a
    /// different compiler than the one now running, which is invisible otherwise;
    /// the fasl keeps the old code generation and a compiler fix appears to have no
    /// effect.
    ///
    /// The value is derived from the compiler SOURCE (the .sil the core was built
    /// from) and stamped into the core when it is written, NOT hashed from the core
    /// file at run time. Hashing the file was wrong twice over: sil-to-fasl gives the
    /// module a fresh GUID-suffixed name, so rebuilding a core from identical input
    /// changes its bytes; and crossgen2 rewrites the file again when producing the
    /// per-RID R2R core. Either one made every shipped .fasl look stale on a clean
    /// install. Reading a stamp the core carries survives both, because R2R
    /// compilation preserves managed metadata.</summary>
    /// <summary>Whether a thread can be started at all. Asked by running one:
    /// the browser's single-threaded build carries the whole threading API and
    /// refuses at Start, so nothing short of trying tells them apart.</summary>
    private static bool ThreadsStart()
    {
        try
        {
            var probe = new System.Threading.Thread(() => { });
            probe.Start();
            probe.Join();
            return true;
        }
        catch { return false; }
    }

    public static string? CoreGeneration()
    {
        if (_coreGenerationComputed) return _coreGeneration;
        _coreGenerationComputed = true;
        try
        {
            if (CoreAssembly != null)
            {
                foreach (var a in System.Reflection.CustomAttributeExtensions
                             .GetCustomAttributes<System.Reflection.AssemblyMetadataAttribute>(CoreAssembly))
                    if (a.Key == CoreGenerationKey)
                    {
                        var v = a.Value;
                        int nl = v?.IndexOf('\n') ?? -1;
                        _coreGeneration = nl < 0 ? v : nl == 0 ? null : v!.Substring(0, nl);
                        break;
                    }
            }
            // .sil text path (development `--asm`): the source itself is the
            // compiler, so hashing it is both meaningful and deterministic.
            else if (CorePath != null && System.IO.File.Exists(CorePath))
                _coreGeneration = HashFileGeneration(CorePath);
            if (_coreGeneration != null)
                _coreGeneration = WithRuntimeSource(CompilerPart(_coreGeneration));
        }
        catch { /* best-effort: no stamp is better than a failed compile */ }
        return _coreGeneration;
    }

    private static string? _runtimeSource;
    private static bool _runtimeSourceComputed;

    /// <summary>The digest of the C# source this runtime was built from (the
    /// dotcl-runtime-source assembly metadata), or null when it was not stamped.
    /// A generation ends with it: a fasl compiled against other runtime source may
    /// call members that are not here.</summary>
    public static string? RuntimeSource()
    {
        if (_runtimeSourceComputed) return _runtimeSource;
        _runtimeSourceComputed = true;
        try
        {
            foreach (var a in System.Reflection.CustomAttributeExtensions
                         .GetCustomAttributes<System.Reflection.AssemblyMetadataAttribute>(typeof(Startup).Assembly))
                if (a.Key == "dotcl-runtime-source" && !string.IsNullOrEmpty(a.Value))
                { _runtimeSource = a.Value; break; }
        }
        catch { }
        return _runtimeSource;
    }

    /// <summary>A generation is COMPILER-RUNTIME: the compiler source digest, then
    /// the runtime source digest when the runtime carries one.</summary>
    internal static string WithRuntimeSource(string compilerGeneration) =>
        RuntimeSource() is string r ? compilerGeneration + "-" + r : compilerGeneration;

    /// <summary>The runtime digest the booted core was built with, when it is not
    /// this runtime's; otherwise null.</summary>
    public static string? CoreRuntimeMismatch()
    {
        try
        {
            if (CoreAssembly == null || RuntimeSource() is not string mine) return null;
            foreach (var a in System.Reflection.CustomAttributeExtensions
                         .GetCustomAttributes<System.Reflection.AssemblyMetadataAttribute>(CoreAssembly))
                if (a.Key == CoreGenerationKey && a.Value != null)
                {
                    int nl = a.Value.IndexOf('\n');
                    var gen = nl < 0 ? a.Value : a.Value.Substring(0, nl);
                    return RuntimePart(gen) is string theirs && theirs != mine ? theirs : null;
                }
        }
        catch { }
        return null;
    }

    internal static string CompilerPart(string generation)
    {
        int dash = generation.IndexOf('-');
        return dash < 0 ? generation : generation.Substring(0, dash);
    }

    /// <summary>The runtime part of GENERATION, or null when it has none.</summary>
    internal static string? RuntimePart(string generation)
    {
        int dash = generation.IndexOf('-');
        return dash < 0 ? null : generation.Substring(dash + 1);
    }

    /// <summary>The generation a core built from SOURCEPATH must carry: a short digest
    /// of the compiler source, so identical input always yields the same value.</summary>
    internal static string HashFileGeneration(string sourcePath)
    {
        using var sha = System.Security.Cryptography.SHA256.Create();
        using var fs = System.IO.File.OpenRead(sourcePath);
        return Compat.ToHexString(sha.ComputeHash(fs), 0, 8).ToLowerInvariant();
    }

    /// <summary>Assembly-metadata key holding the compiler generation. Written by the
    /// fasl writer (Emitter/FaslAssembler.cs) and read by the fasl loader
    /// (Runtime.Reader.cs). It lives here, not on the writer, because an emit-free
    /// build has no writer but still loads fasls: and must still be able to warn
    /// that one was compiled by a different core.</summary>
    internal const string CoreGenerationKey = "dotcl-core-generation";
    /// <summary>True when dotcl:*debug-stacktrace* is non-NIL.</summary>
    public static bool DebugStacktrace =>
        DotclPkg?.FindSymbol("*DEBUG-STACKTRACE*") is var (sym, _) && sym?.Value is not Nil and not null;

    /// <summary>
    /// When non-null, called by the REPL instead of Console.ReadLine().
    /// Receives the prompt string; returns the input line or NIL for EOF.
    /// Set by (dotcl-repl:enable) via dotcl:%set-repl-readline-hook.
    /// </summary>
    public static LispFunction? ReadlineHook { get; set; }

    /// <summary>
    /// When non-null, called by the debugger to read at its prompt instead of
    /// Console.ReadLine(). Receives the prompt and either a list of the
    /// restarts as the debugger lists them (offer them as a menu) or NIL.
    /// Returns a restart index, a line, NIL for EOF, or :NO-MENU when it read
    /// nothing because no menu could be offered or it was put away.
    /// Set by (dotcl-repl:enable) via dotcl:%set-debugger-read-hook.
    /// </summary>
    public static LispFunction? DebuggerReadHook { get; set; }

    // Well-known symbols
    public static Symbol NIL_SYM = null!;
    public static Symbol T_SYM = null!;
    public static Symbol QUOTE = null!;
    public static Symbol FUNCTION = null!;
    public static Symbol LAMBDA = null!;
    public static Symbol IF = null!;
    public static Symbol LET = null!;
    public static Symbol PROGN = null!;
    public static Symbol SETQ = null!;
    public static Symbol BLOCK = null!;
    public static Symbol RETURN_FROM = null!;
    public static Symbol TAGBODY = null!;
    public static Symbol GO = null!;
    public static Symbol UNWIND_PROTECT = null!;
    public static Symbol DEFUN = null!;
    public static Symbol DEFVAR = null!;
    public static Symbol DEFPARAMETER = null!;
    public static Symbol DEFCONSTANT = null!;
    public static Symbol DECLARE = null!;
    public static Symbol SPECIAL = null!;

    // Backquote
    public static Symbol QUASIQUOTE = null!;
    public static Symbol UNQUOTE = null!;
    public static Symbol UNQUOTE_SPLICING = null!;
    public static Symbol UNQUOTE_NSPLICING = null!;
    public static LispReadtable StandardReadtable = null!;
    /// <summary>The standard syntax plus the fasl-literal extensions; read with
    /// only while reconstructing a fasl literal.</summary>
    public static LispReadtable FaslReadtable = null!;

    // Standard streams
    public static LispInputStream StandardInput = null!;
    public static LispOutputStream StandardOutput = null!;
    public static LispOutputStream ErrorOutput = null!;

    // Features list. Only what is true of the implementation wherever it runs
    // belongs here: a fasl carries these to the next machine. Anything true of
    // the machine or of this particular image is decided in Initialize().
    private static readonly HashSet<string> _features = new()
    {
        "DOTCL", "COMMON-LISP", "ANSI-CL", "IEEE-FLOATING-POINT", "NET", "UNICODE", "PACKAGE-LOCAL-NICKNAMES"
    };

    private static bool _initialized;

    public static void Initialize()
    {
        if (_initialized) return;
        _initialized = true;
        CallTls.Claim();
        NativeEnv.Initialize();

        // Resolve shared-framework assemblies by simple name when the default loader
        // can't satisfy a strong-name reference. The dotcl runtime is a plain net10.0
        // app (not a WindowsDesktop app), so WPF's internal references, e.g.
        // PresentationCore -> "WindowsBase, Version=10.0.0.0", would otherwise fail
        // with a version mismatch. Probing Microsoft.WindowsDesktop.App (and the other
        // shared frameworks) by name lets WPF/WinForms actually be used, not just
        // loaded. Fires only on resolution failure, so it's a safe fallback.
#if !NETSTANDARD2_0
        // System.Runtime.Loader (AssemblyLoadContext) is absent on netstandard2.0,
        // where the host owns assembly resolution.
        System.Runtime.Loader.AssemblyLoadContext.Default.Resolving += (ctx, name) =>
        {
            if (name.Name == null) return null;
            // Registered (e.g. NuGet-resolved) paths first: they carry the exact,
            // version-unified assembly from project.assets.json. Then shared framework.
            var reg = Runtime.FindRegisteredAssembly(name.Name);
            if (reg != null) return ctx.LoadFromAssemblyPath(reg);
            var dll = Runtime.FindSharedFrameworkDll(name.Name);
            return dll != null ? ctx.LoadFromAssemblyPath(dll) : null;
        };
        // Native (unmanaged) DLL resolution: a registered RID-specific native library
        // path (libSkiaSharp / libHarfBuzzSharp / ANGLE, ...) is loaded on demand.
        System.Runtime.Loader.AssemblyLoadContext.Default.ResolvingUnmanagedDll += (asm, libName) =>
        {
            var p = Runtime.FindRegisteredNative(libName);
            return p != null
                ? System.Runtime.InteropServices.NativeLibrary.Load(p)
                : System.IntPtr.Zero;
        };
        if (!RuntimeLoadContext.IsDefault)
        {
            RuntimeLoadContext.Context.Resolving += (ctx, name) =>
            {
                if (name.Name == null) return null;
                var reg = Runtime.FindRegisteredAssembly(name.Name);
                return reg != null ? ctx.LoadFromAssemblyPath(reg)
                                   : RuntimeLoadContext.ProbeLoadFromDirs(ctx, name);
            };
            RuntimeLoadContext.Context.ResolvingUnmanagedDll += (asm, libName) =>
            {
                var p = Runtime.FindRegisteredNative(libName);
                return p != null
                    ? System.Runtime.InteropServices.NativeLibrary.Load(p)
                    : System.IntPtr.Zero;
            };
        }
#endif

        // Invalidate the resolve-type memoization cache whenever a new assembly
        // is loaded: a name that missed (or resolved elsewhere) before may now
        // resolve, and a reloaded module must re-resolve rather than keep a
        // stale Type. Guarded so the base-dir probe's own loads don't self-clear.
        AppDomain.CurrentDomain.AssemblyLoad += (_, _) =>
        {
            Runtime.MarkTypeCacheDirty();
            Runtime.ClearExtensionMethodCache();
        };

        // Create packages
        CL = new Package("COMMON-LISP", "CL");
        CLUser = new Package("COMMON-LISP-USER", "CL-USER");
        KeywordPkg = new Package("KEYWORD");

        Internal = new Package("DOTCL-INTERNAL");
        Mop.CreatePackage(Internal);
        new Package("DOTCL.CIL-COMPILER");  // for compiler-generated labels/locals
        DotclPkg = new Package("DOTCL");
        DotNetPkg = new Package("DOTNET");
        var dotnetPkg = DotNetPkg;
        CLUser.UsePackage(CL);
        // DOTNET package is not use-package'd into CL-USER so dotnet: prefix
        // is always required. This avoids conflicts with CL symbols (e.g. REQUIRE).

        // Intern and export core symbols
        NIL_SYM = InternExport("NIL");
        NIL_SYM.Value = Nil.Instance;
        NIL_SYM.IsConstant = true;

        T_SYM = InternExport("T");
        T_SYM.Value = T.Instance;
        T_SYM.IsConstant = true;

        QUOTE = InternExport("QUOTE");
        FUNCTION = InternExport("FUNCTION");
        LAMBDA = InternExport("LAMBDA");
        IF = InternExport("IF");
        LET = InternExport("LET");
        PROGN = InternExport("PROGN");
        SETQ = InternExport("SETQ");
        BLOCK = InternExport("BLOCK");
        RETURN_FROM = InternExport("RETURN-FROM");
        TAGBODY = InternExport("TAGBODY");
        GO = InternExport("GO");
        UNWIND_PROTECT = InternExport("UNWIND-PROTECT");
        DEFUN = InternExport("DEFUN");
        DEFVAR = InternExport("DEFVAR");
        DEFPARAMETER = InternExport("DEFPARAMETER");
        DEFCONSTANT = InternExport("DEFCONSTANT");
        DECLARE = InternExport("DECLARE");
        SPECIAL = InternExport("SPECIAL");

        // Backquote symbols (internal to DOTCL, not exported from CL)
        QUASIQUOTE = CL.Intern("QUASIQUOTE").symbol;
        UNQUOTE = CL.Intern("UNQUOTE").symbol;
        UNQUOTE_SPLICING = CL.Intern("UNQUOTE-SPLICING").symbol;
        UNQUOTE_NSPLICING = CL.Intern("UNQUOTE-NSPLICING").symbol;

        // Type names
        foreach (var name in new[] {
            "NUMBER", "INTEGER", "FIXNUM", "BIGNUM", "RATIO",
            "FLOAT", "SINGLE-FLOAT", "DOUBLE-FLOAT", "COMPLEX",
            "CHARACTER", "BASE-CHAR", "STRING", "SYMBOL", "CONS", "LIST",
            "VECTOR", "ARRAY", "HASH-TABLE", "FUNCTION",
            "PACKAGE", "STREAM", "CONDITION", "NULL"
        })
        {
            InternExport(name);
        }

        // Core function names
        foreach (var name in new[] {
            "+", "-", "*", "/", "=", "/=", "<", ">", "<=", ">=",
            "CAR", "CDR", "CONS", "LIST", "LIST*", "APPEND",
            "EQ", "EQL", "EQUAL", "EQUALP",
            "NOT", "NULL", "ATOM", "CONSP", "LISTP", "NUMBERP",
            "SYMBOLP", "STRINGP", "CHARACTERP", "FUNCTIONP",
            "INTEGERP", "RATIONALP", "FLOATP", "COMPLEXP", "VECTORP",
            "TYPEP", "SUBTYPEP", "TYPE-OF", "AREF",
            "PRINT", "PRIN1", "PRINC", "TERPRI", "FORMAT",
            "WRITE-TO-STRING", "PRIN1-TO-STRING", "PRINC-TO-STRING",
            "READ", "READ-FROM-STRING",
            "INTERN", "FIND-SYMBOL", "MAKE-PACKAGE",
            "SYMBOL-NAME", "SYMBOL-VALUE", "SYMBOL-FUNCTION", "SYMBOL-PACKAGE",
            "MAKE-HASH-TABLE", "GETHASH", "REMHASH", "MAPHASH", "GETF",
            "MAKE-ARRAY", "AREF", "LENGTH", "ARRAY-ELEMENT-TYPE", "FMAKUNBOUND", "MAKUNBOUND",
            "VALUES", "MULTIPLE-VALUE-BIND", "MULTIPLE-VALUE-LIST",
            "ERROR", "WARN", "SIGNAL", "HANDLER-CASE", "HANDLER-BIND",
            "APPLY", "FUNCALL", "MAPCAR",
            "ABS", "MOD", "REM", "FLOOR", "CEILING", "TRUNCATE", "ROUND",
            "MIN", "MAX",
            "LOGIOR", "LOGAND", "LOGXOR", "LOGNOT", "ASH", "LOGBITP",
            "CHAR-CODE", "CODE-CHAR", "CHAR-UPCASE", "CHAR-DOWNCASE", "DIGIT-CHAR-P",
            "STRING-UPCASE", "STRING-DOWNCASE", "STRING=", "STRING<",
            "CONCATENATE", "SUBSEQ", "PARSE-INTEGER", "PROVIDE", "MAKE-STRING", "REPLACE",
            "WRITE-CHAR", "WRITE-STRING", "WRITE-LINE", "READ-CHAR", "PEEK-CHAR",
            "UNREAD-CHAR", "READ-LINE",
            "OPEN", "CLOSE", "WITH-OPEN-FILE",
            "WITH-OUTPUT-TO-STRING", "WITH-INPUT-FROM-STRING",
            "MAKE-STRING-OUTPUT-STREAM", "MAKE-STRING-INPUT-STREAM",
            "GET-OUTPUT-STREAM-STRING",
            // Special forms
            "QUOTE", "IF", "LET", "LET*", "PROGN", "SETQ",
            "LAMBDA", "FUNCTION", "BLOCK", "RETURN-FROM",
            "TAGBODY", "GO", "UNWIND-PROTECT", "EVAL-WHEN",
            "FLET", "LABELS", "MACROLET", "LOCALLY",
            "THE", "MULTIPLE-VALUE-CALL", "MULTIPLE-VALUE-PROG1",
            "CATCH", "THROW", "LOAD-TIME-VALUE",
            // Standard macros
            "DEFMACRO", "DEFSTRUCT", "DEFCLASS", "DEFGENERIC", "DEFMETHOD",
            "DEFTYPE", "DEFINE-CONDITION",
            "COND", "WHEN", "UNLESS", "AND", "OR", "CASE", "ECASE", "OTHERWISE",
            "DO", "DO*", "DOLIST", "DOTIMES", "LOOP",
            "PUSH", "POP", "PUSHNEW", "INCF", "DECF",
            "WITH-OPEN-FILE", "WITH-OUTPUT-TO-STRING", "WITH-INPUT-FROM-STRING",
            "MULTIPLE-VALUE-SETQ", "NTH-VALUE",
            "RETURN", "PROG", "PROG1", "PROG2",
            "SETF", "DEFSETF", "ROTATEF", "SHIFTF",
            "DESTRUCTURING-BIND", "IGNORE-ERRORS",
            "IN-PACKAGE", "DEFPACKAGE", "DOCUMENTATION",
            // Core functions
            "EVAL", "LOAD", "COMPILE", "COMPILE-FILE", "COMPILE-FILE-PATHNAME", "FDEFINITION",
            "FIND-PACKAGE", "PACKAGE-NAME",
            "EXPORT", "IMPORT", "SHADOW", "USE-PACKAGE",
            "MAKE-PATHNAME", "PATHNAME", "NAMESTRING",
            "PATHNAME-DIRECTORY", "PATHNAME-NAME", "PATHNAME-TYPE",
            "PATHNAME-HOST", "PATHNAME-DEVICE", "PATHNAME-VERSION",
            "MERGE-PATHNAMES", "PARSE-NAMESTRING", "PATHNAME-MATCH-P", "TRANSLATE-PATHNAME",
            "PROBE-FILE", "TRUENAME", "FILE-WRITE-DATE",
            "ENSURE-DIRECTORIES-EXIST", "DELETE-FILE", "RENAME-FILE",
            "USER-HOMEDIR-PATHNAME",
            "STREAMP", "INPUT-STREAM-P", "OUTPUT-STREAM-P",
            "FRESH-LINE", "FORCE-OUTPUT", "FINISH-OUTPUT",
            "STRING-TRIM", "STRING-LEFT-TRIM", "STRING-RIGHT-TRIM",
            "CHAR", "CHAR=", "CHAR<", "CHAR>", "CHAR<=", "CHAR>=",
            "UPPER-CASE-P", "LOWER-CASE-P", "ALPHA-CHAR-P", "DIGIT-CHAR-P",
            "ALPHANUMERICP", "GRAPHIC-CHAR-P",
            "CHAR-UPCASE", "CHAR-DOWNCASE",
            // List accessors
            "CADR", "CDDR", "CAAR", "CDAR", "CADDR", "CDDDR", "CADDDR",
            "FIRST", "SECOND", "THIRD", "FOURTH", "FIFTH",
            "SIXTH", "SEVENTH", "EIGHTH", "NINTH", "TENTH",
            "REST", "ENDP", "LAST", "BUTLAST", "COPY-LIST", "COPY-SEQ", "NTH", "NTHCDR",
            "NREVERSE", "REVERSE", "RPLACA", "RPLACD",
            "NCONC", "COPY-TREE", "SUBST", "ACONS", "PAIRLIS",
            // Sequence operations
            "FIND", "FIND-IF", "FIND-IF-NOT",
            "REMOVE", "REMOVE-IF", "REMOVE-IF-NOT",
            "COUNT", "COUNT-IF", "COUNT-IF-NOT",
            "POSITION", "POSITION-IF",
            "MEMBER", "ASSOC", "RASSOC",
            "UNION", "INTERSECTION", "SET-DIFFERENCE", "SUBSETP",
            "EVERY", "SOME", "NOTEVERY", "NOTANY",
            "REDUCE", "MAP", "MAPC", "MAPCAN",
            "SORT", "STABLE-SORT", "COERCE", "ELT", "SUBSEQ", "CONCATENATE", "SEARCH",
            // Numeric extras
            "ZEROP", "PLUSP", "MINUSP", "EVENP", "ODDP",
            "1+", "1-", "ABS", "SIGNUM", "SQRT",
            "EXPT", "LOG", "EXP", "SIN", "COS", "TAN",
            "FLOAT", "RATIONAL", "NUMERATOR", "DENOMINATOR",
            "RANDOM", "MAKE-RANDOM-STATE",
            // Higher-order / misc
            "FUNCALL", "APPLY", "IDENTITY", "COMPLEMENT", "CONSTANTLY",
            "MAPCAR", "MAPHASH",
            "NOT", "ATOM",
            "GENSYM", "GENTEMP",
            "MAKE-HASH-TABLE", "GETHASH", "REMHASH",
            "HASH-TABLE-P", "PACKAGEP", "PATHNAMEP", "WILD-PATHNAME-P",
            "LISP-IMPLEMENTATION-TYPE", "LISP-IMPLEMENTATION-VERSION",
            "SUBSTITUTE", "SUBSTITUTE-IF",
            "MAKE-STRING-OUTPUT-STREAM", "MAKE-STRING-INPUT-STREAM",
            "GET-OUTPUT-STREAM-STRING",
            "SIGNAL", "WARN",
            "HANDLER-CASE", "HANDLER-BIND", "RESTART-CASE",
            "INVOKE-RESTART", "FIND-RESTART", "COMPUTE-RESTARTS",
            "STORE-VALUE", "USE-VALUE", "CONTINUE", "ABORT", "MUFFLE-WARNING",
            "FIND-CLASS", "CLASS-OF", "CLASS-NAME",
            "SLOT-VALUE", "SLOT-BOUNDP", "MAKE-INSTANCE", "REINITIALIZE-INSTANCE",
            "CALL-NEXT-METHOD", "NEXT-METHOD-P",
            "STRING", "COPY-SEQ",
            // Property list
            "GET", "REMPROP", "SYMBOL-PLIST", "COPY-SYMBOL", "GETF",
            "DO-SYMBOLS", "DO-EXTERNAL-SYMBOLS", "DO-ALL-SYMBOLS",
            "UNEXPORT", "UNINTERN", "SHADOW", "SHADOWING-IMPORT",
            "RENAME-PACKAGE", "DELETE-PACKAGE",
            "PACKAGE-USE-LIST", "PACKAGE-USED-BY-LIST",
            "PACKAGE-SHADOWING-SYMBOLS", "PACKAGE-NICKNAMES",
            "CHECK-TYPE", "ASSERT", "CERROR",
            "WITH-STANDARD-IO-SYNTAX", "WITH-COMPILATION-UNIT",
            "SATISFIES", "BOUNDP", "FBOUNDP", "FMAKUNBOUND", "MAKUNBOUND",
            "MULTIPLE-VALUE-PROG1", "SYMBOL-MACROLET",
            // Lambda-list keywords
            "&OPTIONAL", "&REST", "&BODY", "&KEY",
            "&ALLOW-OTHER-KEYS", "&AUX", "&WHOLE", "&ENVIRONMENT"
        })
        {
            InternExport(name);
        }

        // Standard special variables
        var starPackage = InternExport("*PACKAGE*");
        starPackage.IsSpecial = true;
        starPackage.Value = CLUser;
        starPackage.ValueMustBePackage = true;
        starPackage.EverDynamicallyBound = true; // so a plain SETQ is checked (DynamicBindings.SetChecked)

        // Console.In throws PlatformNotSupportedException on Android (no-console host),
        // so fall back to StringReader/StringWriter. Console.Out/Console.Error are
        // guarded the same way for consistency (some hosts fail all three together).
        TextReader hostStdin;
        TextWriter hostStdout;
        TextWriter hostStderr;
        try { hostStdin = Console.In; }
        catch (PlatformNotSupportedException) { hostStdin = TextReader.Null; }
        try { hostStdout = Console.Out; }
        catch (PlatformNotSupportedException) { hostStdout = TextWriter.Null; }
        try { hostStderr = Console.Error; }
        catch (PlatformNotSupportedException) { hostStderr = TextWriter.Null; }
        // Count the column of what Lisp writes to the console, for ~T and the
        // pretty printer. *STANDARD-OUTPUT* and *TERMINAL-IO* share one writer,
        // and so one column, as they share the terminal.
        hostStdout = new ColumnTrackingWriter(hostStdout);
        hostStderr = new ColumnTrackingWriter(hostStderr);

        var starStdin = InternExport("*STANDARD-INPUT*");
        starStdin.IsSpecial = true;
        StandardInput = new LispInputStream(hostStdin);
        starStdin.Value = StandardInput;

        var starStdout = InternExport("*STANDARD-OUTPUT*");
        starStdout.IsSpecial = true;
        StandardOutput = new LispOutputStream(hostStdout);
        starStdout.Value = StandardOutput;

        var starStderr = InternExport("*ERROR-OUTPUT*");
        starStderr.IsSpecial = true;
        ErrorOutput = new LispOutputStream(hostStderr);
        starStderr.Value = ErrorOutput;

        // Bidirectional I/O streams
        var termIO = new LispBidirectionalStream(hostStdin, hostStdout) { LineStateOwner = StandardOutput };
        foreach (var name in new[] { "*DEBUG-IO*", "*QUERY-IO*", "*TERMINAL-IO*" })
        {
            var sym = InternExport(name);
            sym.IsSpecial = true;
            sym.Value = termIO;
        }
        var traceOut = InternExport("*TRACE-OUTPUT*");
        traceOut.IsSpecial = true;
        traceOut.Value = StandardOutput;

        // Platform-specific features (must be added before building *features* list)
        if (Compat.IsWindows())
        {
            _features.Add("WINDOWS");
            _features.Add("WIN32");   // SBCL/CMUCL compat alias used by many libraries
        }
        if (Compat.IsLinux())
        {
            _features.Add("LINUX");
            _features.Add("UNIX");
        }
        if (Compat.IsMacOS())
        {
            _features.Add("MACOS");
            _features.Add("DARWIN"); // macOS kernel name, used by cffi/babel etc.
            _features.Add("UNIX");
            _features.Add("BSD");    // macOS derives from BSD
        }
        if (Compat.IsBrowser())
        {
            // A page is none of the three above, and saying nothing is not a
            // neutral answer: UIOP's detect-os refuses to load at all unless one
            // of :unix / :windows / :genera / :mcl is present ("Congratulations
            // for trying ASDF on an operating system that is neither Unix, nor
            // Windows..."), which takes every asdf-built system down with it.
            //
            // :unix is what the rest of the runtime already assumes here: under
            // Emscripten the paths are '/'-rooted and every Compat.IsWindows
            // branch is false: so this makes *features* agree with the code
            // rather than introducing a new claim. :linux is deliberately not
            // added: there is no kernel to name.
            _features.Add("UNIX");
            // Without this the page would be indistinguishable from a Unix that
            // merely failed to say which one, and code has to be able to tell:
            // there are no subprocesses, no sockets, and no files but the ones
            // this session wrote.
            _features.Add("BROWSER");
        }

        // Matched by name, not against Architecture's members: this assembly is
        // built for netstandard2.0 as well, whose enum stops at Arm64, while the
        // runtime underneath may be a .NET that knows Wasm, S390x, Armv6 and the
        // rest. ToString() asks the enum that is actually running.
        //
        // Only the names portable Common Lisp already has a word for are pushed.
        // The others, Wasm, S390x, LoongArch64, Ppc64le, RiscV64, are left
        // unsaid: none of them appears in any trivial-features backend, so any
        // keyword invented here would be one nobody reads, and claiming a wrong
        // one is worse. That was the state before this: everything that was not
        // Arm64 said X86-64, so a browser said it too, next to :32-bit.
        //
        // Armv6 folds into :arm. It is 32-bit ARM, which is all Lisp has a name
        // for, and the width is already carried by :32-bit below.
        switch (System.Runtime.InteropServices.RuntimeInformation
                    .ProcessArchitecture.ToString())
        {
            case "X86": _features.Add("X86"); break;
            case "X64": _features.Add("X86-64"); break;
            case "Arm": case "Armv6": _features.Add("ARM"); break;
            case "Arm64": _features.Add("ARM64"); break;
        }

        if (System.BitConverter.IsLittleEndian)
            _features.Add("LITTLE-ENDIAN");
        else
            _features.Add("BIG-ENDIAN");

        // Whether threads actually run here, rather than whether the code for
        // them is present. A single-threaded browser build has the API and
        // throws PlatformNotSupportedException on Start, so anything that read
        // :thread-support and took the threaded path, bordeaux-threads does,
        // failed at the first make-thread. Probed only where the answer is in
        // doubt; no desktop runtime lacks them.
        if (!Compat.IsBrowser() || ThreadsStart())
            _features.Add("THREAD-SUPPORT");

        // :DOTCL-EMIT says this build can generate code at run time. Absent on
        // netstandard2.0 / browser-wasm / -p:DotclNoEmit=true, where the tree-walk
        // interpreter is the only evaluator and COMPILE / COMPILE-FILE are
        // unavailable. Without it there was no way to ask that question from Lisp:
        // *EVALUATOR-MODE* answers :COMPILE on an emit-free build (nothing rebinds
        // it), so code, including the test harness's DEFTEST-COMPILED-ONLY,
        // could not tell the two apart.
#if DOTCL_EMIT
        _features.Add("DOTCL-EMIT");
#endif

        // Pointer size features used by cffi and other libraries
        if (System.IntPtr.Size == 8)
            _features.Add("64-BIT");
        else
            _features.Add("32-BIT");

        var starFeatures = InternExport("*FEATURES*");
        starFeatures.IsSpecial = true;
        LispObject featuresList = Nil.Instance;
        foreach (var f in _features)
            featuresList = new Cons(Keyword(f), featuresList);
        starFeatures.Value = featuresList;

        // *host-features* = snapshot of *features* at startup (host platform).
        // compile-file may rebind *features* to target-features for cross-compilation,
        // but *host-features* always reflects the actual running OS/arch.
        // Lives in DOTCL package (not CL) to avoid polluting CL's exported symbols.
        var (starHostFeatures, _) = DotclPkg.Intern("*HOST-FEATURES*");
        DotclPkg.Export(starHostFeatures);
        starHostFeatures.IsSpecial = true;
        starHostFeatures.Value = featuresList;

        // dotcl:*invoke-debugger-hook*: SBCL's extension, also observed by BREAK.
        var (starInvokeDebuggerHook, _) = DotclPkg.Intern("*INVOKE-DEBUGGER-HOOK*");
        DotclPkg.Export(starInvokeDebuggerHook);
        starInvokeDebuggerHook.IsSpecial = true;
        starInvokeDebuggerHook.Value = Nil.Instance;

        foreach (var name in new[] { "*INTERRUPTS-ENABLED*", "*ALLOW-WITH-INTERRUPTS*" })
        {
            var (iv, _) = DotclPkg.Intern(name);
            DotclPkg.Export(iv);
            iv.IsSpecial = true;
            iv.Value = T.Instance;
            if (name == "*INTERRUPTS-ENABLED*") Runtime.InterruptsEnabledSym = iv;
        }

        // Load-related special variables
        var loadPathname = InternExport("*LOAD-PATHNAME*");
        loadPathname.IsSpecial = true;
        loadPathname.Value = Nil.Instance;

        var loadTruename = InternExport("*LOAD-TRUENAME*");
        loadTruename.IsSpecial = true;
        loadTruename.Value = Nil.Instance;

        var loadVerbose = InternExport("*LOAD-VERBOSE*");
        loadVerbose.IsSpecial = true;
        loadVerbose.Value = Nil.Instance;

        var compileFilePathname = InternExport("*COMPILE-FILE-PATHNAME*");
        compileFilePathname.IsSpecial = true;
        compileFilePathname.Value = Nil.Instance;

        var compileFileTruename = InternExport("*COMPILE-FILE-TRUENAME*");
        compileFileTruename.IsSpecial = true;
        compileFileTruename.Value = Nil.Instance;

        var loadPrint = InternExport("*LOAD-PRINT*");
        loadPrint.IsSpecial = true;
        loadPrint.Value = Nil.Instance;

        // Print pprint dispatch: use a proper table object
        var printPprintDispatch = InternExport("*PRINT-PPRINT-DISPATCH*");
        printPprintDispatch.IsSpecial = true;
        printPprintDispatch.Value = new LispPprintDispatchTable(standard: true);

        // Default pathname defaults
        var defaultPathDefaults = InternExport("*DEFAULT-PATHNAME-DEFAULTS*");
        defaultPathDefaults.IsSpecial = true;
        defaultPathDefaults.Value = LispPathname.FromString(Directory.GetCurrentDirectory() + "/");

        // Readtable and read-related
        var readtable = InternExport("*READTABLE*");
        readtable.IsSpecial = true;
        StandardReadtable = LispReadtable.CreateStandard();
        Reader.RegisterStandardMacros(StandardReadtable);
        var initialReadtable = StandardReadtable.Clone(); // current readtable is a copy of standard
        readtable.Value = initialReadtable;
        FaslReadtable = StandardReadtable.Clone();
        Reader.RegisterFaslMacros(FaslReadtable);

        var readBase = InternExport("*READ-BASE*");
        readBase.IsSpecial = true;
        readBase.Value = Fixnum.Make(10);

        var readDefaultFloat = InternExport("*READ-DEFAULT-FLOAT-FORMAT*");
        readDefaultFloat.IsSpecial = true;
        readDefaultFloat.Value = Sym("SINGLE-FLOAT");

        var readSuppress = InternExport("*READ-SUPPRESS*");
        readSuppress.IsSpecial = true;
        readSuppress.Value = Nil.Instance;

        // Print variables
        var printEscape = InternExport("*PRINT-ESCAPE*");
        printEscape.IsSpecial = true;
        printEscape.Value = T.Instance;

        // Modules
        var starModules = InternExport("*MODULES*");
        starModules.IsSpecial = true;
        starModules.Value = Nil.Instance;

        // *module-provider-functions*: SBCL-compatible hook list for REQUIRE (not standard CL)
        var (mpfSym, _) = CL.Intern("*MODULE-PROVIDER-FUNCTIONS*");
        mpfSym.IsSpecial = true;
        var (contribProviderSym, _) = CL.Intern("MODULE-PROVIDE-CONTRIB");
        Emitter.CilAssembler.RegisterFunction("MODULE-PROVIDE-CONTRIB",
            new LispFunction(Runtime.ModuleProvideContrib, "MODULE-PROVIDE-CONTRIB"));
        contribProviderSym.Function = (LispFunction)Emitter.CilAssembler.GetFunction("MODULE-PROVIDE-CONTRIB");
        mpfSym.Value = new Cons(contribProviderSym, Nil.Instance);

        // Infinities and NaN, as named constants in DOTCL. The printer emits
        // #.DOTCL:DOUBLE-FLOAT-POSITIVE-INFINITY for such a value, so the name has
        // to exist and be readable from any package: printing a #. form naming a
        // symbol nobody defined made every infinity unreadable. (SBCL has the same
        // constants in SB-EXT.)
        foreach (var (cname, cval) in new (string, LispObject)[]
        {
            ("SINGLE-FLOAT-POSITIVE-INFINITY", new SingleFloat(float.PositiveInfinity)),
            ("SINGLE-FLOAT-NEGATIVE-INFINITY", new SingleFloat(float.NegativeInfinity)),
            ("SINGLE-FLOAT-NAN", new SingleFloat(float.NaN)),
            ("DOUBLE-FLOAT-POSITIVE-INFINITY", new DoubleFloat(double.PositiveInfinity)),
            ("DOUBLE-FLOAT-NEGATIVE-INFINITY", new DoubleFloat(double.NegativeInfinity)),
            ("DOUBLE-FLOAT-NAN", new DoubleFloat(double.NaN)),
        })
        {
            var csym = SymInPkg(cname, "DOTCL");
            DotclPkg.Export(csym);
            csym.Value = cval;
            csym.IsConstant = true;
        }

        // CL constants
        var mpf = InternExport("MOST-POSITIVE-FIXNUM");
        mpf.Value = Fixnum.Make(long.MaxValue);
        mpf.IsConstant = true;
        var mnf = InternExport("MOST-NEGATIVE-FIXNUM");
        mnf.Value = Fixnum.Make(long.MinValue);
        mnf.IsConstant = true;

        var cal = InternExport("CALL-ARGUMENTS-LIMIT");
        cal.Value = Fixnum.Make(int.MaxValue);
        cal.IsConstant = true;
        var lpl = InternExport("LAMBDA-PARAMETERS-LIMIT");
        lpl.Value = Fixnum.Make(int.MaxValue);
        lpl.IsConstant = true;
        var mvl = InternExport("MULTIPLE-VALUES-LIMIT");
        mvl.Value = Fixnum.Make(1024);
        mvl.IsConstant = true;
        var ccl = InternExport("CHAR-CODE-LIMIT");
        ccl.Value = Fixnum.Make(65536);
        ccl.IsConstant = true;
        var arl = InternExport("ARRAY-RANK-LIMIT");
        arl.Value = Fixnum.Make(32);  // .NET System.Array supports up to 32 dimensions
        arl.IsConstant = true;
        var adl = InternExport("ARRAY-DIMENSION-LIMIT");
        adl.Value = Fixnum.Make(int.MaxValue);
        adl.IsConstant = true;
        var ats = InternExport("ARRAY-TOTAL-SIZE-LIMIT");
        ats.Value = Fixnum.Make(int.MaxValue);
        ats.IsConstant = true;
        // LAMBDA-LIST-KEYWORDS: standard CL variable constant
        var llk = InternExport("LAMBDA-LIST-KEYWORDS");
        llk.Value = Runtime.List(new LispObject[] {
            Sym("&ALLOW-OTHER-KEYS"), Sym("&AUX"), Sym("&BODY"), Sym("&ENVIRONMENT"),
            Sym("&KEY"), Sym("&OPTIONAL"), Sym("&REST"), Sym("&WHOLE")});
        llk.IsConstant = true;

        // BOOLE operation constants
        void SetBooleConst(string name, int val) {
            var s = InternExport(name); s.Value = Fixnum.Make(val); s.IsConstant = true; }
        SetBooleConst("BOOLE-CLR", 0); SetBooleConst("BOOLE-SET", 1);
        SetBooleConst("BOOLE-1", 2); SetBooleConst("BOOLE-2", 3);
        SetBooleConst("BOOLE-C1", 4); SetBooleConst("BOOLE-C2", 5);
        SetBooleConst("BOOLE-AND", 6); SetBooleConst("BOOLE-IOR", 7);
        SetBooleConst("BOOLE-XOR", 8); SetBooleConst("BOOLE-EQV", 9);
        SetBooleConst("BOOLE-NAND", 10); SetBooleConst("BOOLE-NOR", 11);
        SetBooleConst("BOOLE-ANDC1", 12); SetBooleConst("BOOLE-ANDC2", 13);
        SetBooleConst("BOOLE-ORC1", 14); SetBooleConst("BOOLE-ORC2", 15);

        // PI constant
        var piSym = InternExport("PI"); piSym.Value = new DoubleFloat(Math.PI); piSym.IsConstant = true;

        // Float constants (single-float/short-float use SingleFloat, double-float/long-float use DoubleFloat)
        void SetSingleFloatConst(string name, float val) {
            var s = InternExport(name); s.Value = new SingleFloat(val); s.IsConstant = true; }
        void SetDoubleFloatConst(string name, double val) {
            var s = InternExport(name); s.Value = new DoubleFloat(val); s.IsConstant = true; }
        // CL spec: smallest positive float eps such that (+ 1.0 eps) /= 1.0
        // Use BitIncrement to find the exact next float above the rounding midpoint.
        float singleEps = MathF.BitIncrement(MathF.ScaleB(1.0f, -24));     // next float after 2^-24
        float singleNegEps = MathF.BitIncrement(MathF.ScaleB(1.0f, -25));  // next float after 2^-25
        double doubleEps = Compat.BitIncrement(Compat.ScaleB(1.0, -53));       // next float after 2^-53
        double doubleNegEps = Compat.BitIncrement(Compat.ScaleB(1.0, -54));    // next float after 2^-54
        SetSingleFloatConst("SINGLE-FLOAT-EPSILON", singleEps);
        SetSingleFloatConst("SINGLE-FLOAT-NEGATIVE-EPSILON", singleNegEps);
        SetSingleFloatConst("SHORT-FLOAT-EPSILON", singleEps);
        SetSingleFloatConst("SHORT-FLOAT-NEGATIVE-EPSILON", singleNegEps);
        SetDoubleFloatConst("DOUBLE-FLOAT-EPSILON", doubleEps);
        SetDoubleFloatConst("DOUBLE-FLOAT-NEGATIVE-EPSILON", doubleNegEps);
        SetDoubleFloatConst("LONG-FLOAT-EPSILON", doubleEps);
        SetDoubleFloatConst("LONG-FLOAT-NEGATIVE-EPSILON", doubleNegEps);
        SetSingleFloatConst("MOST-POSITIVE-SINGLE-FLOAT", float.MaxValue);
        SetSingleFloatConst("MOST-NEGATIVE-SINGLE-FLOAT", -float.MaxValue);
        SetSingleFloatConst("MOST-POSITIVE-SHORT-FLOAT", float.MaxValue);
        SetSingleFloatConst("MOST-NEGATIVE-SHORT-FLOAT", -float.MaxValue);
        SetDoubleFloatConst("MOST-POSITIVE-DOUBLE-FLOAT", double.MaxValue);
        SetDoubleFloatConst("MOST-NEGATIVE-DOUBLE-FLOAT", -double.MaxValue);
        SetDoubleFloatConst("MOST-POSITIVE-LONG-FLOAT", double.MaxValue);
        SetDoubleFloatConst("MOST-NEGATIVE-LONG-FLOAT", -double.MaxValue);
        SetSingleFloatConst("LEAST-POSITIVE-SINGLE-FLOAT", 1.4012985e-45f);  // smallest positive single
        SetSingleFloatConst("LEAST-NEGATIVE-SINGLE-FLOAT", -1.4012985e-45f);
        SetSingleFloatConst("LEAST-POSITIVE-SHORT-FLOAT", 1.4012985e-45f);
        SetSingleFloatConst("LEAST-NEGATIVE-SHORT-FLOAT", -1.4012985e-45f);
        SetDoubleFloatConst("LEAST-POSITIVE-DOUBLE-FLOAT", 5e-324);  // smallest positive double
        SetDoubleFloatConst("LEAST-NEGATIVE-DOUBLE-FLOAT", -5e-324);
        SetDoubleFloatConst("LEAST-POSITIVE-LONG-FLOAT", 5e-324);
        SetDoubleFloatConst("LEAST-NEGATIVE-LONG-FLOAT", -5e-324);
        SetSingleFloatConst("LEAST-POSITIVE-NORMALIZED-SINGLE-FLOAT", 1.1754944e-38f);  // 2^-126
        SetSingleFloatConst("LEAST-NEGATIVE-NORMALIZED-SINGLE-FLOAT", -1.1754944e-38f);
        SetSingleFloatConst("LEAST-POSITIVE-NORMALIZED-SHORT-FLOAT", 1.1754944e-38f);
        SetSingleFloatConst("LEAST-NEGATIVE-NORMALIZED-SHORT-FLOAT", -1.1754944e-38f);
        SetDoubleFloatConst("LEAST-POSITIVE-NORMALIZED-DOUBLE-FLOAT", 2.2250738585072014e-308);  // 2^-1022
        SetDoubleFloatConst("LEAST-NEGATIVE-NORMALIZED-DOUBLE-FLOAT", -2.2250738585072014e-308);
        SetDoubleFloatConst("LEAST-POSITIVE-NORMALIZED-LONG-FLOAT", 2.2250738585072014e-308);
        SetDoubleFloatConst("LEAST-NEGATIVE-NORMALIZED-LONG-FLOAT", -2.2250738585072014e-308);

        // Ahead-of-time sibling for a fasl: <fasl>.r2r-<rid>. Loading prefers it
        // when present (Runtime.TryFindR2rSibling), so the caller only has to say
        // WHEN, never how it is found.
        // (dotcl:r2r-stats) => (loaded-from-sibling . fasls-loaded)
        DotclPkg.Export(SymInPkg("R2R-STATS", "DOTCL"));
        Emitter.CilAssembler.RegisterFunction("R2R-STATS", new LispFunction(args =>
            new Cons(Fixnum.Make(Runtime.R2rFaslsLoaded),
                     Fixnum.Make(Runtime.FaslsLoaded)), "R2R-STATS").WithArgCount(0, 0));
        SymInPkg("R2R-STATS", "DOTCL").Function =
            Emitter.CilAssembler.GetFunction("R2R-STATS");

        // Returns T when a sibling was written.
        //
        // On the symbol as well as in the assembler's table: the ASDF :after hook
        // is EVALuated, and an interpreted call goes through SYMBOL-FUNCTION.
        // Registering only one of the two makes it callable from compiled code and
        // invisible to eval, which fails silently inside the hook's ignore-errors.
        DotclPkg.Export(SymInPkg("WRITE-R2R-SIBLING", "DOTCL"));
        RegisterUnaryOnSymbol("WRITE-R2R-SIBLING", "DOTCL", a => {
            var path = Runtime.StringValueOrNull(a) is string ls ? ls
                     : a is LispPathname lp ? lp.ToNamestring()
                     : throw new LispErrorException(new LispProgramError(
                           "WRITE-R2R-SIBLING: not a pathname designator"));
            Runtime.WriteR2rSibling(path);
            return System.IO.File.Exists(path + ".r2r-" + Runtime.PortableRid())
                ? (LispObject)T.Instance : Nil.Instance;
        });

        DotclPkg.Export(SymInPkg("PACKAGE-RID", "DOTCL"));
        Emitter.CilAssembler.RegisterFunction("PACKAGE-RID", new LispFunction(args =>
            Runtime.PackageRid() is string r ? new LispString(r) : Nil.Instance, "PACKAGE-RID").WithArgCount(0, 0));
        SymInPkg("PACKAGE-RID", "DOTCL").Function = Emitter.CilAssembler.GetFunction("PACKAGE-RID");
        Emitter.CilAssembler.RegisterFunction("%PACKAGE-RID-FOR", new LispFunction(args =>
            args.Length == 3
                && Runtime.PackageRidFor(Runtime.StringValueOrNull(args[0]),
                                         Runtime.StringValueOrNull(args[1]),
                                         Runtime.StringValueOrNull(args[2])) is string r
                ? new LispString(r) : Nil.Instance, "%PACKAGE-RID-FOR"));
        SymInPkg("%PACKAGE-RID-FOR", "DOTCL").Function = Emitter.CilAssembler.GetFunction("%PACKAGE-RID-FOR");

        // The text the debugger banner and the non-interactive diagnostics print
        // for a condition. Not exported: this exists so a test can assert that the
        // banner and PRINC-TO-STRING agree without capturing process output.
        RegisterUnaryOnSymbol("%CONDITION-REPORT-STRING", "DOTCL",
            a => new LispString(ConditionText.Report(a)));
        RegisterUnaryOnSymbol("%CONDITION-TYPE-STRING", "DOTCL",
            a => new LispString(ConditionText.TypeName(a)));
        RegisterUnaryOnSymbol("%CONDITION-REPORT-LINE", "DOTCL",
            a => new LispString(ConditionText.Line(a)));

        // Float bit-level access. Non-standard, so these land in DOTCL-INTERNAL,
        // SymForRegistration's fallback, and are reached from other packages through
        // the bridge in Startup.SymFn, which is consulted only AFTER the caller's own
        // package. An earlier revision interned them in CL instead, on the premise that
        // nibbles calls them as CL symbols; it does not. Its #-(or abcl allegro ccl
        // clasp clisp cmu ecl lispworks mezzano sbcl) branch calls them unqualified,
        // resolving to the portable NIBBLES:: definitions in the library's own float.lisp.
        //
        // Keeping them in CL was actively harmful: CL is probed before the caller's
        // package, so a same-named function in any other package was shadowed. SBCL's
        // cross-compiler defines its target floats as (defstruct (single-float ...))
        // whose inherited-slot accessor is SB-KERNEL:SINGLE-FLOAT-BITS; the CL entry
        // hijacked every call to it and broke make-host-1 at src/code/cross-float.
        RegisterUnary("SINGLE-FLOAT-BITS", a => {
            if (a is SingleFloat sf)
                return Fixnum.Make(Compat.SingleToInt32Bits(sf.Value));
            throw new LispErrorException(new LispTypeError("SINGLE-FLOAT-BITS: not a single-float", a));
        });
        RegisterUnary("DOUBLE-FLOAT-BITS", a => {
            if (a is DoubleFloat df)
                return Fixnum.Make(BitConverter.DoubleToInt64Bits(df.Value));
            throw new LispErrorException(new LispTypeError("DOUBLE-FLOAT-BITS: not a double-float", a));
        });
        RegisterUnary("DOUBLE-FLOAT-HIGH-BITS", a => {
            if (a is DoubleFloat df)
                return Fixnum.Make((int)(BitConverter.DoubleToInt64Bits(df.Value) >> 32));
            throw new LispErrorException(new LispTypeError("DOUBLE-FLOAT-HIGH-BITS: not a double-float", a));
        });
        RegisterUnary("DOUBLE-FLOAT-LOW-BITS", a => {
            if (a is DoubleFloat df)
                return Fixnum.Make((int)(BitConverter.DoubleToInt64Bits(df.Value) & 0xFFFFFFFFL));
            throw new LispErrorException(new LispTypeError("DOUBLE-FLOAT-LOW-BITS: not a double-float", a));
        });
        RegisterUnary("MAKE-SINGLE-FLOAT", a => {
            long bits = a is Fixnum f ? f.Value : throw new LispErrorException(new LispTypeError("MAKE-SINGLE-FLOAT: not an integer", a));
            return new SingleFloat(Compat.Int32BitsToSingle((int)bits));
        });
        RegisterUnary("MAKE-DOUBLE-FLOAT", a => {
            long bits = a is Fixnum f ? f.Value : throw new LispErrorException(new LispTypeError("MAKE-DOUBLE-FLOAT: not an integer", a));
            return new DoubleFloat(BitConverter.Int64BitsToDouble(bits));
        });
        // Unqualified access from CL-USER, as before: the compiler resolves a name
        // read there against CL-USER itself, so without this the call does not compile.
        // Importing into CL-USER is safe in a way interning into CL is not: CL-USER is
        // not a Package.IsBridgeSource, so it is consulted only for code actually read
        // in CL-USER and can never shadow a same-named function in another package.
        foreach (var floatBitSym in new[] {
            "SINGLE-FLOAT-BITS", "DOUBLE-FLOAT-BITS", "DOUBLE-FLOAT-HIGH-BITS",
            "DOUBLE-FLOAT-LOW-BITS", "MAKE-SINGLE-FLOAT", "MAKE-DOUBLE-FLOAT" })
        {
            CLUser.Import(SymForRegistration(floatBitSym));
        }

        // REPL variables: *, **, ***, +, ++, +++, /, //, ///
        foreach (var name in new[] { "*", "**", "***", "+", "++", "+++", "/", "//", "///" })
        {
            var vs = CL.FindSymbol(name).symbol ?? InternExport(name);
            if (!vs.IsSpecial) { vs.IsSpecial = true; vs.Value = Nil.Instance; }
        }
        // - is the current expression (treated as a variable)
        var minusSym = CL.FindSymbol("-").symbol ?? InternExport("-");
        if (!minusSym.IsSpecial) { minusSym.IsSpecial = true; minusSym.Value = Nil.Instance; }

        // Export all 978 standard CL symbols (so TEST-IF-NOT-IN-CL-PACKAGE passes)
        foreach (var name in new[] {
            "&ALLOW-OTHER-KEYS", "&AUX", "&BODY", "&ENVIRONMENT", "&KEY", "&OPTIONAL", "&REST", "&WHOLE",
            "*", "**", "***", "*BREAK-ON-SIGNALS*", "*COMPILE-FILE-PATHNAME*", "*COMPILE-FILE-TRUENAME*", "*COMPILE-PRINT*", "*COMPILE-VERBOSE*",
            "*DEBUG-IO*", "*DEBUGGER-HOOK*", "*DEFAULT-PATHNAME-DEFAULTS*", "*ERROR-OUTPUT*", "*FEATURES*", "*GENSYM-COUNTER*", "*LOAD-PATHNAME*", "*LOAD-PRINT*",
            "*LOAD-TRUENAME*", "*LOAD-VERBOSE*", "*MACROEXPAND-HOOK*", "*MODULES*", "*PACKAGE*", "*PRINT-ARRAY*", "*PRINT-BASE*", "*PRINT-CASE*",
            "*PRINT-CIRCLE*", "*PRINT-ESCAPE*", "*PRINT-GENSYM*", "*PRINT-LENGTH*", "*PRINT-LEVEL*", "*PRINT-LINES*", "*PRINT-MISER-WIDTH*", "*PRINT-PPRINT-DISPATCH*",
            "*PRINT-PRETTY*", "*PRINT-RADIX*", "*PRINT-READABLY*", "*PRINT-RIGHT-MARGIN*", "*QUERY-IO*", "*RANDOM-STATE*", "*READ-BASE*", "*READ-DEFAULT-FLOAT-FORMAT*",
            "*READ-EVAL*", "*READ-SUPPRESS*", "*READTABLE*", "*STANDARD-INPUT*", "*STANDARD-OUTPUT*", "*TERMINAL-IO*", "*TRACE-OUTPUT*", "+",
            "++", "+++", "-", "/", "//", "///", "/=", "1+",
            "1-", "<", "<=", "=", ">", ">=", "ABORT", "ABS",
            "ACONS", "ACOS", "ACOSH", "ADD-METHOD", "ADJOIN", "ADJUST-ARRAY", "ADJUSTABLE-ARRAY-P", "ALLOCATE-INSTANCE",
            "ALPHA-CHAR-P", "ALPHANUMERICP", "AND", "APPEND", "APPLY", "APROPOS", "APROPOS-LIST", "AREF",
            "ARITHMETIC-ERROR", "ARITHMETIC-ERROR-OPERANDS", "ARITHMETIC-ERROR-OPERATION", "ARRAY", "ARRAY-DIMENSION", "ARRAY-DIMENSION-LIMIT", "ARRAY-DIMENSIONS", "ARRAY-DISPLACEMENT",
            "ARRAY-ELEMENT-TYPE", "ARRAY-HAS-FILL-POINTER-P", "ARRAY-IN-BOUNDS-P", "ARRAY-RANK", "ARRAY-RANK-LIMIT", "ARRAY-ROW-MAJOR-INDEX", "ARRAY-TOTAL-SIZE", "ARRAY-TOTAL-SIZE-LIMIT",
            "ARRAYP", "ASH", "ASIN", "ASINH", "ASSERT", "ASSOC", "ASSOC-IF", "ASSOC-IF-NOT",
            "ATAN", "ATANH", "ATOM", "BASE-CHAR", "BASE-STRING", "BIGNUM", "BIT", "BIT-AND",
            "BIT-ANDC1", "BIT-ANDC2", "BIT-EQV", "BIT-IOR", "BIT-NAND", "BIT-NOR", "BIT-NOT", "BIT-ORC1",
            "BIT-ORC2", "BIT-VECTOR", "BIT-VECTOR-P", "BIT-XOR", "BLOCK", "BOOLE", "BOOLE-1", "BOOLE-2",
            "BOOLE-AND", "BOOLE-ANDC1", "BOOLE-ANDC2", "BOOLE-C1", "BOOLE-C2", "BOOLE-CLR", "BOOLE-EQV", "BOOLE-IOR",
            "BOOLE-NAND", "BOOLE-NOR", "BOOLE-ORC1", "BOOLE-ORC2", "BOOLE-SET", "BOOLE-XOR", "BOOLEAN", "BOTH-CASE-P",
            "BOUNDP", "BREAK", "BROADCAST-STREAM", "BROADCAST-STREAM-STREAMS", "BUILT-IN-CLASS", "BUTLAST", "BYTE", "BYTE-POSITION",
            "BYTE-SIZE", "CAAAAR", "CAAADR", "CAAAR", "CAADAR", "CAADDR", "CAADR", "CAAR",
            "CADAAR", "CADADR", "CADAR", "CADDAR", "CADDDR", "CADDR", "CADR", "CALL-ARGUMENTS-LIMIT",
            "CALL-METHOD", "CALL-NEXT-METHOD", "CAR", "CASE", "CATCH", "CCASE", "CDAAAR", "CDAADR",
            "CDAAR", "CDADAR", "CDADDR", "CDADR", "CDAR", "CDDAAR", "CDDADR", "CDDAR",
            "CDDDAR", "CDDDDR", "CDDDR", "CDDR", "CDR", "CEILING", "CELL-ERROR", "CELL-ERROR-NAME",
            "CERROR", "CHANGE-CLASS", "CHAR", "CHAR-CODE", "CHAR-CODE-LIMIT", "CHAR-DOWNCASE", "CHAR-EQUAL", "CHAR-GREATERP",
            "CHAR-INT", "CHAR-LESSP", "CHAR-NAME", "CHAR-NOT-EQUAL", "CHAR-NOT-GREATERP", "CHAR-NOT-LESSP", "CHAR-UPCASE", "CHAR/=",
            "CHAR<", "CHAR<=", "CHAR=", "CHAR>", "CHAR>=", "CHARACTER", "CHARACTERP", "CHECK-TYPE",
            "CIS", "CLASS", "CLASS-NAME", "CLASS-OF", "CLEAR-INPUT", "CLEAR-OUTPUT", "CLOSE", "CLRHASH",
            "CODE-CHAR", "COERCE", "COMPILATION-SPEED", "COMPILE", "COMPILE-FILE", "COMPILE-FILE-PATHNAME", "COMPILED-FUNCTION", "COMPILED-FUNCTION-P",
            "COMPILER-MACRO", "COMPILER-MACRO-FUNCTION", "COMPLEMENT", "COMPLEX", "COMPLEXP", "COMPUTE-APPLICABLE-METHODS", "COMPUTE-RESTARTS", "CONCATENATE",
            "CONCATENATED-STREAM", "CONCATENATED-STREAM-STREAMS", "COND", "CONDITION", "CONJUGATE", "CONS", "CONSP", "CONSTANTLY",
            "CONSTANTP", "CONTINUE", "CONTROL-ERROR", "COPY-ALIST", "COPY-LIST", "COPY-PPRINT-DISPATCH", "COPY-READTABLE", "COPY-SEQ",
            "COPY-STRUCTURE", "COPY-SYMBOL", "COPY-TREE", "COS", "COSH", "COUNT", "COUNT-IF", "COUNT-IF-NOT",
            "CTYPECASE", "DEBUG", "DECF", "DECLAIM", "DECLARATION", "DECLARE", "DECODE-FLOAT", "DECODE-UNIVERSAL-TIME",
            "DEFCLASS", "DEFCONSTANT", "DEFGENERIC", "DEFINE-COMPILER-MACRO", "DEFINE-CONDITION", "DEFINE-METHOD-COMBINATION", "DEFINE-MODIFY-MACRO", "DEFINE-SETF-EXPANDER",
            "DEFINE-SYMBOL-MACRO", "DEFMACRO", "DEFMETHOD", "DEFPACKAGE", "DEFPARAMETER", "DEFSETF", "DEFSTRUCT", "DEFTYPE",
            "DEFUN", "DEFVAR", "DELETE", "DELETE-DUPLICATES", "DELETE-FILE", "DELETE-IF", "DELETE-IF-NOT", "DELETE-PACKAGE",
            "DENOMINATOR", "DEPOSIT-FIELD", "DESCRIBE", "DESCRIBE-OBJECT", "DESTRUCTURING-BIND", "DIGIT-CHAR", "DIGIT-CHAR-P", "DIRECTORY",
            "DIRECTORY-NAMESTRING", "DISASSEMBLE", "DIVISION-BY-ZERO", "DO", "DO*", "DO-ALL-SYMBOLS", "DO-EXTERNAL-SYMBOLS", "DO-SYMBOLS",
            "DOCUMENTATION", "DOLIST", "DOTIMES", "DOUBLE-FLOAT", "DOUBLE-FLOAT-EPSILON", "DOUBLE-FLOAT-NEGATIVE-EPSILON", "DPB", "DRIBBLE",
            "DYNAMIC-EXTENT", "ECASE", "ECHO-STREAM", "ECHO-STREAM-INPUT-STREAM", "ECHO-STREAM-OUTPUT-STREAM", "ED", "EIGHTH", "ELT",
            "ENCODE-UNIVERSAL-TIME", "END-OF-FILE", "ENDP", "ENOUGH-NAMESTRING", "ENSURE-DIRECTORIES-EXIST", "ENSURE-GENERIC-FUNCTION", "EQ", "EQL",
            "EQUAL", "EQUALP", "ERROR", "ETYPECASE", "EVAL", "EVAL-WHEN", "EVENP", "EVERY",
            "EXP", "EXPORT", "EXPT", "EXTENDED-CHAR", "FBOUNDP", "FCEILING", "FDEFINITION", "FFLOOR",
            "FIFTH", "FILE-AUTHOR", "FILE-ERROR", "FILE-ERROR-PATHNAME", "FILE-LENGTH", "FILE-NAMESTRING", "FILE-POSITION", "FILE-STREAM",
            "FILE-STRING-LENGTH", "FILE-WRITE-DATE", "FILL", "FILL-POINTER", "FIND", "FIND-ALL-SYMBOLS", "FIND-CLASS", "FIND-IF",
            "FIND-IF-NOT", "FIND-METHOD", "FIND-PACKAGE", "FIND-RESTART", "FIND-SYMBOL", "FINISH-OUTPUT", "FIRST", "FIXNUM",
            "FLET", "FLOAT", "FLOAT-DIGITS", "FLOAT-PRECISION", "FLOAT-RADIX", "FLOAT-SIGN", "FLOATING-POINT-INEXACT", "FLOATING-POINT-INVALID-OPERATION",
            "FLOATING-POINT-OVERFLOW", "FLOATING-POINT-UNDERFLOW", "FLOATP", "FLOOR", "FMAKUNBOUND", "FORCE-OUTPUT", "FORMAT", "FORMATTER",
            "FOURTH", "FRESH-LINE", "FROUND", "FTRUNCATE", "FTYPE", "FUNCALL", "FUNCTION", "FUNCTION-KEYWORDS",
            "FUNCTION-LAMBDA-EXPRESSION", "FUNCTIONP", "GCD", "GENERIC-FUNCTION", "GENSYM", "GENTEMP", "GET", "GET-DECODED-TIME",
            "GET-DISPATCH-MACRO-CHARACTER", "GET-INTERNAL-REAL-TIME", "GET-INTERNAL-RUN-TIME", "GET-MACRO-CHARACTER", "GET-OUTPUT-STREAM-STRING", "GET-PROPERTIES", "GET-SETF-EXPANSION", "GET-UNIVERSAL-TIME",
            "GETF", "GETHASH", "GO", "GRAPHIC-CHAR-P", "HANDLER-BIND", "HANDLER-CASE", "HASH-TABLE", "HASH-TABLE-COUNT",
            "HASH-TABLE-P", "HASH-TABLE-REHASH-SIZE", "HASH-TABLE-REHASH-THRESHOLD", "HASH-TABLE-SIZE", "HASH-TABLE-TEST", "HOST-NAMESTRING", "IDENTITY", "IF",
            "IGNORABLE", "IGNORE", "IGNORE-ERRORS", "IMAGPART", "IMPORT", "IN-PACKAGE", "INCF", "INITIALIZE-INSTANCE",
            "INLINE", "INPUT-STREAM-P", "INSPECT", "INTEGER", "INTEGER-DECODE-FLOAT", "INTEGER-LENGTH", "INTEGERP", "INTERACTIVE-STREAM-P",
            "INTERN", "INTERNAL-TIME-UNITS-PER-SECOND", "INTERSECTION", "INVALID-METHOD-ERROR", "INVOKE-DEBUGGER", "INVOKE-RESTART", "INVOKE-RESTART-INTERACTIVELY", "ISQRT",
            "KEYWORD", "KEYWORDP", "LABELS", "LAMBDA", "LAMBDA-LIST-KEYWORDS", "LAMBDA-PARAMETERS-LIMIT", "LAST", "LCM",
            "LDB", "LDB-TEST", "LDIFF", "LEAST-NEGATIVE-DOUBLE-FLOAT", "LEAST-NEGATIVE-LONG-FLOAT", "LEAST-NEGATIVE-NORMALIZED-DOUBLE-FLOAT", "LEAST-NEGATIVE-NORMALIZED-LONG-FLOAT", "LEAST-NEGATIVE-NORMALIZED-SHORT-FLOAT",
            "LEAST-NEGATIVE-NORMALIZED-SINGLE-FLOAT", "LEAST-NEGATIVE-SHORT-FLOAT", "LEAST-NEGATIVE-SINGLE-FLOAT", "LEAST-POSITIVE-DOUBLE-FLOAT", "LEAST-POSITIVE-LONG-FLOAT", "LEAST-POSITIVE-NORMALIZED-DOUBLE-FLOAT", "LEAST-POSITIVE-NORMALIZED-LONG-FLOAT", "LEAST-POSITIVE-NORMALIZED-SHORT-FLOAT",
            "LEAST-POSITIVE-NORMALIZED-SINGLE-FLOAT", "LEAST-POSITIVE-SHORT-FLOAT", "LEAST-POSITIVE-SINGLE-FLOAT", "LENGTH", "LET", "LET*", "LISP-IMPLEMENTATION-TYPE", "LISP-IMPLEMENTATION-VERSION",
            "LIST", "LIST*", "LIST-ALL-PACKAGES", "LIST-LENGTH", "LISTEN", "LISTP", "LOAD", "LOAD-LOGICAL-PATHNAME-TRANSLATIONS",
            "LOAD-TIME-VALUE", "LOCALLY", "LOG", "LOGAND", "LOGANDC1", "LOGANDC2", "LOGBITP", "LOGCOUNT",
            "LOGEQV", "LOGICAL-PATHNAME", "LOGICAL-PATHNAME-TRANSLATIONS", "LOGIOR", "LOGNAND", "LOGNOR", "LOGNOT", "LOGORC1",
            "LOGORC2", "LOGTEST", "LOGXOR", "LONG-FLOAT", "LONG-FLOAT-EPSILON", "LONG-FLOAT-NEGATIVE-EPSILON", "LONG-SITE-NAME", "LOOP",
            "LOOP-FINISH", "LOWER-CASE-P", "MACHINE-INSTANCE", "MACHINE-TYPE", "MACHINE-VERSION", "MACRO-FUNCTION", "MACROEXPAND", "MACROEXPAND-1",
            "MACROLET", "MAKE-ARRAY", "MAKE-BROADCAST-STREAM", "MAKE-CONCATENATED-STREAM", "MAKE-CONDITION", "MAKE-DISPATCH-MACRO-CHARACTER", "MAKE-ECHO-STREAM", "MAKE-HASH-TABLE",
            "MAKE-INSTANCE", "MAKE-INSTANCES-OBSOLETE", "MAKE-LIST", "MAKE-LOAD-FORM", "MAKE-LOAD-FORM-SAVING-SLOTS", "MAKE-METHOD", "MAKE-PACKAGE", "MAKE-PATHNAME",
            "MAKE-RANDOM-STATE", "MAKE-SEQUENCE", "MAKE-STRING", "MAKE-STRING-INPUT-STREAM", "MAKE-STRING-OUTPUT-STREAM", "MAKE-SYMBOL", "MAKE-SYNONYM-STREAM", "MAKE-TWO-WAY-STREAM",
            "MAKUNBOUND", "MAP", "MAP-INTO", "MAPC", "MAPCAN", "MAPCAR", "MAPCON", "MAPHASH",
            "MAPL", "MAPLIST", "MASK-FIELD", "MAX", "MEMBER", "MEMBER-IF", "MEMBER-IF-NOT", "MERGE",
            "MERGE-PATHNAMES", "METHOD", "METHOD-COMBINATION", "METHOD-COMBINATION-ERROR", "METHOD-QUALIFIERS", "MIN", "MINUSP", "MISMATCH",
            "MOD", "MOST-NEGATIVE-DOUBLE-FLOAT", "MOST-NEGATIVE-FIXNUM", "MOST-NEGATIVE-LONG-FLOAT", "MOST-NEGATIVE-SHORT-FLOAT", "MOST-NEGATIVE-SINGLE-FLOAT", "MOST-POSITIVE-DOUBLE-FLOAT", "MOST-POSITIVE-FIXNUM",
            "MOST-POSITIVE-LONG-FLOAT", "MOST-POSITIVE-SHORT-FLOAT", "MOST-POSITIVE-SINGLE-FLOAT", "MUFFLE-WARNING", "MULTIPLE-VALUE-BIND", "MULTIPLE-VALUE-CALL", "MULTIPLE-VALUE-LIST", "MULTIPLE-VALUE-PROG1",
            "MULTIPLE-VALUE-SETQ", "MULTIPLE-VALUES-LIMIT", "NAME-CHAR", "NAMESTRING", "NBUTLAST", "NCONC", "NEXT-METHOD-P", "NIL",
            "NINTERSECTION", "NINTH", "NO-APPLICABLE-METHOD", "NO-NEXT-METHOD", "NOT", "NOTANY", "NOTEVERY", "NOTINLINE",
            "NRECONC", "NREVERSE", "NSET-DIFFERENCE", "NSET-EXCLUSIVE-OR", "NSTRING-CAPITALIZE", "NSTRING-DOWNCASE", "NSTRING-UPCASE", "NSUBLIS",
            "NSUBST", "NSUBST-IF", "NSUBST-IF-NOT", "NSUBSTITUTE", "NSUBSTITUTE-IF", "NSUBSTITUTE-IF-NOT", "NTH", "NTH-VALUE",
            "NTHCDR", "NULL", "NUMBER", "NUMBERP", "NUMERATOR", "NUNION", "ODDP", "OPEN",
            "OPEN-STREAM-P", "OPTIMIZE", "OR", "OTHERWISE", "OUTPUT-STREAM-P", "PACKAGE", "PACKAGE-ERROR", "PACKAGE-ERROR-PACKAGE",
            "PACKAGE-NAME", "PACKAGE-NICKNAMES", "PACKAGE-SHADOWING-SYMBOLS", "PACKAGE-USE-LIST", "PACKAGE-USED-BY-LIST", "PACKAGEP", "PAIRLIS", "PARSE-ERROR",
            "PARSE-INTEGER", "PARSE-NAMESTRING", "PATHNAME", "PATHNAME-DEVICE", "PATHNAME-DIRECTORY", "PATHNAME-HOST", "PATHNAME-MATCH-P", "PATHNAME-NAME",
            "PATHNAME-TYPE", "PATHNAME-VERSION", "PATHNAMEP", "PEEK-CHAR", "PHASE", "PI", "PLUSP", "POP",
            "POSITION", "POSITION-IF", "POSITION-IF-NOT", "PPRINT", "PPRINT-DISPATCH", "PPRINT-EXIT-IF-LIST-EXHAUSTED", "PPRINT-FILL", "PPRINT-INDENT",
            "PPRINT-LINEAR", "PPRINT-LOGICAL-BLOCK", "PPRINT-NEWLINE", "PPRINT-POP", "PPRINT-TAB", "PPRINT-TABULAR", "PRIN1", "PRIN1-TO-STRING",
            "PRINC", "PRINC-TO-STRING", "PRINT", "PRINT-NOT-READABLE", "PRINT-NOT-READABLE-OBJECT", "PRINT-OBJECT", "PRINT-UNREADABLE-OBJECT", "PROBE-FILE",
            "PROCLAIM", "PROG", "PROG*", "PROG1", "PROG2", "PROGN", "PROGRAM-ERROR", "PROGV",
            "PROVIDE", "PSETF", "PSETQ", "PUSH", "PUSHNEW", "QUOTE", "RANDOM", "RANDOM-STATE",
            "RANDOM-STATE-P", "RASSOC", "RASSOC-IF", "RASSOC-IF-NOT", "RATIO", "RATIONAL", "RATIONALIZE", "RATIONALP",
            "READ", "READ-BYTE", "READ-CHAR", "READ-CHAR-NO-HANG", "READ-DELIMITED-LIST", "READ-FROM-STRING", "READ-LINE", "READ-PRESERVING-WHITESPACE",
            "READ-SEQUENCE", "READER-ERROR", "READTABLE", "READTABLE-CASE", "READTABLEP", "REAL", "REALP", "REALPART",
            "REDUCE", "REINITIALIZE-INSTANCE", "REM", "REMF", "REMHASH", "REMOVE", "REMOVE-DUPLICATES", "REMOVE-IF",
            "REMOVE-IF-NOT", "REMOVE-METHOD", "REMPROP", "RENAME-FILE", "RENAME-PACKAGE", "REPLACE", "REQUIRE", "REST",
            "RESTART", "RESTART-BIND", "RESTART-CASE", "RESTART-NAME", "RETURN", "RETURN-FROM", "REVAPPEND", "REVERSE",
            "ROOM", "ROTATEF", "ROUND", "ROW-MAJOR-AREF", "RPLACA", "RPLACD", "SAFETY", "SATISFIES",
            "SBIT", "SCALE-FLOAT", "SCHAR", "SEARCH", "SECOND", "SEQUENCE", "SERIOUS-CONDITION", "SET",
            "SET-DIFFERENCE", "SET-DISPATCH-MACRO-CHARACTER", "SET-EXCLUSIVE-OR", "SET-MACRO-CHARACTER", "SET-PPRINT-DISPATCH", "SET-SYNTAX-FROM-CHAR", "SETF", "SETQ",
            "SEVENTH", "SHADOW", "SHADOWING-IMPORT", "SHARED-INITIALIZE", "SHIFTF", "SHORT-FLOAT", "SHORT-FLOAT-EPSILON", "SHORT-FLOAT-NEGATIVE-EPSILON",
            "SHORT-SITE-NAME", "SIGNAL", "SIGNED-BYTE", "SIGNUM", "SIMPLE-ARRAY", "SIMPLE-BASE-STRING", "SIMPLE-BIT-VECTOR", "SIMPLE-BIT-VECTOR-P",
            "SIMPLE-CONDITION", "SIMPLE-CONDITION-FORMAT-ARGUMENTS", "SIMPLE-CONDITION-FORMAT-CONTROL", "SIMPLE-ERROR", "SIMPLE-STRING", "SIMPLE-STRING-P", "SIMPLE-TYPE-ERROR", "SIMPLE-VECTOR",
            "SIMPLE-VECTOR-P", "SIMPLE-WARNING", "SIN", "SINGLE-FLOAT", "SINGLE-FLOAT-EPSILON", "SINGLE-FLOAT-NEGATIVE-EPSILON", "SINH", "SIXTH",
            "SLEEP", "SLOT-BOUNDP", "SLOT-EXISTS-P", "SLOT-MAKUNBOUND", "SLOT-MISSING", "SLOT-UNBOUND", "SLOT-VALUE", "SOFTWARE-TYPE",
            "SOFTWARE-VERSION", "SOME", "SORT", "SPACE", "SPECIAL", "SPECIAL-OPERATOR-P", "SPEED", "SQRT",
            "STABLE-SORT", "STANDARD", "STANDARD-CHAR", "STANDARD-CHAR-P", "STANDARD-CLASS", "STANDARD-GENERIC-FUNCTION", "STANDARD-METHOD", "STANDARD-OBJECT",
            "STEP", "STORAGE-CONDITION", "STORE-VALUE", "STREAM", "STREAM-ELEMENT-TYPE", "STREAM-ERROR", "STREAM-ERROR-STREAM", "STREAM-EXTERNAL-FORMAT",
            "STREAMP", "STRING", "STRING-CAPITALIZE", "STRING-DOWNCASE", "STRING-EQUAL", "STRING-GREATERP", "STRING-LEFT-TRIM", "STRING-LESSP",
            "STRING-NOT-EQUAL", "STRING-NOT-GREATERP", "STRING-NOT-LESSP", "STRING-RIGHT-TRIM", "STRING-STREAM", "STRING-TRIM", "STRING-UPCASE", "STRING/=",
            "STRING<", "STRING<=", "STRING=", "STRING>", "STRING>=", "STRINGP", "STRUCTURE", "STRUCTURE-CLASS",
            "STRUCTURE-OBJECT", "STYLE-WARNING", "SUBLIS", "SUBSEQ", "SUBSETP", "SUBST", "SUBST-IF", "SUBST-IF-NOT",
            "SUBSTITUTE", "SUBSTITUTE-IF", "SUBSTITUTE-IF-NOT", "SUBTYPEP", "SVREF", "SXHASH", "SYMBOL", "SYMBOL-FUNCTION",
            "SYMBOL-MACROLET", "SYMBOL-NAME", "SYMBOL-PACKAGE", "SYMBOL-PLIST", "SYMBOL-VALUE", "SYMBOLP", "SYNONYM-STREAM", "SYNONYM-STREAM-SYMBOL",
            "T", "TAGBODY", "TAILP", "TAN", "TANH", "TENTH", "TERPRI", "THE",
            "THIRD", "THROW", "TIME", "TRACE", "TRANSLATE-LOGICAL-PATHNAME", "TRANSLATE-PATHNAME", "TREE-EQUAL", "TRUENAME",
            "TRUNCATE", "TWO-WAY-STREAM", "TWO-WAY-STREAM-INPUT-STREAM", "TWO-WAY-STREAM-OUTPUT-STREAM", "TYPE", "TYPE-ERROR", "TYPE-ERROR-DATUM", "TYPE-ERROR-EXPECTED-TYPE",
            "TYPE-OF", "TYPECASE", "TYPEP", "UNBOUND-SLOT", "UNBOUND-SLOT-INSTANCE", "UNBOUND-VARIABLE", "UNDEFINED-FUNCTION", "UNEXPORT",
            "UNINTERN", "UNION", "UNLESS", "UNREAD-CHAR", "UNSIGNED-BYTE", "UNTRACE", "UNUSE-PACKAGE", "UNWIND-PROTECT",
            "UPDATE-INSTANCE-FOR-DIFFERENT-CLASS", "UPDATE-INSTANCE-FOR-REDEFINED-CLASS", "UPGRADED-ARRAY-ELEMENT-TYPE", "UPGRADED-COMPLEX-PART-TYPE", "UPPER-CASE-P", "USE-PACKAGE", "USE-VALUE", "USER-HOMEDIR-PATHNAME",
            "VALUES", "VALUES-LIST", "VARIABLE", "VECTOR", "VECTOR-POP", "VECTOR-PUSH", "VECTOR-PUSH-EXTEND", "VECTORP",
            "WARN", "WARNING", "WHEN", "WILD-PATHNAME-P", "WITH-ACCESSORS", "WITH-COMPILATION-UNIT", "WITH-CONDITION-RESTARTS", "WITH-HASH-TABLE-ITERATOR",
            "WITH-INPUT-FROM-STRING", "WITH-OPEN-FILE", "WITH-OPEN-STREAM", "WITH-OUTPUT-TO-STRING", "WITH-PACKAGE-ITERATOR", "WITH-SIMPLE-RESTART", "WITH-SLOTS", "WITH-STANDARD-IO-SYNTAX",
            "WRITE", "WRITE-BYTE", "WRITE-CHAR", "WRITE-LINE", "WRITE-SEQUENCE", "WRITE-STRING", "WRITE-TO-STRING", "Y-OR-N-P",
            "YES-OR-NO-P", "ZEROP",
        }) { InternExport(name); }

        // Set up missing standard CL special variables
        foreach (var (vname, vval) in new (string, LispObject)[] {
            ("**", Nil.Instance), ("***", Nil.Instance),
            ("++", Nil.Instance), ("+++", Nil.Instance),
            ("//", Nil.Instance), ("///", Nil.Instance),
            ("*BREAK-ON-SIGNALS*", Nil.Instance),
            ("*COMPILE-PRINT*", Nil.Instance),
            ("*COMPILE-VERBOSE*", Nil.Instance),
            ("*DEBUGGER-HOOK*", Nil.Instance),
            // CLHS 3.8.7: the initial value is a function designator equivalent to
            // FUNCALL. Libraries that expand via (funcall *macroexpand-hook* fn form env);
            // e.g. introspect-environment:compiler-macroexpand-1: need a non-NIL
            // designator here. dotcl's own macroexpander (Runtime.TryMacroexpand1)
            // calls macro functions directly and never reads this var, so the value
            // only affects such library callers.
            ("*MACROEXPAND-HOOK*", Sym("FUNCALL")),
            ("*PRINT-ARRAY*", T.Instance),
            ("*PRINT-BASE*", Fixnum.Make(10)),
            ("*PRINT-CASE*", Keyword("UPCASE")),
            ("*PRINT-CIRCLE*", Nil.Instance),
            ("*PRINT-GENSYM*", T.Instance),
            ("*PRINT-LENGTH*", Nil.Instance),
            ("*PRINT-LEVEL*", Nil.Instance),
            ("*PRINT-LINES*", Nil.Instance),
            ("*PRINT-MISER-WIDTH*", Nil.Instance),
            ("*PRINT-PRETTY*", T.Instance),
            ("*PRINT-RADIX*", Nil.Instance),
            ("*PRINT-READABLY*", Nil.Instance),
            ("*PRINT-RIGHT-MARGIN*", Nil.Instance),
            ("*READ-EVAL*", T.Instance),
            ("*GENSYM-COUNTER*", Fixnum.Make(0)),
        })
        {
            var vsym = CL.FindSymbol(vname).symbol;
            if (vsym != null && !vsym.IsSpecial)
            {
                vsym.IsSpecial = true;
                vsym.Value = vval;
            }
        }

        // Initialize *gensym-counter*
        Runtime.InitGensymCounter();

        // Initialize built-in CLOS classes
        InitializeBuiltinClasses();

        // ClassOf(*readtable*) now returns READTABLE class via Runtime.ClassOf mapping

        // Remaining function registrations moved to Register*Builtins methods:
        // Runtime.Misc.cs: RegisterMiscBuiltins()
        // Runtime.Core.cs: RegisterCoreBuiltins()
        // Runtime.Packages.cs: RegisterPackageBuiltins()

        // INTERNAL-TIME-UNITS-PER-SECOND is a constant. Microseconds: both
        // GET-INTERNAL-REAL-TIME (high-resolution counter) and
        // GET-INTERNAL-RUN-TIME (process CPU time) report in this unit.
        var ituSym = InternExport("INTERNAL-TIME-UNITS-PER-SECOND");
        ituSym.Value = Fixnum.Make(1000000);
        ituSym.IsConstant = true;
    }

    /// <summary>Convert a pathname designator to LispPathname.</summary>
    internal static LispPathname ToPathname(LispObject obj, string caller)
    {
        return Runtime.ToPathnameDesignator(obj, caller);
    }

    /// <summary>Compare two LispObjects for structural equality (for pathname components).</summary>
    internal static bool LispObjectEqual(LispObject? a, LispObject? b)
    {
        if (a == null && b == null) return true;
        if (a == null || b == null) return false;
        if (a is Nil && b is Nil) return true;
        if (a is LispString sa && b is LispString sb) return sa.Value == sb.Value;
        if (a is Symbol syma && b is Symbol symb) return syma.Name == symb.Name && syma.HomePackage?.Name == symb.HomePackage?.Name;
        if (a is Cons ca && b is Cons cb) return LispObjectEqual(ca.Car, cb.Car) && LispObjectEqual(ca.Cdr, cb.Cdr);
        return ReferenceEquals(a, b);
    }

    /// <summary>Convert a Lisp list to an array, counting it first so that exactly
    /// one array of the right size is allocated.</summary>
    internal static LispObject[] ListToArray(Cons list)
    {
        int n = 0;
        for (LispObject cur = list; cur is Cons c; cur = c.Cdr) n++;
        var result = new LispObject[n];
        int i = 0;
        for (LispObject cur = list; cur is Cons c; cur = c.Cdr) result[i++] = c.Car;
        return result;
    }

    // FlushStream: moved to Runtime.IO.cs

    /// <summary>RegisterUnary, and also on the symbol so SYMBOL-FUNCTION finds it.</summary>
    internal static void RegisterUnaryOnSymbol(string name, string pkg, Func<LispObject, LispObject> fn)
    {
        RegisterUnary(name, fn);
        var sym = SymInPkg(name, pkg);
        sym.Function = Emitter.CilAssembler.GetFunction(name);
    }

    internal static void RegisterUnary(string name, Func<LispObject, LispObject> fn)
    {
        var lispFn = new LispFunction(args => {
            if (args.Length != 1)
            {
                throw new LispErrorException(new LispProgramError($"{name}: wrong number of arguments: {args.Length} (expected 1)"));
            }
            return fn(args[0]);
        }, name);
        // Direct-delegate fast path: an exactly-1-arg Invoke1 call runs fn
        // without the args-array InvokeSlow detour. Any other argc still falls
        // back to the args-array wrapper above, which raises the same
        // wrong-number-of-arguments error as before.
        lispFn.SetDirectDelegate(fn);
        Emitter.CilAssembler.RegisterFunction(name, lispFn);
    }

    internal static void RegisterBinary(string name, Func<LispObject, LispObject, LispObject> fn)
    {
        var lispFn = new LispFunction(args => {
            if (args.Length != 2)
                throw new LispErrorException(new LispProgramError($"{name}: wrong number of arguments: {args.Length} (expected 2)"));
            return fn(args[0], args[1]);
        }, name);
        // Direct-delegate fast path (see RegisterUnary).
        lispFn.SetDirectDelegate(fn);
        Emitter.CilAssembler.RegisterFunction(name, lispFn);
    }

    internal static void RegisterTernary(string name, Func<LispObject, LispObject, LispObject, LispObject> fn)
    {
        var lispFn = new LispFunction(args => {
            if (args.Length != 3)
                throw new LispErrorException(new LispProgramError($"{name}: wrong number of arguments: {args.Length} (expected 3)"));
            return fn(args[0], args[1], args[2]);
        }, name);
        // Direct-delegate fast path (see RegisterUnary).
        lispFn.SetDirectDelegate(fn);
        Emitter.CilAssembler.RegisterFunction(name, lispFn);
    }

    /// <summary>
    /// Creates a handler function for handler-case that throws HandlerCaseInvocationException
    /// to perform the non-local exit when the condition matches.
    /// </summary>
    public static LispFunction MakeHandlerCaseFunction(object tag, int clauseIndex) =>
        new LispFunction(args =>
            throw new HandlerCaseInvocationException(
                tag, clauseIndex, args.Length > 0 ? args[0] : Nil.Instance));

    /// <summary>
    /// DOTCL_TRACE_BRIDGE=1 logs every cross-package name-bridge hit (which name,
    /// which package answered). The bridges are the mechanism behind the
    /// "undefined function silently resolved to a same-named foreign function"
    /// class of bug, and the only way to see who still relies on them is to watch
    /// a real workload.
    /// </summary>
    internal static readonly bool TraceBridge =
        Environment.GetEnvironmentVariable("DOTCL_TRACE_BRIDGE") == "1";

    private static readonly System.Collections.Concurrent.ConcurrentDictionary<string, Symbol> _symCache = new();
    private static readonly System.Collections.Concurrent.ConcurrentDictionary<string, Symbol> _symFnCache = new();

    /// <summary>
    /// Deterministic data-symbol resolver for :load-sym (data positions: slot
    /// names, member-type constituents, etc.). Resolution order is fixed:
    /// CL -> DOTCL-INTERNAL (cache the hit) -> cross-package bridge -> intern
    /// placeholder (NOT cached). The cache and the CL->DOTCL-INTERNAL->bridge
    /// ordering make symbol identity stable for the session: a bare data
    /// symbol always resolves to the same Symbol instance regardless of
    /// later fbound-foreign registrations. Function-call sites use SymFn
    /// (via :load-sym-fn) for the bridging behavior.
    /// </summary>
    /// <summary>Sym for a symbol handed to Lisp as a value: T and NIL come back
    /// as T.Instance / Nil.Instance, not their package-table entries.</summary>
    internal static LispObject SymValue(string name) => Runtime.CanonicalizeSymbol(Sym(name));

    // A small direct-mapped cache in front of _symCache, keyed by the identity of the name string:
    // the callers pass string literals (Sym("*PACKAGE*") and the like), the same object every time,
    // so a hit costs an identity hash and a reference compare instead of hashing the characters
    // in a ConcurrentDictionary. A slot holds a name and its symbol together, replaced as a whole;
    // only resolutions that _symCache pins are stored, so a hit answers what Sym would.
    private sealed class SymFrontSlot
    {
        public readonly string Name;
        public readonly Symbol Sym;
        public SymFrontSlot(string name, Symbol sym) { Name = name; Sym = sym; }
    }
    // Two ways: the identity hash picks a PAIR of slots (an even index and the next), a name may sit in
    // either, and a name is only moved out of the way when both are taken. With one slot, two names whose
    // identity hashes collided (the hash is a per-thread sequence, so which pairs collide depends on what the
    // process hashed before) replaced each other on every call: a new SymFrontSlot (32 B) and a lookup in
    // _symCache for each, so a call path using both allocated 64 B more in one process than in another.
    private static readonly SymFrontSlot?[] _symFront = new SymFrontSlot?[4096];
    private static int _symFrontEvict;
    internal static long SymFrontMisses;

    public static Symbol Sym(string name)
    {
        int h = System.Runtime.CompilerServices.RuntimeHelpers.GetHashCode(name) & 4094;
        var a = _symFront[h];
        if (a != null && ReferenceEquals(a.Name, name)) return a.Sym;
        var b = _symFront[h + 1];
        if (b != null && ReferenceEquals(b.Name, name)) return b.Sym;
        return SymSlow(name);
    }

    private static Symbol Pinned(string name, Symbol sym)
    {
        SymFrontMisses++;
        int h = System.Runtime.CompilerServices.RuntimeHelpers.GetHashCode(name) & 4094;
        var slot = new SymFrontSlot(name, sym);
        // An empty slot first, then the one that was not the last to be replaced.
        if (_symFront[h] == null) _symFront[h] = slot;
        else if (_symFront[h + 1] == null) _symFront[h + 1] = slot;
        else _symFront[h + ((_symFrontEvict++) & 1)] = slot;
        return sym;
    }

    private static Symbol SymSlow(string name)
    {
        if (_symCache.TryGetValue(name, out var cached)) return Pinned(name, cached);
        var (sym, status) = CL.FindSymbol(name);
        if (status != SymbolStatus.None) { _symCache[name] = sym; return Pinned(name, sym); }
        // Symbols not in CL go to DOTCL-INTERNAL.
        var (sym2, status2) = Internal.FindSymbol(name);
        if (status2 != SymbolStatus.None) { _symCache[name] = sym2; return Pinned(name, sym2); }
        // Cross-package bridge (replaces the old flat _functions table), limited
        // to dotcl's own namespace: see Package.IsBridgeSource.
        foreach (var pkg in Package.AllPackages)
        {
            if (!pkg.IsBridgeSource) continue;
            var (existingSym, existingStatus) = pkg.FindSymbol(name);
            if (existingStatus != SymbolStatus.None && existingSym.Function != null)
            {
                if (TraceBridge)
                    Console.Error.WriteLine($"[Sym bridge] {name} -> {existingSym.HomePackage?.Name ?? pkg.Name}::{name}");
                _symCache[name] = existingSym;
                return Pinned(name, existingSym);
            }
        }
        // Intern a fresh placeholder in DOTCL-INTERNAL, but DO NOT cache.
        var (newSym, _) = Internal.Intern(name);
        return newSym;
    }

    /// <summary>
    /// Per-site cache for :load-sym (a bare COMMON-LISP / DOTCL-INTERNAL name,
    /// e.g. the callee of a call to a Lisp-defined CL function). Without it every
    /// execution of the site hashed the name into _symCache.
    ///
    /// A resolution is pinned only when Sym put it in _symCache: entries there
    /// are never replaced or removed, so the site answers exactly what Sym would
    /// answer on every later call. A miss (Sym interned an uncached placeholder)
    /// is resolved again next time, as before.
    /// </summary>
    public sealed class SymSite
    {
        private readonly string _name;
        private Symbol? _sym;

        public SymSite(string name) { _name = name; }

        public Symbol Resolve() => _sym ?? SlowResolve();

        private Symbol SlowResolve()
        {
            var s = Sym(_name);
            if (_symCache.TryGetValue(_name, out var cached) && ReferenceEquals(cached, s))
                _sym = s;
            return s;
        }
    }

    /// <summary>
    /// Bridging symbol lookup for unqualified function-call sites (emit :load-sym-fn).
    /// Runs the cross-package bridge BEFORE the DOTCL-INTERNAL check and does NOT cache
    /// the DOTCL-INTERNAL placeholder, so a later-fbound foreign symbol (e.g.
    /// class-precedence-list registered in DOTCL-MOP) is adopted on the next call.
    /// This is the fe63591 Sym behavior, preserved for the function-call case only.
    /// </summary>
    public static Symbol SymFn(string name) => SymFn(name, null);

    /// <summary>
    /// Per-call-site cache for :load-sym-fn. One of these is created per emitted
    /// call site and rooted in the constant pool, so the (name, package) -> Symbol
    /// resolution happens once instead of on every call. SymFn itself is already
    /// memoized, but its key is name + "\0" + package: a fresh string allocated
    /// and hashed on every single function call. That was ~47 ns per call, which
    /// is a third of dotcl's per-call fixed cost.
    ///
    /// Resolution still happens at RUNTIME (on first execution), not at assembly
    /// time: pre-resolving would pin whatever the symbol looked like before the
    /// callee's defun ran.
    /// </summary>
    public sealed class SymFnSite
    {
        private readonly string _name;
        private readonly string? _pkg;
        private Symbol? _sym;

        public SymFnSite(string name, string? pkg) { _name = name; _pkg = pkg; }

        public Symbol Resolve() => _sym ?? SlowResolve();

        private Symbol SlowResolve()
        {
            var s = SymFn(_name, _pkg);
            // Pin only a resolution that actually names something callable;
            // exactly the condition SymFn's own cache uses. An unbound symbol may
            // become fbound later, and the cross-package bridge may then find a
            // different package's definition; caching the miss would freeze the
            // call site on a symbol that never acquires a function.
            if (s.Function != null || s.SetfFunction != null) _sym = s;
            return s;
        }
    }

    /// <summary>
    /// Function-call symbol resolver for :load-sym-fn. Like Sym but bridges to
    /// find the registered fbound symbol. When packageName is supplied (the
    /// symbol's home package at compile time), checks that package first so
    /// unqualified calls resolve to the correct package instead of the first
    /// fbound hit from Package.AllPackages (which caused find-system in
    /// ql-dist to resolve to asdf/footer::find-system, creating infinite
    /// recursion through asdf's search-for-system-definition).
    /// </summary>
    public static Symbol SymFn(string name, string? packageName)
    {
        var cacheKey = packageName is null ? name : name + "\0" + packageName;
        if (_symFnCache.TryGetValue(cacheKey, out var cached)) return cached;
        // The call site's own package decides first: FindSymbol there reproduces
        // what the reader saw, including a SHADOWed name. A package that merely
        // uses CL finds the inherited CL symbol here, so this is only a change of
        // outcome when the caller's package really does own (or shadow) the name;
        // and then the caller's symbol is the only correct answer. Checking CL
        // ahead of this made every call in such a package hit the CL function
        // instead (concrete-syntax-tree shadows FIRST/REST/NTH/CONSP/..., so
        // (cst:nth 1 cst) called CL:NTH on a CST object and quietly returned NIL).
        if (packageName is not null)
        {
            var homePkg = Package.FindPackagePhysical(packageName);
            if (homePkg is not null)
            {
                var (homeSym, homeStatus) = homePkg.FindSymbol(name);
                if (homeStatus != SymbolStatus.None
                    && (homeSym.Function != null || homeSym.SetfFunction != null))
                {
                    _symFnCache[cacheKey] = homeSym;
                    return homeSym;
                }
            }
        }
        var (sym, status) = CL.FindSymbol(name);
        // A CL symbol wins only when it actually names something callable. The CL
        // package also holds non-standard implementation symbols (the backquote
        // markers UNQUOTE / QUASIQUOTE / UNQUOTE-SPLICING, reader internals, ...);
        // those are never fbound, and must not hijack a same-named user function
        // in the caller's package (ironclad's crypto::unquote).
        if (status != SymbolStatus.None && (sym.Function != null || sym.SetfFunction != null))
        { _symFnCache[cacheKey] = sym; return sym; }
        foreach (var pkg in Package.AllPackages)
        {
            if (!pkg.IsBridgeSource) continue;
            var (existingSym, existingStatus) = pkg.FindSymbol(name);
            if (existingStatus != SymbolStatus.None && existingSym.Function != null)
            {
                if (TraceBridge)
                    Console.Error.WriteLine($"[SymFn bridge] {packageName ?? "-"}::{name} -> {existingSym.HomePackage?.Name ?? pkg.Name}::{name}");
                _symFnCache[cacheKey] = existingSym;
                return existingSym;
            }
        }
        // Bridge found no fbound symbol. If the home package has the symbol
        // (even unbound: e.g. reader-interned but never defun'd), return it so
        // an undefined-function condition carries the symbol the user actually
        // named (cell-error-name returns CL-TEST::MY-UNDEFINED-FUNCTION).
        // Falls back to the runtime's own package only if the home package
        // doesn't have the symbol at all.
        if (packageName is not null && Package.FindPackage(packageName) is { } homePkg2)
        {
            var (homeSym2, homeStatus2) = homePkg2.FindSymbol(name);
            if (homeStatus2 != SymbolStatus.None) return homeSym2;
        }
        // An unbound CL symbol still names the call better than a fresh
        // DOTCL-INTERNAL placeholder (not cached: it may become fbound later).
        if (status != SymbolStatus.None) return sym;
        var (sym2, status2) = Internal.FindSymbol(name);
        if (status2 != SymbolStatus.None) return sym2;
        var (newSym, _) = Internal.Intern(name);
        return newSym;
    }

    /// <summary>
    /// Bridge-free symbol lookup for C# function registration (write path).
    /// Only looks in CL and DOTCL-INTERNAL; never adopts symbols from other packages.
    /// Prevents RegisterFunction from silently overwriting other packages' Function slots.
    /// </summary>
    internal static Symbol SymForRegistration(string name)
    {
        var (sym, status) = CL.FindSymbol(name);
        if (status != SymbolStatus.None) return sym;
        var (sym2, status2) = Internal.FindSymbol(name);
        if (status2 != SymbolStatus.None) return sym2;
        var (newSym, _) = Internal.Intern(name);
        return newSym;
    }

    /// <summary>
    /// Load-time symbol pre-interning for .fasl files: intern NAME in PKGNAME if
    /// that package exists, otherwise do nothing. Called from ModuleInit for every
    /// symbol the fasl names, so a symbol reachable only from a not-yet-built
    /// constant (e.g. one appearing solely inside a macro's backquote template)
    /// still exists right after the fasl loads: a later file's defpackage
    /// :import-from must be able to find it. The package guard keeps a fasl that
    /// references a package it does not itself define from interning a placeholder
    /// somewhere wrong.
    /// </summary>
    public static void PreinternSymbol(string name, string pkgName)
    {
        if (Package.FindPackage(pkgName) is null) return;
        SymInPkg(name, pkgName);
    }

    // Valid for one Package.MappingEpoch: a name the package has since stopped
    // mapping to the cached symbol (a SHADOWING-IMPORT swapping it for another
    // package's symbol, say) must be looked up again, or fasl code that first
    // runs after the swap gets the symbol the package no longer has.
    // Package name -> symbol name -> entry, with reference types throughout: a
    // framework generic over a value tuple is not precompiled in a ReadyToRun image.
    private sealed class SymCacheEntry
    {
        public readonly Symbol Sym;
        public readonly int Epoch;
        public SymCacheEntry(Symbol sym, int epoch) { Sym = sym; Epoch = epoch; }
    }
    private static System.Collections.Concurrent.ConcurrentDictionary<string, System.Collections.Concurrent.ConcurrentDictionary<string, SymCacheEntry>>? _lz__symInPkgCache;
    private static System.Collections.Concurrent.ConcurrentDictionary<string, System.Collections.Concurrent.ConcurrentDictionary<string, SymCacheEntry>> _symInPkgCache => System.Threading.Volatile.Read(ref _lz__symInPkgCache) ?? System.Threading.Interlocked.CompareExchange(ref _lz__symInPkgCache, new(), null) ?? _lz__symInPkgCache!;

    private static void CacheSymInPkg(string name, string pkgName, Symbol sym, int epoch)
    {
        var table = _symInPkgCache.GetOrAdd(pkgName, static _ => new());
        table[name] = new SymCacheEntry(sym, epoch);
    }

    // Not inlined: emitted code calls this per DEFUN registration, and inlining its
    // body into every one-shot toplevel method made each JIT take ~2 ms.
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
    public static Symbol SymInPkg(string name, string pkgName)
    {
        int epoch = Package.MappingEpoch;
        if (_symInPkgCache.TryGetValue(pkgName, out var byName) && byName.TryGetValue(name, out var cached) && cached.Epoch == epoch) return cached.Sym;
        var pkg = Package.FindPackagePhysical(pkgName);
        if (pkg != null)
        {
            var (sym, status) = pkg.FindSymbol(name);
            if (status != SymbolStatus.None) { CacheSymInPkg(name, pkgName, sym, epoch); return sym; }
            var (newSym, _) = pkg.Intern(name);
            // No cross-package Function copy here: interning PKG::NAME must not
            // give the fresh symbol another package's function. Unqualified
            // function-call sites bridge at the call site instead (SymFn, via
            // :load-sym-fn), and (funcall 'sym) bridges in CoerceToFunction, so
            // the DOTCL-THREAD -> DOTCL-INTERNAL helper case still resolves.
            // Copying grafted e.g. ASDF/FOOTER::EMPTYP onto a user package's
            // freshly interned EMPTYP, making DEFGENERIC see a bogus ordinary
            // function (and any funcall of that symbol reach the wrong one).
            CacheSymInPkg(name, pkgName, newSym, epoch);
            return newSym;
        }
        // Fallback to CL: package doesn't exist yet
        return Sym(name);
    }

    public static Symbol Keyword(string name)
    {
        var (sym, isNew) = KeywordPkg.Intern(name);
        if (isNew)
        {
            KeywordPkg.Export(sym);
            sym.Value = sym; // keywords are self-evaluating
        }
        return sym;
    }

    /// <summary>The C3 linearization of CLS with direct superclasses SUPERS (each already linearized),
    /// or null when the superclass orders cannot be merged.</summary>
    private static LispClass[]? C3Linearization(LispClass cls, LispClass[] supers)
    {
        var lists = new List<List<LispClass>>();
        foreach (var s in supers) lists.Add(new List<LispClass>(s.ClassPrecedenceList));
        lists.Add(new List<LispClass>(supers));
        var result = new List<LispClass> { cls };
        while (true)
        {
            lists.RemoveAll(l => l.Count == 0);
            if (lists.Count == 0) return result.ToArray();
            LispClass? next = null;
            foreach (var l in lists)
            {
                var cand = l[0];
                bool inTail = false;
                foreach (var m in lists)
                    if (m.IndexOf(cand) > 0) { inTail = true; break; }
                if (!inTail) { next = cand; break; }
            }
            if (next == null) return null;
            result.Add(next);
            foreach (var l in lists) if (l[0] == next) l.RemoveAt(0);
        }
    }

    private static void InitializeBuiltinClasses()
    {
        // Create T class (root of hierarchy)
        var tClass = new LispClass(Sym("T"), Array.Empty<SlotDefinition>(), Array.Empty<LispClass>());
        tClass.ClassPrecedenceList = new[] { tClass };
        tClass.EffectiveSlots = Array.Empty<SlotDefinition>();
        tClass.IsBuiltIn = true;
        Runtime.RegisterClass(tClass);

        // Create STANDARD-OBJECT class (default superclass for user classes)
        var stdObj = new LispClass(Sym("STANDARD-OBJECT"), Array.Empty<SlotDefinition>(), new[] { tClass });
        stdObj.ClassPrecedenceList = new[] { stdObj, tClass };
        stdObj.EffectiveSlots = Array.Empty<SlotDefinition>();
        stdObj.IsBuiltIn = false;  // standard-object is the base of user classes
        Runtime.RegisterClass(stdObj);

        // Helper to create and register a class with given supers
        // Uses "keep-last-occurrence" deduplication to produce correct CPL for multiple inheritance
        LispClass MakeClass(string name, params LispClass[] supers)
        {
            var cls = new LispClass(Sym(name), Array.Empty<SlotDefinition>(), supers);
            var rawCpl = new List<LispClass> { cls };
            foreach (var s in supers) rawCpl.AddRange(s.ClassPrecedenceList);
            // Deduplicate keeping last occurrence (ensures T is last, no gaps)
            var seen = new HashSet<LispClass>(ReferenceEqualityComparer.Instance);
            var cpl = new List<LispClass>();
            for (int i = rawCpl.Count - 1; i >= 0; i--)
                if (seen.Add(rawCpl[i])) cpl.Insert(0, rawCpl[i]);
            cls.ClassPrecedenceList = C3Linearization(cls, supers) ?? cpl.ToArray();
            // Inherit effective slots from superclasses
            var inheritedSlots = new List<SlotDefinition>();
            var seenSlotNames = new HashSet<string>();
            foreach (var s in supers)
            {
                if (s.EffectiveSlots != null)
                    foreach (var es in s.EffectiveSlots)
                        if (seenSlotNames.Add(es.Name.Name))
                            inheritedSlots.Add(es);
            }
            cls.EffectiveSlots = inheritedSlots.ToArray();
            for (int i = 0; i < cls.EffectiveSlots.Length; i++)
                cls.SlotIndex[cls.EffectiveSlots[i].Name.Name] = i;
            cls.IsBuiltIn = true;
            Runtime.RegisterClass(cls);
            return cls;
        }

        // Helper to create a class with slots (initarg = lowercased slot name)
        LispClass MakeClassWithSlots(string name, LispClass super, params string[] slotNames)
        {
            var slots = slotNames.Select(sn =>
                new SlotDefinition(Sym(sn), new[] { Sym(sn) })).ToArray();
            var cls = new LispClass(Sym(name), slots, new[] { super });
            var cpl = new List<LispClass> { cls };
            cpl.AddRange(super.ClassPrecedenceList);
            cls.ClassPrecedenceList = cpl.ToArray();
            // Effective slots: own slots + inherited from parent
            var allSlots = new List<SlotDefinition>(slots);
            if (super.EffectiveSlots != null)
            {
                var ownNames = new HashSet<string>(slots.Select(s => s.Name.Name));
                foreach (var es in super.EffectiveSlots)
                    if (!ownNames.Contains(es.Name.Name))
                        allSlots.Add(es);
            }
            cls.EffectiveSlots = allSlots.ToArray();
            for (int i = 0; i < cls.EffectiveSlots.Length; i++)
                cls.SlotIndex[cls.EffectiveSlots[i].Name.Name] = i;
            Runtime.RegisterClass(cls);
            return cls;
        }

        // Helper for condition classes (not built-in, subclassable via DEFCLASS/DEFINE-CONDITION)
        LispClass MakeCondClass(string name, params LispClass[] supers)
        {
            var cls = MakeClass(name, supers);
            cls.IsBuiltIn = false;
            return cls;
        }

        LispClass MakeCondClassWithSlots(string name, LispClass super, params string[] slotNames)
        {
            var cls = MakeClassWithSlots(name, super, slotNames);
            cls.IsBuiltIn = false;
            return cls;
        }

        // Standard condition hierarchy
        var condition = MakeCondClass("CONDITION", stdObj);
        var seriousCondition = MakeCondClass("SERIOUS-CONDITION", condition);
        var error = MakeCondClass("ERROR", seriousCondition);
        var typeError = MakeCondClassWithSlots("TYPE-ERROR", error, "DATUM", "EXPECTED-TYPE");
        var cellError = MakeCondClassWithSlots("CELL-ERROR", error, "NAME");
        MakeCondClass("UNBOUND-VARIABLE", cellError);
        MakeCondClass("UNDEFINED-FUNCTION", cellError);
        var packageError = MakeCondClassWithSlots("PACKAGE-ERROR", error, "PACKAGE");
        var arithmeticError = MakeCondClassWithSlots("ARITHMETIC-ERROR", error, "OPERATION", "OPERANDS");
        MakeCondClass("DIVISION-BY-ZERO", arithmeticError);
        MakeCondClass("CONTROL-ERROR", error);
        MakeCondClass("PROGRAM-ERROR", error);
        MakeCondClass("FORMAT-ERROR", error);
        MakeCondClassWithSlots("FILE-ERROR", error, "PATHNAME");
        var streamError = MakeCondClassWithSlots("STREAM-ERROR", error, "STREAM");
        MakeCondClass("END-OF-FILE", streamError);
        var parseError = MakeCondClass("PARSE-ERROR", error);
        var warning = MakeCondClass("WARNING", condition);
        var simpleCondition = MakeCondClassWithSlots("SIMPLE-CONDITION", condition, "FORMAT-CONTROL", "FORMAT-ARGUMENTS");
        MakeCondClass("STYLE-WARNING", warning);
        MakeCondClass("STORAGE-CONDITION", seriousCondition);
        var iiCls = MakeCondClass("INTERACTIVE-INTERRUPT", seriousCondition); // Ctrl-C interrupt (SBCL-like)
        // Import into CL-USER so (interactive-interrupt) is accessible without CL: prefix,
        // but keep NOT-exported from CL to avoid failing NO-EXTRA-SYMBOLS ANSI test.
        CLUser.Import(iiCls.Name);
        // The same condition by a public name: library code that waits for Ctrl-C
        // (a user-abort condition inheriting the implementation's interrupt condition)
        // names DOTCL:INTERACTIVE-INTERRUPT where it names SB-SYS:INTERACTIVE-INTERRUPT on SBCL.
        DotclPkg.Import(iiCls.Name);
        DotclPkg.Export(iiCls.Name);
        // Multiple-inheritance condition classes (CL standard hierarchy)
        MakeCondClass("SIMPLE-ERROR", simpleCondition, error);       // [SIMPLE-ERROR, SIMPLE-CONDITION, ERROR, ...]
        MakeCondClass("SIMPLE-WARNING", simpleCondition, warning);   // [SIMPLE-WARNING, SIMPLE-CONDITION, WARNING, ...]
        MakeCondClass("SIMPLE-TYPE-ERROR", simpleCondition, typeError); // [SIMPLE-TYPE-ERROR, SIMPLE-CONDITION, TYPE-ERROR, ...]
        var readerError = MakeCondClass("READER-ERROR", parseError, streamError);      // [READER-ERROR, PARSE-ERROR, STREAM-ERROR, ...]
        // A package named in a token that does not exist: both a READER-ERROR and a PACKAGE-ERROR.
        MakeCondClass("READER-PACKAGE-ERROR", readerError, packageError);

        // Built-in type classes (for defmethod specializers like (function function))
        var function_ = MakeClass("FUNCTION", tClass);
        var symbol_ = MakeClass("SYMBOL", tClass);
        var sequence = MakeClass("SEQUENCE", tClass);
        var list_ = MakeClass("LIST", sequence);
        MakeClass("CONS", list_);   // CONS CPL: [CONS, LIST, SEQUENCE, T]
        MakeClass("NULL", symbol_, list_);  // NULL CPL: [NULL, SYMBOL, LIST, SEQUENCE, T]
        var number = MakeClass("NUMBER", tClass);
        var real_ = MakeClass("REAL", number);
        var rational = MakeClass("RATIONAL", real_);
        var integer_ = MakeClass("INTEGER", rational);
        MakeClass("FIXNUM", integer_);
        MakeClass("BIGNUM", integer_);
        MakeClass("RATIO", rational);
        var float_ = MakeClass("FLOAT", real_);
        MakeClass("SHORT-FLOAT", float_);
        MakeClass("SINGLE-FLOAT", float_);
        MakeClass("DOUBLE-FLOAT", float_);
        MakeClass("LONG-FLOAT", float_);
        MakeClass("COMPLEX", number);
        MakeClass("CHARACTER", tClass);
        var array_ = MakeClass("ARRAY", tClass);    // ARRAY CPL: [ARRAY, T]
        var simpleArray = MakeClass("SIMPLE-ARRAY", array_);  // SIMPLE-ARRAY subset-of ARRAY
        var vector_ = MakeClass("VECTOR", array_, sequence);  // VECTOR CPL: [VECTOR, ARRAY, SEQUENCE, T]
        MakeClass("SIMPLE-VECTOR", vector_, simpleArray);
        var string_ = MakeClass("STRING", vector_);    // STRING CPL: [STRING, VECTOR, ARRAY, SEQUENCE, T]
        var simpleString = MakeClass("SIMPLE-STRING", string_, simpleArray);
        // A string made with element type BASE-CHAR (MAKE-ARRAY, a BASE-CHAR string
        // output stream) is an instance of these, so methods can specialize on them.
        var baseString = MakeClass("BASE-STRING", string_);
        MakeClass("SIMPLE-BASE-STRING", baseString, simpleString);
        MakeClass("HASH-TABLE", tClass);
        var stream_ = MakeClass("STREAM", stdObj);
        stream_.IsBuiltIn = false; // Allow subclassing for Gray Streams (de-facto standard)
        var pathname_ = MakeClass("PATHNAME", tClass);
        MakeClass("RANDOM-STATE", tClass);
        MakeClass("READTABLE", tClass);
        MakeClass("RESTART", tClass);
        MakeCondClassWithSlots("PRINT-NOT-READABLE", error, "OBJECT");
        MakeCondClassWithSlots("UNBOUND-SLOT", cellError, "INSTANCE");
        MakeCondClass("FLOATING-POINT-INEXACT", arithmeticError);
        MakeCondClass("FLOATING-POINT-INVALID-OPERATION", arithmeticError);
        MakeCondClass("FLOATING-POINT-UNDERFLOW", arithmeticError);
        MakeCondClass("FLOATING-POINT-OVERFLOW", arithmeticError);

        // Additional standard CL classes needed for find-class (ANSI tests)
        var bitVector = MakeClass("BIT-VECTOR", vector_);
        MakeClass("SIMPLE-BIT-VECTOR", bitVector, simpleArray);
        var stream_class = stream_;  // alias for readability
        MakeClass("BROADCAST-STREAM", stream_class);
        MakeClass("CONCATENATED-STREAM", stream_class);
        MakeClass("ECHO-STREAM", stream_class);
        MakeClass("FILE-STREAM", stream_class);
        MakeClass("STRING-STREAM", stream_class);
        MakeClass("SYNONYM-STREAM", stream_class);
        MakeClass("TWO-WAY-STREAM", stream_class);
        MakeClass("LOGICAL-PATHNAME", pathname_);
        // MOP metaobject hierarchy (AMOP 5.3): SPECIALIZER under METAOBJECT, CLASS under SPECIALIZER,
        // GENERIC-FUNCTION under METAOBJECT and FUNCALLABLE-STANDARD-OBJECT, METHOD and SLOT-DEFINITION
        // under METAOBJECT. Made before the classes that inherit from them.
        var metaobject = MakeClass("METAOBJECT", stdObj);
        metaobject.IsBuiltIn = false;
        var specializer = MakeClass("SPECIALIZER", metaobject);
        specializer.IsBuiltIn = false;
        // FUNCALLABLE-STANDARD-OBJECT: funcallable instances; base of GFs. FUNCTION comes before
        // STANDARD-OBJECT, the order GENERIC-FUNCTION uses and the order SBCL has: a class inheriting
        // from both must have a consistent linearisation (cl-data-structures writes its operation
        // classes that way).
        var funcallableStdObj = MakeClass("FUNCALLABLE-STANDARD-OBJECT", function_, stdObj);
        funcallableStdObj.IsBuiltIn = false;
        // GENERIC-FUNCTION inherits from both FUNCTION and STANDARD-OBJECT per CLHS
        // (funcallable standard objects are standard-objects)
        var genericFunction = MakeClass("GENERIC-FUNCTION", metaobject, funcallableStdObj);
        genericFunction.IsBuiltIn = false;
        var standardGenericFunction = MakeClass("STANDARD-GENERIC-FUNCTION", genericFunction);
        standardGenericFunction.IsBuiltIn = false;
        var class_ = MakeClass("CLASS", specializer);
        class_.IsBuiltIn = false;
        var builtInClass = MakeClass("BUILT-IN-CLASS", class_);
        builtInClass.IsBuiltIn = false;  // BUILT-IN-CLASS is a metaclass, not a built-in type
        var standardClass = MakeClass("STANDARD-CLASS", class_);
        standardClass.IsBuiltIn = false;
        var structureClass = MakeClass("STRUCTURE-CLASS", class_);
        structureClass.IsBuiltIn = false;  // STRUCTURE-CLASS is a metaclass, not a built-in type
        var method_ = MakeClass("METHOD", metaobject);
        method_.IsBuiltIn = false;
        var standardMethod = MakeClass("STANDARD-METHOD", method_);
        standardMethod.IsBuiltIn = false;
        var standardAccessorMethod = MakeClass("STANDARD-ACCESSOR-METHOD", standardMethod);
        standardAccessorMethod.IsBuiltIn = false;
        var standardReaderMethod = MakeClass("STANDARD-READER-METHOD", standardAccessorMethod);
        standardReaderMethod.IsBuiltIn = false;
        var standardWriterMethod = MakeClass("STANDARD-WRITER-METHOD", standardAccessorMethod);
        standardWriterMethod.IsBuiltIn = false;
        var methodCombination = MakeClass("METHOD-COMBINATION", metaobject);
        methodCombination.IsBuiltIn = false;
        MakeClass("PACKAGE", tClass);
        var structureObject = MakeClass("STRUCTURE-OBJECT", tClass);
        structureObject.IsStructureClass = true;

        // MOP: slot definition classes (AMOP hierarchy)
        var slotDefinition = MakeClass("SLOT-DEFINITION", metaobject);
        slotDefinition.IsBuiltIn = false;  // allow Lisp code to subclass
        var standardSlotDefinition = MakeClass("STANDARD-SLOT-DEFINITION", slotDefinition);
        standardSlotDefinition.IsBuiltIn = false;
        var directSlotDefinition = MakeClass("DIRECT-SLOT-DEFINITION", slotDefinition);
        directSlotDefinition.IsBuiltIn = false;
        var effectiveSlotDefinition = MakeClass("EFFECTIVE-SLOT-DEFINITION", slotDefinition);
        effectiveSlotDefinition.IsBuiltIn = false;
        var stdDirectSlot = MakeClass("STANDARD-DIRECT-SLOT-DEFINITION", standardSlotDefinition, directSlotDefinition);
        stdDirectSlot.IsBuiltIn = false;
        var stdEffectiveSlot = MakeClass("STANDARD-EFFECTIVE-SLOT-DEFINITION", standardSlotDefinition, effectiveSlotDefinition);
        stdEffectiveSlot.IsBuiltIn = false;
        // MOP: specializer hierarchy
        var eqlSpecializer = MakeClass("EQL-SPECIALIZER", specializer);
        eqlSpecializer.IsBuiltIn = false;

        // MOP: AMOP-required classes not yet in the hierarchy
        // METAOBJECT: base class for all metaobjects (classes, GFs, methods, slot defs)
        // FUNCALLABLE-STANDARD-OBJECT: funcallable instances; base of GFs.
        //
        // FUNCTION before STANDARD-OBJECT, which is the order GENERIC-FUNCTION
        // above uses and the order SBCL has
        // ((funcallable-standard-object function standard-object ... t)). It
        // was the other way round here, so the two built-in classes ordered the
        // same pair differently -- and a class inheriting from both (a generic
        // function class with a FUNCALLABLE-STANDARD-CLASS mixin, which is how
        // cl-data-structures writes its operation classes) had no consistent
        // linearisation at all: "inconsistent precedence graph" from a
        // hierarchy that is perfectly consistent on its own.
        // FORWARD-REFERENCED-CLASS: placeholder for not-yet-defined classes
        var forwardRefClass = MakeClass("FORWARD-REFERENCED-CLASS", class_);
        forwardRefClass.IsBuiltIn = false;
        // FUNCALLABLE-STANDARD-CLASS: metaclass for funcallable standard classes
        var funcallableStdClass = MakeClass("FUNCALLABLE-STANDARD-CLASS", standardClass);
        funcallableStdClass.IsBuiltIn = false;

        // ===== Environment functions =====
        // LISP-IMPLEMENTATION-*, SOFTWARE-*, MACHINE-*, *-SITE-NAME, APROPOS,
        // APROPOS-LIST, DESCRIBE and ROOM are registered by
        // Runtime.RegisterMiscBuiltins, which runs later in this method and
        // therefore owns them. They used to be registered here as well, where
        // editing them had no effect.
        // DOTCL:GC: collect up to :GEN, or everything with :FULL, then drain the
        // finalizer thunks the collection enqueued on this normal thread.
        {
            var gcFn = new LispFunction(args => {
                bool full = args.Length == 0;
                int generation = 0;
                for (int i = 0; i + 1 < args.Length; i += 2)
                {
                    if (args[i] is not Symbol key) continue;
                    if (key.Name == "FULL") full = args[i + 1] is not Nil;
                    else if (key.Name == "GEN")
                    {
                        if (args[i + 1] is not Fixnum g)
                            throw new LispErrorException(new LispTypeError(
                                "DOTCL:GC: :GEN is not an integer", args[i + 1]));
                        generation = g.Value < 0 ? 0 : g.Value > 2 ? 2 : (int)g.Value;
                    }
                }
                if (full) generation = 2;
                var mode = generation == 2 ? Compat.AggressiveGCMode : GCCollectionMode.Forced;
                GC.Collect(generation, mode, true, true);
                if (full)
                {
                    GC.WaitForPendingFinalizers();
                    GC.Collect(generation, mode, true, true);
                }
                Runtime.RunFinalizers();
                return Nil.Instance;
            }, "DOTCL:GC", -1).WithKeyArgs(0, 0, false, "FULL", "GEN");
            var gcSym = SymInPkg("GC", "DOTCL");
            gcSym.Function = gcFn;
            DotclPkg.Export(gcSym);
            Emitter.CilAssembler.RegisterFunction("DOTCL:GC", gcFn);
        }
        // Finalizers: dotcl:finalize / cancel-finalization / run-finalizers.
        // The .NET finalizer enqueues thunks; these run them on a normal thread.
        {
            var finFn = new LispFunction(a => {
                if (a.Length != 2)
                    throw new LispErrorException(new LispProgramError("FINALIZE: requires 2 arguments (object function)"));
                return Runtime.Finalize(a[0], a[1]);
            }, "DOTCL:FINALIZE");
            var cancelFn = new LispFunction(a => {
                if (a.Length != 1)
                    throw new LispErrorException(new LispProgramError("CANCEL-FINALIZATION: requires 1 argument"));
                return Runtime.CancelFinalization(a[0]);
            }, "DOTCL:CANCEL-FINALIZATION");
            var runFn = new LispFunction(_ => Fixnum.Make(Runtime.RunFinalizers()), "DOTCL:RUN-FINALIZERS", -1).WithArgCount(0, 0);
            foreach (var (nm, fn) in new[] { ("FINALIZE", finFn), ("CANCEL-FINALIZATION", cancelFn), ("RUN-FINALIZERS", runFn) })
            {
                var (sym, _) = DotclPkg.Intern(nm);
                DotclPkg.Export(sym);
                sym.Function = fn;
                Emitter.CilAssembler.RegisterFunction("DOTCL:" + nm, fn);
            }
        }
        // RUN-WITH-TIMEOUT: (run-with-timeout seconds thunk): run THUNK with per-stem timeout
        // If THUNK does not complete within SECONDS, throws a Lisp error and moves on.
        // The background thread is a daemon thread and will be collected when the process exits.
        {
            var rwtFn = new LispFunction(args => {
                if (args.Length < 2)
                    throw new LispErrorException(new LispProgramError("RUN-WITH-TIMEOUT: requires 2 args"));
                int timeoutMs = (int)(((Fixnum)args[0]).Value * 1000);
                var thunk = args[1];
                Exception? taskEx = null;
                LispObject? taskResult = null;
                var done = new System.Threading.ManualResetEventSlim(false);
                var t = new System.Threading.Thread(() => {
                    try { taskResult = Runtime.Funcall(thunk); }
                    catch (Exception e) { taskEx = e; }
                    finally { done.Set(); }
                }, Runtime.LispThreadStackSize);
                t.IsBackground = true;
                t.Start();
                if (!done.Wait(timeoutMs))
                    throw new LispErrorException(new LispProgramError($"RUN-WITH-TIMEOUT: timed out after {((Fixnum)args[0]).Value}s"));
                if (taskEx != null)
                    System.Runtime.ExceptionServices.ExceptionDispatchInfo.Capture(taskEx).Throw();
                return taskResult!;
            }, "RUN-WITH-TIMEOUT", 2);
            Startup.Sym("RUN-WITH-TIMEOUT")!.Function = rwtFn;
            Emitter.CilAssembler.RegisterFunction("RUN-WITH-TIMEOUT", rwtFn);
        }
        // DISASSEMBLE is registered by Runtime.RegisterMiscBuiltins (see above).
        {
            var jitDasmFn = new LispFunction(Runtime.JitDisassemble, "DOTCL:JIT-DISASSEMBLE", -1);
            RegisterDotcl("JIT-DISASSEMBLE", jitDasmFn);
            Emitter.CilAssembler.RegisterFunction("DOTCL:JIT-DISASSEMBLE", jitDasmFn);
        }
        {
            // Where `dotcl clean` looks, and what it would pick there. Internal:
            // the cleaning itself is a CLI subcommand, and these exist so the
            // regression suite can check the location against uiop's own answer
            // and run the selection rule over a directory it builds itself.
            // The generation of the running compiler (the stamp every fasl it writes
            // carries), or NIL. Internal: a library package records it beside the
            // fasls it ships, and the consumer uses them only when it matches.
            var coreGenFn = new LispFunction(args =>
                CoreGeneration() is string g ? new LispString(g) : (LispObject)Nil.Instance,
                "DOTCL::%CORE-GENERATION", 0);
            RegisterDotclInternal("%CORE-GENERATION", coreGenFn);
            Emitter.CilAssembler.RegisterFunction("DOTCL::%CORE-GENERATION", coreGenFn);
            var noteGenFn = new LispFunction(Runtime.NoteFaslGeneration, "DOTCL::%NOTE-FASL-GENERATION", 1);
            RegisterDotclInternal("%NOTE-FASL-GENERATION", noteGenFn);
            Emitter.CilAssembler.RegisterFunction("DOTCL::%NOTE-FASL-GENERATION", noteGenFn);
            var fcRootFn = new LispFunction(FaslCache.FaslCacheRoot, "DOTCL::%FASL-CACHE-ROOT", 0);
            RegisterDotclInternal("%FASL-CACHE-ROOT", fcRootFn);
            Emitter.CilAssembler.RegisterFunction("DOTCL::%FASL-CACHE-ROOT", fcRootFn);
            var fcEntriesFn = new LispFunction(FaslCache.FaslCacheEntries, "DOTCL::%FASL-CACHE-ENTRIES", -1);
            RegisterDotclInternal("%FASL-CACHE-ENTRIES", fcEntriesFn);
            Emitter.CilAssembler.RegisterFunction("DOTCL::%FASL-CACHE-ENTRIES", fcEntriesFn);
        }
        {
            // Where the multi-core JIT profile is written, and how its name is
            // built. Internal: writing it is the startup path's business, and
            // these exist so the regression suite can check that the profile
            // stays out of the install directory and that two executables
            // never end up sharing one.
            var jpPathFn = new LispFunction(JitProfile.JitProfilePath, "DOTCL::%JIT-PROFILE-PATH", 0);
            RegisterDotclInternal("%JIT-PROFILE-PATH", jpPathFn);
            Emitter.CilAssembler.RegisterFunction("DOTCL::%JIT-PROFILE-PATH", jpPathFn);
            var jpNameFn = new LispFunction(JitProfile.JitProfileNameFor, "DOTCL::%JIT-PROFILE-NAME-FOR", 2);
            RegisterDotclInternal("%JIT-PROFILE-NAME-FOR", jpNameFn);
            Emitter.CilAssembler.RegisterFunction("DOTCL::%JIT-PROFILE-NAME-FOR", jpNameFn);
            var jpEntriesFn = new LispFunction(JitProfile.JitProfileEntries, "DOTCL::%JIT-PROFILE-ENTRIES", -1);
            RegisterDotclInternal("%JIT-PROFILE-ENTRIES", jpEntriesFn);
            Emitter.CilAssembler.RegisterFunction("DOTCL::%JIT-PROFILE-ENTRIES", jpEntriesFn);
        }
        {
            // Name omitted on purpose: a named fn would push its own frame onto
            // the call stack and appear in its own backtrace output.
            var btFn = new LispFunction(Runtime.Backtrace).WithArgCount(0, 0);
            RegisterDotcl("BACKTRACE", btFn);
            Emitter.CilAssembler.RegisterFunction("DOTCL:BACKTRACE", btFn);
            var btaFn = new LispFunction(Runtime.BacktraceWithArgs).WithArgCount(0, 0);
            RegisterDotcl("BACKTRACE-WITH-ARGS", btaFn);
            Emitter.CilAssembler.RegisterFunction("DOTCL:BACKTRACE-WITH-ARGS", btaFn);
            // Nameless for the same reason as BACKTRACE: a frame of its own would
            // shift every index the caller asks about by one.
            var flFn = new LispFunction(Runtime.FrameLocals).WithArgCount(0, 1);
            RegisterDotcl("FRAME-LOCALS", flFn);
            Emitter.CilAssembler.RegisterFunction("DOTCL:FRAME-LOCALS", flFn);
            var fsFn = new LispFunction(Runtime.FrameSpecials).WithArgCount(0, 1);
            RegisterDotcl("FRAME-SPECIALS", fsFn);
            Emitter.CilAssembler.RegisterFunction("DOTCL:FRAME-SPECIALS", fsFn);
            var pflFn = new LispFunction(Runtime.PrintFrameLocals).WithArgCount(0, 2);
            RegisterDotcl("PRINT-FRAME-LOCALS", pflFn);
            Emitter.CilAssembler.RegisterFunction("DOTCL:PRINT-FRAME-LOCALS", pflFn);
            // Frame-locals mode flag. The compiled compiler reads it through a
            // bare-name (:load-sym), which Startup.Sym resolves in DOTCL-INTERNAL;
            // import THAT symbol into DOTCL and export it so user code setting or
            // LET-binding DOTCL:*EMIT-FRAME-LOCALS* means the same variable the
            // compiler reads (the symbol-identity gotcha: interning the name
            // separately in DOTCL would give a different symbol the compiler never
            // sees).
            var eflSym = Startup.Sym("*EMIT-FRAME-LOCALS*");
            DotclPkg.Import(eflSym);
            DotclPkg.Export(eflSym);
            var efpSym = Startup.Sym("*EMIT-FORM-PREFIX*");
            DotclPkg.Import(efpSym);
            DotclPkg.Export(efpSym);
            var bosHookSym = Startup.Sym("*BREAK-ON-SIGNALS-HOOK*");
            DotclPkg.Import(bosHookSym);
            DotclPkg.Export(bosHookSym);
            if (bosHookSym.Value == null) bosHookSym.Value = Nil.Instance;
            var pbtFn = new LispFunction(Runtime.PrintBacktrace).WithArgCount(0, 1);
            RegisterDotcl("PRINT-BACKTRACE", pbtFn);
            Emitter.CilAssembler.RegisterFunction("DOTCL:PRINT-BACKTRACE", pbtFn);
            var fslFn = new LispFunction(Runtime.FunctionSourceLocation, "DOTCL:FUNCTION-SOURCE-LOCATION", -1).WithArgCount(1, 1);
            RegisterDotcl("FUNCTION-SOURCE-LOCATION", fslFn);
            Emitter.CilAssembler.RegisterFunction("DOTCL:FUNCTION-SOURCE-LOCATION", fslFn);
            var rsrFn = new LispFunction(Runtime.RegisterSourceRoot, "DOTCL:REGISTER-SOURCE-ROOT", -1).WithArgCount(2, 2);
            RegisterDotcl("REGISTER-SOURCE-ROOT", rsrFn);
            Emitter.CilAssembler.RegisterFunction("DOTCL:REGISTER-SOURCE-ROOT", rsrFn);
            var dssFn = new LispFunction(Runtime.DefinitionSources, "DOTCL:DEFINITION-SOURCES", -1).WithArgCount(1, 1);
            RegisterDotcl("DEFINITION-SOURCES", dssFn);
            Emitter.CilAssembler.RegisterFunction("DOTCL:DEFINITION-SOURCES", dssFn);
            var dsFn = new LispFunction(Runtime.DefinitionSource, "DOTCL:DEFINITION-SOURCE", -1).WithArgCount(1, 1);
            RegisterDotcl("DEFINITION-SOURCE", dsFn);
            Emitter.CilAssembler.RegisterFunction("DOTCL:DEFINITION-SOURCE", dsFn);
            RegisterDotclInternal("%NOTE-DEFINITION",
                new LispFunction(Runtime.NoteDefinition, "DOTCL::%NOTE-DEFINITION", -1));
            var rdsFn = new LispFunction(Runtime.RecordDefinitionSourcesForm, "DOTCL:RECORD-DEFINITION-SOURCES", -1).WithArgCount(3, 3);
            RegisterDotcl("RECORD-DEFINITION-SOURCES", rdsFn);
            Emitter.CilAssembler.RegisterFunction("DOTCL:RECORD-DEFINITION-SOURCES", rdsFn);
            var ccsFn = new LispFunction(Runtime.CompilerConditionSource, "DOTCL:COMPILER-CONDITION-SOURCE", -1).WithArgCount(0, 1);
            RegisterDotcl("COMPILER-CONDITION-SOURCE", ccsFn);
            Emitter.CilAssembler.RegisterFunction("DOTCL:COMPILER-CONDITION-SOURCE", ccsFn);
            var cctxSym = DotclPkg.Intern("*COMPILER-CONTEXT*").Item1;
            DotclPkg.Export(cctxSym);
            cctxSym.IsSpecial = true;
            if (cctxSym.Value == null) cctxSym.Value = Nil.Instance;
            // The text the debugger's :source and :frame print about a frame's
            // source, for the tests (the debugger itself needs a terminal).
            RegisterDotclInternal("%DEBUGGER-SOURCE-LINES",
                new LispFunction(Debugger.SourceLinesForLisp, "DOTCL::%DEBUGGER-SOURCE-LINES", -1));
        }
        {
            // Weak pointers: real GC weakness via System.WeakReference.
            // Exposed in the DOTCL package; trivial-garbage's make-weak-pointer /
            // weak-pointer-value / weak-pointer-p delegate to these.
            static LispObject Arg1(LispObject[] a, string who)
            {
                if (a.Length != 1)
                    throw new LispErrorException(new LispProgramError($"{who}: wrong number of arguments: {a.Length} (expected 1)"));
                return a[0];
            }
            void RegWp(string name, Func<LispObject[], LispObject> fn)
            {
                var f = new LispFunction(fn, "DOTCL:" + name);
                RegisterDotcl(name, f);
                Emitter.CilAssembler.RegisterFunction("DOTCL:" + name, f);
            }
            RegWp("MAKE-WEAK-POINTER", a => new LispWeakPointer(Arg1(a, "MAKE-WEAK-POINTER")));
            RegWp("WEAK-POINTER-VALUE", a => Arg1(a, "WEAK-POINTER-VALUE") is LispWeakPointer wp
                ? wp.Value
                : throw new LispErrorException(new LispTypeError("WEAK-POINTER-VALUE: not a weak-pointer", a[0])));
            RegWp("WEAK-POINTER-P", a => Arg1(a, "WEAK-POINTER-P") is LispWeakPointer ? T.Instance : (LispObject)Nil.Instance);
        }
        // %TRACE, %UNTRACE, ED, DRIBBLE and INSPECT are registered by
        // Runtime.RegisterMiscBuiltins (see above).
        // DOCUMENTATION and (SETF DOCUMENTATION) are defined as generic functions
        // in cil-stdlib.lisp. Don't register as plain functions here to avoid
        // defgeneric validation errors.

        // PPRINT-*, COPY-PPRINT-DISPATCH, SET-PPRINT-DISPATCH, PPRINT-EXIT-IF-LIST-EXHAUSTED, PPRINT-POP: moved to Runtime.Printer.cs

        // SHARED-INITIALIZE, INITIALIZE-INSTANCE, REINITIALIZE-INSTANCE, DESCRIBE-OBJECT,
        // CHANGE-CLASS, MAKE-LOAD-FORM, FUNCTION-KEYWORDS, UPDATE-INSTANCE-FOR-REDEFINED-CLASS: moved to Runtime.CLOS.Builtins.cs

        RegisterDotclFunctions();
        Runtime.RegisterMiscBuiltins();
        Runtime.RegisterCoreBuiltins();
        Runtime.RegisterPackageBuiltins();
        Runtime.RegisterArithmeticBuiltins();
        Runtime.RegisterOverflowCheckedFunctions();
        Runtime.RegisterIOBuiltins();
        Runtime.RegisterCLOSBuiltins();
        // DOTCL-MOP package (AMOP introspection on top of dotcl CLOS).
        // MUST run AFTER RegisterCLOSBuiltins: that registers bare-name functions
        // (e.g. GENERIC-FUNCTION-NAME) via Sym() whose cross-package bridge would
        // otherwise find any existing DOTCL-MOP::GENERIC-FUNCTION-NAME with a
        // Function set and clobber it.
        Mop.Init();
        Cltl2.Init();
        Runtime.RegisterConditionsBuiltins();
        Runtime.RegisterPrinterBuiltins();
        Runtime.RegisterThreadBuiltins();
        Runtime.RegisterSequenceBuiltins();
        Runtime.RegisterCollectionBuiltins();
        Runtime.RegisterPredicateBuiltins();
        Runtime.RegisterPathnameBuiltins();
        GeneratedDocs.Register();
    }

    public static bool HasFeature(string name) => _features.Contains(name);

    /// <summary>Register a function in the DOTCL package (exported).</summary>
    private static LispObject StreamFd(LispObject s)
    {
        if (s is not LispStream { IsClosed: false }) return Nil.Instance;
        System.IO.Stream? under = s switch {
            LispFileStream fs => fs.InputReader is ByteTrackingReader r ? r.BaseStream
                : fs.OutputWriter is StreamWriter w ? w.BaseStream : null,
            LispBinaryStream bs => bs.BaseStream,
            _ => null };
        if (under is not FileStream f) return Nil.Instance;
        try { return Fixnum.Make((long)f.SafeFileHandle.DangerousGetHandle()); }
        catch (ObjectDisposedException) { return Nil.Instance; }
    }

    private static void RegisterDotcl(string name, LispFunction fn, string? doc = null)
    {
        var (sym, _) = DotclPkg.Intern(name);
        DotclPkg.Export(sym);
        sym.Function = fn;
        if (doc != null) _dotnetDocs.Add((sym, doc));
    }

    /// <summary>Register a function in the DOTCL package WITHOUT exporting.
    /// Used for internal helpers that contrib or dev tooling wraps.</summary>
    private static void RegisterDotclInternal(string name, LispFunction fn)
    {
        var (sym, _) = DotclPkg.Intern(name);
        sym.Function = fn;
    }

    /// <summary>Absolute path of the per-user init file dotcl loads at startup
    /// (unless --script). Single source of truth shared by Program's startup
    /// loader and the DOTCL:USER-INIT-FILE function, so tools that write to the
    /// init file (e.g. quicklisp's add-to-init-file) target the real location.
    /// Resolves to %APPDATA%\dotcl\init.lisp on Windows and to
    /// $XDG_CONFIG_HOME/dotcl/init.lisp (default ~/.config/dotcl/init.lisp) on
    /// Linux and macOS alike. The Unix side is computed here rather than taken
    /// from SpecialFolder.ApplicationData, which .NET maps to
    /// ~/Library/Application Support on macOS.</summary>
    public static string UserInitFilePath()
    {
        if (Compat.IsWindows())
        {
            var appData = Environment.GetFolderPath(Environment.SpecialFolder.ApplicationData);
            return System.IO.Path.Combine(appData, "dotcl", "init.lisp");
        }
        var home = Environment.GetEnvironmentVariable("HOME");
        if (string.IsNullOrEmpty(home))
            home = Environment.GetFolderPath(Environment.SpecialFolder.UserProfile);
        var xdg = Environment.GetEnvironmentVariable("XDG_CONFIG_HOME");
        // A relative XDG_CONFIG_HOME is invalid by the spec and ignored, as uiop does.
        var configHome = !string.IsNullOrEmpty(xdg) && System.IO.Path.IsPathRooted(xdg)
            ? xdg
            : System.IO.Path.Combine(home, ".config");
        var path = System.IO.Path.Combine(configHome, "dotcl", "init.lisp");
        if (Compat.IsMacOS() && !System.IO.File.Exists(path))
        {
            // Earlier builds used the .NET mapping above on macOS. An init file
            // left there keeps working until one is created at the XDG path.
            var legacy = System.IO.Path.Combine(home, "Library", "Application Support",
                                                "dotcl", "init.lisp");
            if (System.IO.File.Exists(legacy)) return legacy;
        }
        return path;
    }

    private static void RegisterDotclFunctions()
    {
        // dotcl:*save-sil*, when true, defun stores SIL on symbol plist as %SIL
        // dotcl:*compile-r2r* / dotcl:*load-r2r*, the ahead-of-time sibling of a
        // fasl (<fasl>.r2r-<rid>). Writing one costs a crossgen2 run per file and
        // ~4x the disk; reading one removes the JIT at load (Coalton: 33 s -> 11 s,
        // 490 MB -> 397 MB, for +9.5% compile time). Whether that trade is worth
        // taking depends on how the file is used, so it is a decision the image
        // makes, not a property of the build.
        //
        // Variables rather than environment: they can be bound around one
        // operation, changed after startup, and seen by ASDF at the moment it
        // compiles. The environment only picks the initial value, for a CI or make
        // invocation that has no Lisp to run first.
        var compileR2rSym = SymInPkg("*COMPILE-R2R*", "DOTCL");
        DotclPkg.Export(compileR2rSym);
        compileR2rSym.IsSpecial = true;
        compileR2rSym.Value = Environment.GetEnvironmentVariable("DOTCL_R2R_AFTER_COMPILE") == "1"
            ? T.Instance : (LispObject)Nil.Instance;

        var loadR2rSym = SymInPkg("*LOAD-R2R*", "DOTCL");
        DotclPkg.Export(loadR2rSym);
        loadR2rSym.IsSpecial = true;
        loadR2rSym.Value = Environment.GetEnvironmentVariable("DOTCL_NO_R2R_FASL") == "1"
            ? Nil.Instance : (LispObject)T.Instance;

        var saveSilSym = SymInPkg("*SAVE-SIL*", "DOTCL");
        DotclPkg.Export(saveSilSym);
        saveSilSym.IsSpecial = true;
        saveSilSym.Value = Nil.Instance;

        // dotcl:*evaluator-mode*: :compile (default) routes eval of compound
        // forms through the CIL compiler; :interpret routes them through the
        // emit-free tree-walk interpreter (%mini-eval). On a build without
        // Reflection.Emit (netstandard2.0) the interpreter is always used
        // regardless of this var. Lets the differential harness exercise the
        // whole suite through the interpreter on a normal (net10) build.
        var evalModeSym = SymInPkg("*EVALUATOR-MODE*", "DOTCL");
        DotclPkg.Export(evalModeSym);
        evalModeSym.IsSpecial = true;
        evalModeSym.Value = Keyword("COMPILE");

        // dotcl:user-init-file: absolute pathname of the init file dotcl loads
        // at startup. Returned absolute so callers (e.g. quicklisp's
        // add-to-init-file, which merges against the home dir) target the real
        // location on every platform.
        RegisterDotcl("USER-INIT-FILE",
            new LispFunction(args => LispPathname.FromString(UserInitFilePath())).WithArgCount(0, 0));

        // Pinned vectors: a specialized vector whose storage the GC does not move,
        // so foreign code can use its address (the static-vectors backend).
        RegisterDotcl("MAKE-PINNED-VECTOR", new LispFunction(Runtime.MakePinnedVector, "DOTCL:MAKE-PINNED-VECTOR", 2).WithKeyArgs(2, 2, false, "ALIGNMENT"));
        RegisterDotcl("PINNED-VECTOR-ADDRESS", new LispFunction(Runtime.PinnedVectorAddress, "DOTCL:PINNED-VECTOR-ADDRESS", 1));
        RegisterDotcl("PINNED-VECTOR-P", new LispFunction(Runtime.PinnedVectorP, "DOTCL:PINNED-VECTOR-P", 1));
        RegisterDotcl("UNPIN-VECTOR", new LispFunction(Runtime.UnpinVector, "DOTCL:UNPIN-VECTOR", 1));

        // dotcl:function-sil: get SIL stored on a function (returns NIL if none)
        RegisterDotcl("FUNCTION-SIL", new LispFunction(args => {
            if (args[0] is LispFunction f && f.Sil != null) return f.Sil;
            return Nil.Instance;
        }).WithArgCount(1, 1));

        // dotcl:getcwd: current working directory as a pathname (uiop:getcwd delegate)
        RegisterDotcl("GETCWD", new LispFunction(args => {
            return LispPathname.FromString(Directory.GetCurrentDirectory() + "/");
        }).WithArgCount(0, 0));

        // dotcl:chdir: set the process current directory, POSIX chdir(2) semantics
        // (backs uiop:chdir / uiop:with-current-directory). Returns the new cwd.
        RegisterDotcl("CHDIR", new LispFunction(args => {
            if (args.Length < 1)
                throw new LispErrorException(new LispProgramError("CHDIR: requires 1 argument"));
            string dir = args[0] switch
            {
                LispString s => s.Value,
                LispPathname p => p.ToNamestring(),
                _ => args[0].ToString() ?? ""
            };
            try { Directory.SetCurrentDirectory(dir); }
            catch (Exception e)
            {
                throw new LispErrorException(new LispError(
                    $"CHDIR: cannot change directory to {dir}: {e.Message}"));
            }
            return LispPathname.FromString(Directory.GetCurrentDirectory() + "/");
        }).WithArgCount(1, 1));

        // dotcl:charpos: the column an output stream is at, the number of
        // characters written since the last newline, or NIL when it is not known
        // (like sb-kernel:charpos on SBCL). The stream designator defaults to
        // *standard-output*; T means *terminal-io*.
        RegisterDotcl("CHARPOS", new LispFunction(args => {
            if (args.Length > 1)
                throw new LispErrorException(new LispProgramError("CHARPOS: too many arguments"));
            LispObject stream = args.Length > 0 ? args[0] : Nil.Instance;
            if (stream is Nil) stream = DynamicBindings.Get(Sym("*STANDARD-OUTPUT*"));
            else if (stream is T) stream = DynamicBindings.Get(Sym("*TERMINAL-IO*"));
            if (stream is not LispStream && !(stream is LispInstance gi && Runtime.IsGrayStream(gi)))
                throw new LispErrorException(new LispTypeError("CHARPOS: not a stream", stream, Sym("STREAM")));
            return Runtime.StreamColumn(stream) is int col ? Fixnum.Make(col) : Nil.Instance;
        }, "CHARPOS", -1));

        // dotcl:pretty-stream-p: true when STREAM is the stream of a logical
        // block being printed, as sb-pretty:pretty-stream-p.
        RegisterDotcl("PRETTY-STREAM-P", new LispFunction(args => {
            if (args.Length != 1)
                throw new LispErrorException(new LispProgramError("PRETTY-STREAM-P: wrong number of arguments"));
            return Runtime.IsPrettyStream(args[0]) ? T.Instance : Nil.Instance;
        }, "PRETTY-STREAM-P", -1));

        // dotcl:symbol-global-value: the global value of a symbol, ignoring any
        // dynamic binding in effect on this thread (like sb-ext:symbol-global-value
        // on SBCL). Signals UNBOUND-VARIABLE when the symbol has no global value.
        // SETF of it sets the global value, leaving dynamic bindings alone.
        {
            RegisterDotcl("SYMBOL-GLOBAL-VALUE", new LispFunction(args => {
                if (args.Length != 1)
                    throw new LispErrorException(new LispProgramError(
                        "SYMBOL-GLOBAL-VALUE: requires exactly 1 argument"));
                var sym = Runtime.GetSymbol(args[0], "SYMBOL-GLOBAL-VALUE");
                return sym.Value ?? Runtime.UnboundVariableError(sym, global: true);
            }, "SYMBOL-GLOBAL-VALUE", 1));
            var (sgv, _) = DotclPkg.Intern("SYMBOL-GLOBAL-VALUE");
            sgv.SetfFunction = new LispFunction(args => {
                if (args.Length != 2)
                    throw new LispErrorException(new LispProgramError(
                        "(SETF SYMBOL-GLOBAL-VALUE): requires exactly 2 arguments"));
                var sym = Runtime.GetSymbol(args[1], "(SETF SYMBOL-GLOBAL-VALUE)");
                if (sym.IsConstant)
                    throw Runtime.ConstantAssignmentError(sym, "(SETF SYMBOL-GLOBAL-VALUE)");
                sym.Value = args[0];
                return args[0];
            }, "(SETF SYMBOL-GLOBAL-VALUE)", 2);
        }

        // dotcl:last-errno: errno left by the most recent foreign call (:ffi-call, cffi) on this thread.
#if DOTCL_EMIT
        RegisterDotcl("LAST-ERRNO", new LispFunction(args => (LispObject)Fixnum.Make(NativeFFI.LastErrno)).WithArgCount(0, 0));
#else
        RegisterDotcl("LAST-ERRNO", new LispFunction(args => (LispObject)Fixnum.Make(0)).WithArgCount(0, 0));
#endif
        // dotcl:getenv: get environment variable (like sb-posix:getenv on SBCL)
        RegisterDotcl("GETENV", new LispFunction(args => {
            var name = Runtime.StringValueOrNull(args[0]) ?? args[0].ToString();
            var val = NativeEnv.Get(name);
            return val != null ? (LispObject)new LispString(val) : Nil.Instance;
        }).WithArgCount(1, 1));

        // dotcl:sxhash-equalp: SXHASH for EQUALP; (equalp x y) implies the same value
        // (the hash the EQUALP hash tables use), a non-negative fixnum.
        RegisterDotcl("SXHASH-EQUALP", new LispFunction(args =>
            Fixnum.Make(LispHashTable.EqualpHashCode(args[0]) & 0x7fffffff), "SXHASH-EQUALP", 1).WithArgCount(1, 1));

        // dotcl:getpid: the process id (like sb-posix:getpid on SBCL).
        RegisterDotcl("GETPID", new LispFunction(_ => Fixnum.Make(
#if NETSTANDARD2_0
            System.Diagnostics.Process.GetCurrentProcess().Id
#else
            System.Environment.ProcessId
#endif
            ), "GETPID", 0).WithArgCount(0, 0));

        // dotcl:unix-time: the wall clock as two values, whole seconds since 1970-01-01T00:00:00Z and
        // the nanoseconds past that second (a multiple of 100: DateTime ticks).
        RegisterDotcl("UNIX-TIME", new LispFunction(_ =>
        {
            long ticks = System.DateTime.UtcNow.Ticks - 621355968000000000L;
            return MultipleValues.Values(Fixnum.Make(ticks / 10_000_000L), Fixnum.Make(ticks % 10_000_000L * 100L));
        }, "UNIX-TIME", 0).WithArgCount(0, 0),
            "(dotcl:unix-time) -> seconds, nanoseconds -- the wall clock since 1970-01-01T00:00:00Z, to 100 ns.");

        // dotcl:float-nan-p, dotcl:float-infinity-p: tests of a single or double float; any other argument is a
        // type-error. A float of dotcl never traps, so these are how a program sees such a value.
        RegisterDotcl("FLOAT-NAN-P", new LispFunction(args => args[0] switch
        {
            SingleFloat sf => float.IsNaN(sf.Value) ? T.Instance : Nil.Instance,
            DoubleFloat df => double.IsNaN(df.Value) ? T.Instance : Nil.Instance,
            _ => throw new LispErrorException(new LispTypeError("FLOAT-NAN-P: not a float", args[0], Sym("FLOAT")))
        }, "FLOAT-NAN-P", 1).WithArgCount(1, 1),
            "(dotcl:float-nan-p x) -- true when the single or double float X is a NaN.");
        RegisterDotcl("FLOAT-INFINITY-P", new LispFunction(args => args[0] switch
        {
            SingleFloat sf => float.IsInfinity(sf.Value) ? T.Instance : Nil.Instance,
            DoubleFloat df => double.IsInfinity(df.Value) ? T.Instance : Nil.Instance,
            _ => throw new LispErrorException(new LispTypeError("FLOAT-INFINITY-P: not a float", args[0], Sym("FLOAT")))
        }, "FLOAT-INFINITY-P", 1).WithArgCount(1, 1),
            "(dotcl:float-infinity-p x) -- true when the single or double float X is a positive or negative infinity.");

        // dotcl:string-to-octets, dotcl:octets-to-string: as in sb-ext.
        RegisterDotcl("STRING-TO-OCTETS", new LispFunction(Runtime.StringToOctets, "STRING-TO-OCTETS")
            .WithKeyArgs(1, 1, false, "EXTERNAL-FORMAT", "START", "END", "NULL-TERMINATE"));
        RegisterDotcl("OCTETS-TO-STRING", new LispFunction(Runtime.OctetsToString, "OCTETS-TO-STRING")
            .WithKeyArgs(1, 1, false, "EXTERNAL-FORMAT", "START", "END"));

        // dotcl:setenv: set an environment variable (backs (setf uiop:getenv)).
        // Returns the value set.
        RegisterDotcl("SETENV", new LispFunction(args => {
            if (args.Length < 2)
                throw new LispErrorException(new LispProgramError("SETENV: requires 2 arguments"));
            var name = Runtime.StringValueOrNull(args[0]) ?? args[0].ToString();
            var value = Runtime.StringValueOrNull(args[1]) ?? args[1].ToString();
            NativeEnv.Set(name, value);
            return args[1];
        }).WithArgCount(2, 2));

        // dotcl:unsetenv: remove an environment variable (backs uiop:unsetenv).
        // Passing null to SetEnvironmentVariable deletes the entry. Returns NIL.
        RegisterDotcl("UNSETENV", new LispFunction(args => {
            if (args.Length < 1)
                throw new LispErrorException(new LispProgramError("UNSETENV: requires 1 argument"));
            var name = Runtime.StringValueOrNull(args[0]) ?? args[0].ToString();
            NativeEnv.Unset(name);
            return Nil.Instance;
        }).WithArgCount(1, 1));

        // dotcl:posix-environ: the environment as "NAME=VALUE" strings, as
        // sb-ext:posix-environ; the form launch-process's :environment takes.
        RegisterDotcl("POSIX-ENVIRON", new LispFunction(_ => {
            var entries = new List<string>();
            foreach (System.Collections.DictionaryEntry e in System.Environment.GetEnvironmentVariables())
                entries.Add($"{e.Key}={e.Value}");
            entries.Sort(StringComparer.Ordinal);
            LispObject result = Nil.Instance;
            for (int i = entries.Count - 1; i >= 0; i--)
                result = new Cons(new LispString(entries[i]), result);
            return result;
        }, "POSIX-ENVIRON", 0).WithArgCount(0, 0));

        // dotcl:combine-fasls: back uiop:combine-fasls (monolithic FASL bundle).
        // The inputs are not concatenated: a dotcl FASL is a .NET PE assembly, so
        // the output is a container assembly carrying each input as a resource,
        // which LOAD unpacks in order (Runtime.LoadFaslBundleParts). The
        // observable contract is uiop's -- one output file, loading it loads
        // everything, the inputs are no longer needed.
        RegisterDotcl("COMBINE-FASLS", new LispFunction(args => {
            if (args.Length != 2)
                throw new LispErrorException(new LispProgramError(
                    "COMBINE-FASLS: expected (inputs output)"));
#if DOTCL_EMIT
            var inputs = new List<string>();
            var cur = args[0];
            while (cur is Cons c)
            {
                inputs.Add(((LispString)Runtime.Namestring(c.Car)).Value);
                cur = c.Cdr;
            }
            var output = ((LispString)Runtime.Namestring(args[1])).Value;
            foreach (var input in inputs)
                if (!File.Exists(input))
                {
                    var err = new LispError($"COMBINE-FASLS: input does not exist: {input}");
                    err.ConditionTypeName = "FILE-ERROR";
                    err.FileErrorPathnameRef = new LispString(input);
                    throw new LispErrorException(err);
                }
            Emitter.FaslBundle.Write(inputs, output);
            return LispPathname.FromString(Path.GetFullPath(output));
#else
            throw new LispErrorException(new LispError(
                "COMBINE-FASLS: this build cannot write FASLs, so it cannot write a "
                + "bundle either (it can load one)."));
#endif
        }));

        // dotcl:*debug-stacktrace*: when true, .NET stack traces are printed on unhandled errors
        var debugStacktraceSym = SymInPkg("*DEBUG-STACKTRACE*", "DOTCL");
        DotclPkg.Export(debugStacktraceSym);
        debugStacktraceSym.IsSpecial = true;
        debugStacktraceSym.Value = Nil.Instance;

        // dotcl:*warn-host-dependent-fasl*: when NIL, LOAD does not warn about a fasl
        // whose #+ / #- chose by a host feature that differs on this host.
        var warnHostSym = SymInPkg("*WARN-HOST-DEPENDENT-FASL*", "DOTCL");
        DotclPkg.Export(warnHostSym);
        warnHostSym.IsSpecial = true;
        warnHostSym.Value = T.Instance;

        // dotcl:*host-feature-ignore*: host features (keywords) COMPILE-FILE leaves out of
        // the record it writes into the fasl.
        var hostIgnoreSym = SymInPkg("*HOST-FEATURE-IGNORE*", "DOTCL");
        DotclPkg.Export(hostIgnoreSym);
        hostIgnoreSym.IsSpecial = true;
        hostIgnoreSym.Value = Nil.Instance;

        // dotcl:*source-path-map*: ((FROM . TO) ...) strings; COMPILE-FILE writes the source path
        // of each definition into the fasl with a leading FROM replaced by TO (the longest FROM
        // wins). NIL: the absolute path as it is. Also read from DOTCL_SOURCE_PATH_MAP,
        // "from=to;from=to", when the variable is NIL. For builds that must not depend on where
        // the checkout is.
        var sourcePathMapSym = SymInPkg("*SOURCE-PATH-MAP*", "DOTCL");
        DotclPkg.Export(sourcePathMapSym);
        sourcePathMapSym.IsSpecial = true;
        sourcePathMapSym.Value = Nil.Instance;

        RegisterDotcl("FASL-HOST-FEATURES", new LispFunction(args => {
            if (args.Length != 1)
                throw new LispErrorException(new LispProgramError(
                    "FASL-HOST-FEATURES: requires a fasl pathname"));
            return Runtime.FaslHostFeatures(Runtime.StringValueOrNull(args[0]) ?? args[0].ToString()!);
        }, "FASL-HOST-FEATURES", 1));

        // dotcl:*foreign-callback-handler*: handler invoked when a Lisp error
        // escapes a C#->Lisp callback (delegate / event / %define-class override).
        // A function of one argument (the condition); its result becomes the
        // callback's result. NIL (default) => report to *error-output* + return NIL
        // so the host (e.g. a Game.Run loop) survives instead of crashing.
        var foreignCbSym = SymInPkg("*FOREIGN-CALLBACK-HANDLER*", "DOTCL");
        DotclPkg.Export(foreignCbSym);
        foreignCbSym.IsSpecial = true;
        foreignCbSym.Value = Nil.Instance;

        // dotcl:*foreign-callback-propagate*: when true, a Lisp error inside a
        // callback is re-signalled to the caller instead of being contained. Off by
        // default (containment is what keeps a .NET-driven loop alive), but a callback
        // called from Lisp, say a lambda handed to LINQ, is far easier to debug when
        // the error reaches the surrounding handler-case instead of printing a line and
        // yielding the return type's default.
        var foreignCbPropagateSym = SymInPkg("*FOREIGN-CALLBACK-PROPAGATE*", "DOTCL");
        DotclPkg.Export(foreignCbPropagateSym);
        foreignCbPropagateSym.IsSpecial = true;
        foreignCbPropagateSym.Value = Nil.Instance;

        // dotcl:%ctype-stats: CType routing statistics. With an argument, turn
        // collection on (non-NIL) or off, resetting the counters either way; with
        // none, report. Collection is off by default so SUBTYPEP does not carry
        // the counting cost in a shipped runtime.
        RegisterDotcl("%CTYPE-STATS", new LispFunction(args => {
            if (args.Length > 0) Runtime.SetCTypeStats(args[0] is not Nil);
            return new LispString(Runtime.CTypeStats());
        }).WithArgCount(0, 1));

        // dotcl:%handler-cluster-depth: (values handler-depth restart-depth). Exposes the
        // live HANDLER-BIND/HANDLER-CASE and RESTART-BIND/RESTART-CASE cluster-stack depths
        // so tests can assert clusters are balanced (see restart-cluster-leak regression).
        RegisterDotcl("%HANDLER-CLUSTER-DEPTH", new LispFunction(args => {
            return MultipleValues.Values(
                Fixnum.Make(HandlerClusterStack.Depth),
                Fixnum.Make(RestartClusterStack.Depth));
        }).WithArgCount(0, 0));

        // dotcl:%throw-raw-clr-exception: throw a .NET exception that never went
        // through SIGNAL, on purpose. The interpreter has to catch and convert
        // those (a raw throw crossing an interpreted HANDLER-CASE), and the test
        // for it needs a source that really is raw. Every such source in the
        // runtime is a bug being fixed one by one, so a test written against one
        // of them breaks, silently passing while testing nothing, the day that
        // bug is fixed. This exists so the test can depend on something stable.
        // Not exported: nothing outside the test suite should call it.
        RegisterDotcl("%THROW-RAW-CLR-EXCEPTION", new LispFunction(args => {
            throw new ArgumentException(args.Length > 0 && args[0] is LispString s
                ? s.Value : "raw CLR exception from %throw-raw-clr-exception");
        }, "DOTCL:%THROW-RAW-CLR-EXCEPTION", -1));

        // Package lock API. *PACKAGE-LOCKS-DISABLED*: when bound to T,
        // CheckPackageLock becomes a no-op (used by WITHOUT-PACKAGE-LOCKS).
        var disabledSym = SymInPkg("*PACKAGE-LOCKS-DISABLED*", "DOTCL");
        DotclPkg.Export(disabledSym);
        disabledSym.IsSpecial = true;
        disabledSym.Value = Nil.Instance;
        RegisterDotcl("LOCK-PACKAGE", new LispFunction(args => Runtime.LockPackage(args[0])).WithArgCount(1, 1));
        RegisterDotcl("UNLOCK-PACKAGE", new LispFunction(args => Runtime.UnlockPackage(args[0])).WithArgCount(1, 1));
        RegisterDotcl("PACKAGE-LOCKED-P", new LispFunction(args => Runtime.PackageLockedP(args[0])).WithArgCount(1, 1));

        // The DOTIMES loop test. The compiler has an intrinsic for it that keeps
        // the counter in a raw Int64 slot, but an intrinsic is only reachable
        // from the compiler: the tree-walk interpreter, the ONLY evaluator on
        // an emit-free build, sees the expansion as an ordinary call and needs
        // a function to call. Without this, every interpreted DOTIMES dies with
        // "Undefined function: %FIXNUM-GE-OBJECT".
        //
        // Same meaning as the intrinsic, which is a (>=) whose left side is
        // known to be a fixnum; the raw-int64 path is an optimization, not a
        // difference in behaviour.
        Emitter.CilAssembler.RegisterFunction("%FIXNUM-GE-OBJECT",
            new LispFunction(args => Runtime.GreaterEqual(args[0], args[1]),
                             "%FIXNUM-GE-OBJECT", 2));

        // MAKE-STRING with a char[] backing, which the compiler rewrites a LET-bound string to (see
        // %DECLARE-MAKE-STRING-BINDINGS); the interpreter reaches it as an ordinary call.
        Emitter.CilAssembler.RegisterFunction("%MAKE-STRING-CHARS",
            new LispFunction(args => Runtime.MakeStringChars(args[0], args[1]), "%MAKE-STRING-CHARS", 2));

        // The other DOTIMES intrinsic, for the same reason: the count clamped
        // into int64 once before the loop (Runtime.DotimesLimit).
        Emitter.CilAssembler.RegisterFunction("%DOTIMES-LIMIT",
            new LispFunction(args => Fixnum.Make(Runtime.DotimesLimit(args[0])),
                             "%DOTIMES-LIMIT", 1));
        // The DOTIMES increment: the compiler emits a raw add for it, but code that
        // runs the expansion by applying the operator needs a function.
        Emitter.CilAssembler.RegisterFunction("%DOTIMES-1+",
            new LispFunction(args => Runtime.Increment(args[0]), "%DOTIMES-1+", 1));
        Emitter.CilAssembler.RegisterFunction("%LOOP-LIMIT-FLOOR",
            new LispFunction(args => Fixnum.Make(Runtime.LoopLimitFloor(args[0])),
                             "%LOOP-LIMIT-FLOOR", 1));
        Emitter.CilAssembler.RegisterFunction("%LOOP-BY",
            new LispFunction(args => Runtime.LoopBy(args[0]), "%LOOP-BY", 1));
        Emitter.CilAssembler.RegisterFunction("%REQUIRE-REAL",
            new LispFunction(args => Runtime.RequireReal(args[0]), "%REQUIRE-REAL", 1));

        // Same shape: the compiler lowers (%getenv "X") to a direct call, and the
        // compiler's own source uses it (reading DOTCL_DUMP_SIL_FOR), so an
        // interpreted compiler hit "Undefined function: %GETENV".
        // MULTIPLE-VALUE-BIND's two intrinsics. Both are ordinary functions as
        // well, so the tree-walk interpreter (the only evaluator in an emit-free
        // build) reaches them -- see the intrinsic-function-fallback test.
        Emitter.CilAssembler.RegisterFunction("%MV-CAPTURE",
            new LispFunction(args => MultipleValues.CaptureForBind(args[0]), "%MV-CAPTURE", 1));
        Emitter.CilAssembler.RegisterFunction("%MV-CAPTURE-LIST",
            new LispFunction(args => MultipleValues.CaptureListForBind(args[0]), "%MV-CAPTURE-LIST", 1));
        Emitter.CilAssembler.RegisterFunction("%MV-NTH",
            new LispFunction(args => MultipleValues.BindNth(args[0]), "%MV-NTH", 1));
        Emitter.CilAssembler.RegisterFunction("%GETENV",
            new LispFunction(args => Runtime.Getenv(args[0]), "%GETENV", 1));

        // Local package nicknames (CDR 5 / compatible with trivial-package-local-nicknames)
        Emitter.CilAssembler.RegisterFunction("%ADD-LOCAL-NICKNAME",
            new LispFunction(args => Runtime.AddPackageLocalNickname(args[0], args[1], args[2]),
                             "%ADD-LOCAL-NICKNAME", -1));
        RegisterDotcl("ADD-PACKAGE-LOCAL-NICKNAME",
            new LispFunction(args => Runtime.AddPackageLocalNickname(
                args[0], args[1], args.Length > 2 ? args[2] : DynamicBindings.Get(Sym("*PACKAGE*")))).WithArgCount(2, 3));
        RegisterDotcl("REMOVE-PACKAGE-LOCAL-NICKNAME",
            new LispFunction(args => Runtime.RemovePackageLocalNickname(
                args[0], args.Length > 1 ? args[1] : DynamicBindings.Get(Sym("*PACKAGE*")))).WithArgCount(1, 2));
        RegisterDotcl("PACKAGE-LOCAL-NICKNAMES",
            new LispFunction(args => Runtime.PackageLocalNicknames(
                args.Length > 0 ? args[0] : DynamicBindings.Get(Sym("*PACKAGE*")))).WithArgCount(0, 1));
        RegisterDotcl("PACKAGE-LOCALLY-NICKNAMED-BY-LIST",
            new LispFunction(args => Runtime.PackageLocallyNicknamedByList(args[0])).WithArgCount(1, 1));
        // Package units. Not exported until the entry point is settled.
        RegisterDotclInternal("LIST-EVERY-PACKAGE", new LispFunction(args => {
            Runtime.CheckArityExact("LIST-EVERY-PACKAGE", args, 0);
            return Runtime.ListEveryPackage();
        }, "LIST-EVERY-PACKAGE", 0));
        RegisterDotclInternal("%MAKE-PACKAGE-UNIT", new LispFunction(args => {
            Runtime.CheckArityExact("%MAKE-PACKAGE-UNIT", args, 2);
            return new LispDotNetObject(Package.MakeUnit(
                Runtime.ToPackageName(args[0]), Runtime.ToPackageName(args[1])));
        }, "%MAKE-PACKAGE-UNIT", 2));
        RegisterDotclInternal("%SWAP-PACKAGE-UNIT", new LispFunction(args => {
            Runtime.CheckArityExact("%SWAP-PACKAGE-UNIT", args, 1);
            var old = Package.SwapUnit(args[0] is LispDotNetObject o ? o.Value : null);
            return old == null ? Nil.Instance : new LispDotNetObject(old);
        }, "%SWAP-PACKAGE-UNIT", 1));
        // The name of the current package unit, or NIL; and a call in the unit of that name.
        RegisterDotclInternal("%CURRENT-PACKAGE-UNIT-NAME", new LispFunction(args => {
            Runtime.CheckArityExact("%CURRENT-PACKAGE-UNIT-NAME", args, 0);
            var u = Package.CurrentUnit;
            return u == null ? Nil.Instance : new LispString(u.UnitName);
        }, "%CURRENT-PACKAGE-UNIT-NAME", 0));
        RegisterDotclInternal("%CALL-IN-PACKAGE-UNIT-NAMED", new LispFunction(args => {
            Runtime.CheckArityExact("%CALL-IN-PACKAGE-UNIT-NAMED", args, 2);
            var u = args[0] is LispString un ? Package.FindUnit(un.Value) : null;
            var fn = args[1];
            return u == null ? Startup.Keyword("NOT-FOUND") : Package.CallInUnit(u, () => Runtime.Funcall(fn));
        }, "%CALL-IN-PACKAGE-UNIT-NAMED", 2));
        RegisterDotclInternal("%ADD-PACKAGE-UNIT-SPECIAL", new LispFunction(args => {
            Runtime.CheckArityExact("%ADD-PACKAGE-UNIT-SPECIAL", args, 2);
            var u = (Package.Unit)((LispDotNetObject)args[0]).Value;
            var sym = (Symbol)args[1];
            u.AddSpecial(sym, DynamicBindings.Get(sym));
            return Nil.Instance;
        }, "%ADD-PACKAGE-UNIT-SPECIAL", 2));
        // Calls FN outside every package unit, seeing the unit specials' outer bindings.
        RegisterDotclInternal("%CALL-OUTSIDE-PACKAGE-UNITS", new LispFunction(args => {
            Runtime.CheckArityExact("%CALL-OUTSIDE-PACKAGE-UNITS", args, 1);
            var fn = args[0];
            return Package.CallOutsideUnits(() => Runtime.Funcall(fn));
        }, "%CALL-OUTSIDE-PACKAGE-UNITS", 1));
        // Nested, unlike %SWAP-PACKAGE-UNIT: safe inside bindings of the unit's specials.
        RegisterDotclInternal("%CALL-IN-PACKAGE-UNIT", new LispFunction(args => {
            Runtime.CheckArityExact("%CALL-IN-PACKAGE-UNIT", args, 2);
            var u = (Package.Unit)((LispDotNetObject)args[0]).Value;
            var fn = args[1];
            return Package.CallInUnit(u, () => Runtime.Funcall(fn));
        }, "%CALL-IN-PACKAGE-UNIT", 2));

        // Compiler-callable package lock check, used by compile-defmacro before
        // it mutates the Lisp-side *macros* table (which bypasses RegisterMacroFunction).
        Emitter.CilAssembler.RegisterFunction("%CHECK-PACKAGE-LOCK",
            new LispFunction(args => {
                // T is not a Symbol object of its own: it stands for COMMON-LISP:T.
                Symbol? s = args.Length < 1 ? null : args[0] as Symbol ?? (args[0] is T ? Sym("T") : null);
                if (s == null) return Nil.Instance;
                var ctx = args.Length > 1 && args[1] is LispString ls ? ls.Value : "DEFINE";
                Runtime.CheckPackageLock(s, ctx);
                return Nil.Instance;
            }, "%CHECK-PACKAGE-LOCK", -1));

        // dotcl:without-package-locks: binds *package-locks-disabled* to T
        // Expansion: (let ((dotcl:*package-locks-disabled* t)) . body)
        // Implemented in C# to avoid cross-compile package-resolution issues.
        var withoutLocksSym = SymInPkg("WITHOUT-PACKAGE-LOCKS", "DOTCL");
        DotclPkg.Export(withoutLocksSym);
        var letSym = Sym("LET");
        Runtime.RegisterMacroFunction(withoutLocksSym, new LispFunction(args => {
            var form = args[0];
            var body = form is Cons fc ? fc.Cdr : (LispObject)Nil.Instance;
            // (dotcl:*package-locks-disabled* t)
            var binding = new Cons(disabledSym, new Cons(T.Instance, Nil.Instance));
            // ((binding))
            var bindings = new Cons(binding, Nil.Instance);
            // (let ((...)) . body)
            return new Cons(letSym, new Cons(bindings, body));
        }, "WITHOUT-PACKAGE-LOCKS"));

        RegisterDotcl("DOTCL-HOMEDIR-PATHNAME", new LispFunction(Runtime.ContribParent).WithArgCount(0, 0));

        // dotcl:*exit-hooks*: functions of no arguments called, in order, when
        // the process exits: through dotcl:quit or when the program ends, as
        // sb-ext:*exit-hooks*. An error in one is reported and the next runs.
        var (exitHooks, _) = DotclPkg.Intern("*EXIT-HOOKS*");
        DotclPkg.Export(exitHooks);
        exitHooks.IsSpecial = true;
        if (exitHooks.Value == null) exitHooks.Value = Nil.Instance;
        Runtime.InstallExitHooks(exitHooks);

        // dotcl:quit: exit the process (like sb-ext:exit on SBCL). (quit [code] [:abort t]):
        // a script's thread unwinds first, so cleanup forms of UNWIND-PROTECT run; with
        // :abort true the process ends at once without running them.
        RegisterDotcl("QUIT", new LispFunction(args => {
            // The exit code is an integer (NIL: none, 0); anything else is a TYPE-ERROR, not exit 0.
            if (args.Length > 0 && args[0] is not (Fixnum or Nil) && !(args[0] is Symbol { Name: "ABORT" }))
                throw new LispErrorException(new LispTypeError("QUIT: the exit code must be an integer", args[0], Startup.Sym("INTEGER")));
            int code = args.Length > 0 && args[0] is Fixnum n ? (int)n.Value : 0;
            bool abort = false;
            for (int i = 1; i + 1 < args.Length; i += 2)
                if (args[i] is Symbol k && k.Name == "ABORT") abort = args[i + 1] is not Nil;
            Runtime.ExitProcess(code, abort);
            return Nil.Instance; // unreachable
        }).WithKeyArgs(0, 1, false, "ABORT"));

        // dotcl:exit: SBCL's (exit &key code abort timeout), for scripts written against
        // sb-ext:exit. The same exit as QUIT; TIMEOUT is accepted and ignored.
        RegisterDotcl("EXIT", new LispFunction(args => {
            int code = 0;
            bool abort = false;
            if (args.Length % 2 != 0)
                throw new LispErrorException(new LispProgramError("EXIT: odd number of keyword arguments"));
            for (int i = 0; i + 1 < args.Length; i += 2)
            {
                if (args[i] is not Symbol k)
                    throw new LispErrorException(new LispProgramError("EXIT: keyword argument must be a symbol"));
                switch (k.Name)
                {
                    case "CODE":
                        if (args[i + 1] is Fixnum n) code = (int)n.Value;
                        else if (args[i + 1] is not Nil)
                            throw new LispErrorException(new LispTypeError("EXIT: the exit code must be an integer", args[i + 1], Startup.Sym("INTEGER")));
                        break;
                    case "ABORT": abort = args[i + 1] is not Nil; break;
                    case "TIMEOUT": case "ALLOW-OTHER-KEYS": break;
                    default:
                        throw new LispErrorException(new LispProgramError($"EXIT: unrecognized keyword argument :{k.Name}"));
                }
            }
            Runtime.ExitProcess(code, abort);
            return Nil.Instance; // unreachable
        }, "EXIT", -1));

        // dotcl:script-arguments: what a script was given, and nothing else.
        //
        // COMMAND-LINE-ARGUMENTS below is shaped for uiop, which means a script's own
        // arguments sit behind a "--" marker: reading the first element of it answers
        // "dotcl", which is what everyone writes first and it is always wrong. This is
        // the plain list, empty when dotcl was given neither a script nor `--`.
        RegisterDotcl("SCRIPT-ARGUMENTS", new LispFunction(args => {
            LispObject result = Nil.Instance;
            var sa = Runtime.ScriptArgs;
            if (sa != null)
                for (int i = sa.Count - 1; i >= 0; i--)
                    result = new Cons(new LispString(sa[i]), result);
            else if (Runtime.HostIsApplication)
            {
                // An application executable: everything after argv[0] is the program's.
                var argv = System.Environment.GetCommandLineArgs();
                for (int i = argv.Length - 1; i >= 1; i--)
                    result = new Cons(new LispString(argv[i]), result);
            }
            return result;
        }, "SCRIPT-ARGUMENTS", 0).WithArgCount(0, 0));

        // dotcl:command-line-arguments: argv as uiop:raw-command-line-arguments
        // expects it on dotcl.
        //
        // When invoked as a positional script (`dotcl file.lisp a b c`) or with
        // `--` (`dotcl --eval F -- a b c`), return
        // a `--`-delimited list: (<script> "--" "a" "b" "c"). uiop's
        // command-line-arguments (non-:executable path) does (rest (member "--" ...)),
        // so this yields the user args ("a" "b" "c"). This is dotcl's chosen
        // convention: without the "--" delimiter uiop returns nil (the paalam
        // bug where positional data args were otherwise mis-loaded as Lisp source).
        //
        // Otherwise (REPL, --eval, --load-only, save-application exe) return the
        // full host process argv, matching sb-ext:*posix-argv* (includes argv[0],
        // the host executable / dotnet host path).
        RegisterDotcl("COMMAND-LINE-ARGUMENTS", new LispFunction(args => {
            LispObject result = Nil.Instance;
            if (Runtime.ScriptArgs != null)
            {
                var sa = Runtime.ScriptArgs;
                for (int i = sa.Count - 1; i >= 0; i--)
                    result = new Cons(new LispString(sa[i]), result);
                // An application fasl (SAVE-APPLICATION sets UIOP::*IMAGE-DUMPED-P* to :EXECUTABLE) takes
                // everything after the first element as the user's arguments, so a "--" here would
                // come back as the first of them.
                bool dumpedApplication = false;
                try
                {
                    var uiopPackage = Package.FindPackage("UIOP");
                    if (uiopPackage != null)
                    {
                        var (dumped, found) = uiopPackage.FindSymbol("*IMAGE-DUMPED-P*");
                        if (found != SymbolStatus.None)
                        {
                            var dumpedValue = DynamicBindings.TryGet(dumped, out var dv) ? dv : dumped.Value;
                            dumpedApplication = dumpedValue is Symbol { Name: "EXECUTABLE" };
                        }
                    }
                }
                catch (Exception) { }
                if (!dumpedApplication)
                    result = new Cons(new LispString("--"), result);
                // Leading element stands in for argv[0]; uiop ignores anything
                // before the "--" delimiter.
                result = new Cons(new LispString("dotcl"), result);
                return result;
            }
            var argv = System.Environment.GetCommandLineArgs();
            for (int i = argv.Length - 1; i >= 0; i--)
                result = new Cons(new LispString(argv[i]), result);
            return result;
        }).WithArgCount(0, 0));

        // dotcl:save-application: SBCL-style save-lisp-and-die for dotcl.
        // MVP: :executable nil only.
        RegisterDotcl("SAVE-APPLICATION", new LispFunction(
            Runtime.SaveApplication, "SAVE-APPLICATION"));
        RegisterDotcl("BUILD-LIBRARY", new LispFunction(
            Runtime.BuildLibraryLisp, "BUILD-LIBRARY"));

        // (dotnet-cs lives entirely in contrib/dotnet-cs/;
        // no runtime registration here. IlDisasm.cs stays in runtime as a
        // reusable primitive.)

        // dotcl:sil-to-fasl: convert a monolithic .sil instruction list to a
        // .fasl (PE assembly). Input .sil is one single top-level form whose
        // locals/labels may span the whole body (e.g. the cross-compiled
        // cil-out.sil). Emits it into ModuleInit via FaslAssembler.AddMonolithicForm.
        // Emit-only: FaslAssembler is excluded from the netstandard2.0 build.
#if DOTCL_EMIT && NET9_0_OR_GREATER
        // (dotcl:library-runtime-surface dll-path &optional grouped) => sorted list of the
        // DotCL.Runtime members the DLL names ("T type", "M type::name(args)->ret",
        // "F type::name:type"); GROUPED prefixes each with its group (LibrarySurface.Group).
        RegisterDotcl("LIBRARY-RUNTIME-SURFACE", new LispFunction(args => {
            var path = Runtime.StringValueOrNull(args[0]) ?? args[0].ToString();
            LispObject result = Nil.Instance;
            var entries = LibrarySurface.Entries(System.IO.File.ReadAllBytes(path));
            bool grouped = args.Length > 1 && args[1] != Nil.Instance;
            for (int i = entries.Count - 1; i >= 0; i--)
                result = new Cons(new LispString(grouped ? LibrarySurface.Group(entries[i]) + " " + entries[i] : entries[i]), result);
            return result;
        }, "LIBRARY-RUNTIME-SURFACE", -1).WithArgCount(1, 2));
#endif
#if DOTCL_EMIT
        // (dotcl:sil-to-fasl input-path output-path &optional module-name)
        // module-name pins a stable .NET assembly name (no per-run guid suffix) for
        // build-time-linked / NativeAOT deployment of the core; omit it for the
        // default guid-uniqued name. See compile-file :module-name.
        RegisterDotcl("SIL-TO-FASL", new LispFunction(args => {
            if (args.Length < 2)
                throw new LispErrorException(new LispProgramError(
                    "SIL-TO-FASL: requires input-path and output-path"));
            var inPath = Runtime.StringValueOrNull(args[0]) ?? args[0].ToString();
            var outPath = Runtime.StringValueOrNull(args[1]) ?? args[1].ToString();
            var source = System.IO.File.ReadAllText(inPath);
            var reader = new Reader(new System.IO.StringReader(source));
            if (!reader.TryRead(out var instrList))
                throw new LispErrorException(new LispProgramError(
                    $"SIL-TO-FASL: empty input: {inPath}"));
            var moduleName = (args.Length >= 3 && args[2] is LispString mn && mn.Value.Length > 0)
                ? mn.Value
                : System.IO.Path.GetFileNameWithoutExtension(outPath)
                    + "_" + Runtime.ModuleNameSuffix(inPath, outPath);
            var corlib = (args.Length >= 4 && args[3] is LispString cl && cl.Value.Length > 0)
                ? cl.Value
                : null;
            var fasl = new DotCL.Emitter.FaslAssembler(moduleName);
            // A core carries its own identity, not the identity of whatever core
            // built it: it IS this compiler source. Derived from the .sil so that
            // rebuilding from identical input keeps the value, and so the per-RID
            // R2R core (same metadata, different bytes) keeps it too.
            fasl.SelfGeneration = WithRuntimeSource(HashFileGeneration(inPath));
            // A cross-compiled .sil carries one segment per source file, joined by
            // (:TOPLEVEL-BOUNDARY). Each segment is a top-level form of its own;
            // emitting them through AddTopLevelForm keeps each file's code in its
            // own method (and its own label/local table) instead of concatenating
            // everything into ModuleInit, where the first segment's :RET would
            // strand the rest. Older boundary-free .sil files still go the
            // monolithic route.
            var segments = DotCL.Emitter.CilAssembler.SplitAtBoundaries(instrList);
            if (segments != null)
                foreach (var seg in segments) fasl.AddTopLevelForm(seg);
            else
                fasl.AddMonolithicForm(instrList);
            fasl.Save(outPath, corlib);
            return new LispString(outPath);
        }, "SIL-TO-FASL", -1));
#endif

        // dotcl:call-on-main-thread: run a function on the thread the process
        // started on and return its value. Needed by UI toolkits that only accept
        // thread 0 (macOS AppKit); see MainThread.cs.
        RegisterDotcl("CALL-ON-MAIN-THREAD",
            new LispFunction(MainThread.CallOnMainThread, "CALL-ON-MAIN-THREAD", 1));

        // dotcl:main-thread-p: T on the thread the process started on.
        RegisterDotcl("MAIN-THREAD-P",
            new LispFunction(MainThread.MainThreadP, "MAIN-THREAD-P", 0).WithArgCount(0, 0));

        // dotcl:gc-stats: (gen0-count gen1-count gen2-count total-memory total-allocated-bytes)
        // Used by TIME to compute before/after deltas.
        RegisterDotcl("GC-STATS", new LispFunction(Runtime.GcStats, "GC-STATS", 0));

        // dotcl:emit-pool-stats: (total-entries dynamic-methods data-literals committed-bytes)
        // Diagnostic for the CilAssembler constant-pool retention leak.
        // dotcl::literal-walk-count: the number of nodes the shared-node walk of the literal
        // emitter has visited so far (a diagnostic; compare it before and after a compile-file).
        RegisterDotclInternal("LITERAL-WALK-COUNT",
            new LispFunction(_ => new Fixnum(Emitter.CilAssembler.SharedLiteralVisits), "LITERAL-WALK-COUNT", 0));

        RegisterDotcl("EMIT-POOL-STATS", new LispFunction(Runtime.EmitPoolStats, "EMIT-POOL-STATS", 0));

        // dotcl:collect-invoke-stats: (flag) -> previous flag value.
        // Enables/disables the opt-in InvokeSlow call counters (see Function.cs).
        RegisterDotcl("COLLECT-INVOKE-STATS", new LispFunction(args => {
            if (args.Length != 1)
                throw new LispErrorException(new LispProgramError(
                    "COLLECT-INVOKE-STATS: takes exactly 1 argument (T or NIL)"));
            var old = LispFunction.CollectInvokeStats;
            LispFunction.CollectInvokeStats = args[0] is not Nil;
            return old ? T.Instance : (LispObject)Nil.Instance;
        }, "COLLECT-INVOKE-STATS", 1));

        // dotcl:invoke-slow-stats: alist (((name . argc) . count) ...) sorted by
        // count descending. name is a string ("<anon>" for unnamed functions).
        RegisterDotcl("INVOKE-SLOW-STATS", new LispFunction(args => {
            if (args.Length != 0)
                throw new LispErrorException(new LispProgramError(
                    "INVOKE-SLOW-STATS: takes no arguments"));
            var snapshot = LispFunction.InvokeSlowStatsSnapshot();
            LispObject result = Nil.Instance;
            for (int i = snapshot.Count - 1; i >= 0; i--)
            {
                var ((name, argc), count) = snapshot[i];
                var key = new Cons(new LispString(name), Fixnum.Make(argc));
                result = new Cons(new Cons(key, Fixnum.Make(count)), result);
            }
            return result;
        }, "INVOKE-SLOW-STATS", 0));

        // dotcl:reset-invoke-slow-stats: clear the InvokeSlow counters.
        RegisterDotcl("RESET-INVOKE-SLOW-STATS", new LispFunction(args => {
            if (args.Length != 0)
                throw new LispErrorException(new LispProgramError(
                    "RESET-INVOKE-SLOW-STATS: takes no arguments"));
            LispFunction.ResetInvokeSlowStats();
            return Nil.Instance;
        }, "RESET-INVOKE-SLOW-STATS", 0));

        // dotcl::%dotnet-fast-call-hits: how many plain dotnet:invoke / dotnet:static calls the
        // direct-mapped call table answered (tests count that the path was taken).
        RegisterDotcl("%DOTNET-FAST-CALL-HITS", new LispFunction(args => {
            if (args.Length != 0)
                throw new LispErrorException(new LispProgramError(
                    "%DOTNET-FAST-CALL-HITS: takes no arguments"));
            return Fixnum.Make(System.Threading.Interlocked.Read(ref Runtime.FastCallHits));
        }, "%DOTNET-FAST-CALL-HITS", 0));

        // dotcl::%dotnet-call-out-plan-hits: how many dotnet:call-out calls found their candidate methods in
        // the cache instead of searching the type's methods.
        RegisterDotcl("%DOTNET-CALL-OUT-PLAN-HITS", new LispFunction(args => {
            if (args.Length != 0)
                throw new LispErrorException(new LispProgramError(
                    "%DOTNET-CALL-OUT-PLAN-HITS: takes no arguments"));
            return Fixnum.Make(System.Threading.Interlocked.Read(ref Runtime.CallOutPlanHits));
        }, "%DOTNET-CALL-OUT-PLAN-HITS", 0));

        // dotcl::%dotnet-bound-plan-hits: how many calls of a params / optional-parameter method used the
        // bound plan kept for their argument types instead of the binder.
        RegisterDotcl("%DOTNET-BOUND-PLAN-HITS", new LispFunction(args => {
            if (args.Length != 0)
                throw new LispErrorException(new LispProgramError(
                    "%DOTNET-BOUND-PLAN-HITS: takes no arguments"));
            return Fixnum.Make(System.Threading.Interlocked.Read(ref Runtime.BoundPlanHits));
        }, "%DOTNET-BOUND-PLAN-HITS", 0));

        // dotcl::%dotnet-property-indexer-hits: how many property-with-arguments calls (match.Groups[1]) indexed
        // the property's value directly, without a failed method lookup first.
        RegisterDotcl("%DOTNET-PROPERTY-INDEXER-HITS", new LispFunction(args => {
            if (args.Length != 0)
                throw new LispErrorException(new LispProgramError(
                    "%DOTNET-PROPERTY-INDEXER-HITS: takes no arguments"));
            return Fixnum.Make(System.Threading.Interlocked.Read(ref Runtime.PropertyIndexerHits));
        }, "%DOTNET-PROPERTY-INDEXER-HITS", 0));

        // dotcl::%dotnet-exact-arg-hits: how many string / fixnum arguments of plain dotnet:invoke / dotnet:static
        // calls were converted by the exact class test instead of the general conversion switch.
        RegisterDotcl("%DOTNET-EXACT-ARG-HITS", new LispFunction(args => {
            if (args.Length != 0)
                throw new LispErrorException(new LispProgramError(
                    "%DOTNET-EXACT-ARG-HITS: takes no arguments"));
            return Fixnum.Make(System.Threading.Interlocked.Read(ref Runtime.FastExactArgs));
        }, "%DOTNET-EXACT-ARG-HITS", 0));

        // dotcl::%dotnet-closed-extension-hits: how many extension-method calls (LINQ Select / Where / ToList ...) took the
        // closed method and delegate an earlier call with the same receiver type and Lisp function had made.
        RegisterDotcl("%DOTNET-CLOSED-EXTENSION-HITS", new LispFunction(args => {
            if (args.Length != 0)
                throw new LispErrorException(new LispProgramError(
                    "%DOTNET-CLOSED-EXTENSION-HITS: takes no arguments"));
            return Fixnum.Make(System.Threading.Interlocked.Read(ref Runtime.ClosedExtensionHits));
        }, "%DOTNET-CLOSED-EXTENSION-HITS", 0));

        // dotcl::%dotnet-fast-new-hits: how many dotnet:new calls of a constructor an earlier call had chosen were
        // answered from the direct-mapped constructor table.
        RegisterDotcl("%DOTNET-FAST-NEW-HITS", new LispFunction(args => {
            if (args.Length != 0)
                throw new LispErrorException(new LispProgramError(
                    "%DOTNET-FAST-NEW-HITS: takes no arguments"));
            return Fixnum.Make(System.Threading.Interlocked.Read(ref Runtime.FastNewHits));
        }, "%DOTNET-FAST-NEW-HITS", 0));

        // dotcl::%dotnet-general-invoke-calls: how many dotnet:invoke calls reached the general path (after the fast
        // paths, the closed-extension table and the property indexer declined them).
        RegisterDotcl("%DOTNET-GENERAL-INVOKE-CALLS", new LispFunction(args => {
            if (args.Length != 0)
                throw new LispErrorException(new LispProgramError(
                    "%DOTNET-GENERAL-INVOKE-CALLS: takes no arguments"));
            return Fixnum.Make(System.Threading.Interlocked.Read(ref Runtime.GeneralInvokeCalls));
        }, "%DOTNET-GENERAL-INVOKE-CALLS", 0));

        // dotcl::%dotnet-generic-enumerable-hits: how many calls of a generic method over IEnumerable<T> with a value-type
        // array (Enumerable.Count(int[])) took the closed method an earlier call had made.
        RegisterDotcl("%DOTNET-GENERIC-ENUMERABLE-HITS", new LispFunction(args => {
            if (args.Length != 0)
                throw new LispErrorException(new LispProgramError(
                    "%DOTNET-GENERIC-ENUMERABLE-HITS: takes no arguments"));
            return Fixnum.Make(System.Threading.Interlocked.Read(ref Runtime.GenericEnumerableHits));
        }, "%DOTNET-GENERIC-ENUMERABLE-HITS", 0));

#if DOTCL_EMIT
        // dotcl::%ffi-string-arg-stats: (allocated . freed) -- string arguments of dotnet:%ffi-call copied to native memory
        // for a pointer parameter, and how many of those copies have been freed after their call.
        RegisterDotcl("%FFI-STRING-ARG-STATS", new LispFunction(args => {
            if (args.Length != 0)
                throw new LispErrorException(new LispProgramError(
                    "%FFI-STRING-ARG-STATS: takes no arguments"));
            return new Cons(Fixnum.Make(System.Threading.Interlocked.Read(ref NativeFFI.StringArgsAllocated)),
                            Fixnum.Make(System.Threading.Interlocked.Read(ref NativeFFI.StringArgsFreed)));
        }, "%FFI-STRING-ARG-STATS", 0));
#endif

        // dotcl:alloc-report: print per-type allocation counters. Only non-zero
        // when the runtime was started with DOTCL_ALLOC_PROF=1.
        RegisterDotcl("ALLOC-REPORT", new LispFunction(args => {
            var w = Runtime.GetStandardOutputWriter();
            if (!Diagnostics.AllocCounter.Enabled)
            {
                w.WriteLine(";; DOTCL_ALLOC_PROF=1 not set at startup; counters are off");
                w.Flush();
                return Nil.Instance;
            }
            var snap = Diagnostics.AllocCounter.Snapshot();
            long total = 0;
            foreach (var (_, c) in snap) total += c;
            w.WriteLine("| type                  |       count |  % |");
            w.WriteLine("|-----------------------|-------------|----|");
            foreach (var (t, c) in snap)
            {
                var pct = total > 0 ? (c * 100.0 / total) : 0.0;
                w.WriteLine($"| {t,-21} | {c,11:N0} | {pct,3:F0} |");
            }
            w.WriteLine($"| {"TOTAL",-21} | {total,11:N0} |    |");
            w.Flush();
            return Nil.Instance;
        }, "ALLOC-REPORT", 0).WithArgCount(0, 0));

        // dotcl:alloc-stacks: print the sampled allocation stacks collected for
        // the type named by DOTCL_ALLOC_STACK, most frequent first. Optional
        // argument limits how many stacks are printed (default 20).
        RegisterDotcl("ALLOC-STACKS", new LispFunction(args => {
            var w = Runtime.GetStandardOutputWriter();
            if (!Diagnostics.AllocCounter.Enabled ||
                Diagnostics.AllocCounter.StackType == null)
            {
                w.WriteLine(";; DOTCL_ALLOC_PROF=1 DOTCL_ALLOC_STACK=<type> not set at startup");
                w.Flush();
                return Nil.Instance;
            }
            var limit = args.Length > 0 && args[0] is Fixnum lim ? (int)lim.Value : 20;
            var snap = Diagnostics.AllocCounter.StackSnapshot();
            long total = 0;
            foreach (var (_, c) in snap) total += c;
            w.WriteLine($";; {Diagnostics.AllocCounter.StackType}: {total:N0} samples " +
                        $"(1 per {Diagnostics.AllocCounter.StackEvery:N0} allocations), " +
                        $"{snap.Count:N0} distinct stacks");
            int shown = 0;
            foreach (var (s, c) in snap)
            {
                if (shown++ >= limit) break;
                var pct = total > 0 ? (c * 100.0 / total) : 0.0;
                w.WriteLine($"{c,8:N0} {pct,5:F1}%  {s}");
            }
            w.Flush();
            return Nil.Instance;
        }, "ALLOC-STACKS", -1).WithArgCount(0, 1));

        // dotcl:stream-direct-char-writes: how many WRITE-CHAR calls on a string output stream went straight to its
        // builder (for tests; 0 for any other stream).
        RegisterDotcl("STREAM-DIRECT-CHAR-WRITES", new LispFunction(args => {
            return args[0] is LispStringOutputStream sso ? Fixnum.Make(sso.DirectCharWrites) : Fixnum.Make(0);
        }, "STREAM-DIRECT-CHAR-WRITES", 1).WithArgCount(1, 1));

        // dotcl:stream-multibyte-reads: how many READ-CHAR calls on a character file stream were answered by the
        // multi-byte fast path (for tests; 0 for a stream that has none).
        RegisterDotcl("STREAM-MULTIBYTE-READS", new LispFunction(args => {
            return args[0] is LispFileStream { InputReader: ByteTrackingReader btr }
                ? Fixnum.Make(btr.MultibyteFastHits) : Fixnum.Make(0);
        }, "STREAM-MULTIBYTE-READS", 1).WithArgCount(1, 1));

        // dotcl:stream-fast-reads: how many READ-CHAR / PEEK-CHAR calls on a character file stream took the plain
        // ASCII path (for tests; 0 for a stream that has none).
        RegisterDotcl("STREAM-FAST-READS", new LispFunction(args => {
            return args[0] is LispFileStream { InputReader: ByteTrackingReader btr }
                ? Fixnum.Make(btr.AsciiFastHits) : Fixnum.Make(0);
        }, "STREAM-FAST-READS", 1).WithArgCount(1, 1));

        // dotcl:stream-spanning-lines: READ-LINE calls on a character file stream that took the ASCII block path.
        RegisterDotcl("STREAM-SPANNING-LINES", new LispFunction(args => {
            return args[0] is LispFileStream { InputReader: ByteTrackingReader btr }
                ? Fixnum.Make(btr.SpanLineHits) : Fixnum.Make(0);
        }, "STREAM-SPANNING-LINES", 1).WithArgCount(1, 1));

        // dotcl:stream-fast-writes: how many WRITE-CHAR / TERPRI calls on a character file stream took the plain
        // path (for tests; 0 for a stream that has none).
        RegisterDotcl("STREAM-FAST-WRITES", new LispFunction(args => {
            return args[0] is LispFileStream { OutputWriter: ColumnStreamWriter csw }
                ? Fixnum.Make(csw.PlainHits) : Fixnum.Make(0);
        }, "STREAM-FAST-WRITES", 1).WithArgCount(1, 1));

        // dotcl:stream-fd: the operating system file descriptor behind a file stream (ECL EXT:FILE-STREAM-FD,
        // SBCL SB-SYS:FD-STREAM-FD): a fixnum on Unix, the OS handle value on Windows, NIL for a stream with no
        // .NET FileStream under it or one that is closed.
        RegisterDotcl("STREAM-FD", new LispFunction(args => StreamFd(args[0]), "STREAM-FD", 1).WithArgCount(1, 1),
            "The operating system file descriptor of a file stream, or NIL when it has none or is closed.");

        // dotcl:stream-flush-count: Flush calls on a character file stream's writer (for tests).
        RegisterDotcl("STREAM-FLUSH-COUNT", new LispFunction(args => {
            return args[0] is LispFileStream { OutputWriter: ColumnStreamWriter csw }
                ? Fixnum.Make(csw.FlushCount) : Fixnum.Make(0);
        }, "STREAM-FLUSH-COUNT", 1).WithArgCount(1, 1));

        // dotcl:sym-front-collision-bytes: bytes per Startup.Sym call over two names that share a front-cache pair
        // (for a test). Names are copies of "CAR" and "CDR" taken until their identity hashes pick the same pair.
        RegisterDotcl("SYM-FRONT-COLLISION-BYTES", new LispFunction(args => {
            string a = null!, b = null!;
            for (int i = 0; i < 200000; i++)
            {
                var x = new string("CAR".ToCharArray());
                var y = new string("CDR".ToCharArray());
                if ((System.Runtime.CompilerServices.RuntimeHelpers.GetHashCode(x) & 4095)
                    == (System.Runtime.CompilerServices.RuntimeHelpers.GetHashCode(y) & 4095))
                { a = x; b = y; break; }
            }
            if (a == null) return Nil.Instance;
            // Right answers first: both copies resolve to the symbols their names say, from either slot.
            for (int i = 0; i < 50; i++)
            {
                if (!ReferenceEquals(Startup.Sym(a), Startup.Sym("CAR")) || !ReferenceEquals(Startup.Sym(b), Startup.Sym("CDR"))
                    || !ReferenceEquals(Startup.Sym(a), Startup.Sym(a)))
                    return Fixnum.Make(-1);
            }
#if NETSTANDARD2_0
            return Nil.Instance;   // no per-thread allocation counter here
#else
            for (int i = 0; i < 100; i++) { Startup.Sym(a); Startup.Sym(b); }
            long before = GC.GetAllocatedBytesForCurrentThread();
            for (int i = 0; i < 10000; i++) { Startup.Sym(a); Startup.Sym(b); }
            long bytes = GC.GetAllocatedBytesForCurrentThread() - before;
            return Fixnum.Make(bytes);
#endif
        }, "SYM-FRONT-COLLISION-BYTES", 0).WithArgCount(0, 0));

        // dotcl:alloc-reset: zero all per-type counters.
        RegisterDotcl("ALLOC-RESET", new LispFunction(args => {
            Diagnostics.AllocCounter.Reset();
            return Nil.Instance;
        }, "ALLOC-RESET", 0).WithArgCount(0, 0));

        // dotcl:phase-report: where COMPILE-FILE's time went, slowest first.
        RegisterDotcl("PHASE-REPORT", new LispFunction(args => {
            var w = Runtime.GetStandardOutputWriter();
            if (!Diagnostics.PhaseTimer.Enabled)
            {
                w.WriteLine(";; DOTCL_PHASE_PROF=1 not set at startup; phase timers are off");
                w.Flush();
                return Nil.Instance;
            }
            var snap = Diagnostics.PhaseTimer.Snapshot();
            double total = 0;
            foreach (var (_, s, _) in snap) total += s;
            w.WriteLine("| phase     |    seconds |  % |      calls |");
            w.WriteLine("|-----------|------------|----|------------|");
            foreach (var (p, s, c) in snap)
            {
                var pct = total > 0 ? (s * 100.0 / total) : 0.0;
                w.WriteLine($"| {p,-9} | {s,10:F3} | {pct,3:F0} | {c,10:N0} |");
            }
            w.WriteLine($"| {"TOTAL",-9} | {total,10:F3} |    |            |");
            var passes = Diagnostics.PassTimer.Snapshot();
            if (passes.Count > 0)
            {
                double ptotal = 0;
                foreach (var p in passes) ptotal += p.Excl;
                w.WriteLine();
                w.WriteLine("| compiler stage              |  calls | exclusive s |  % | inclusive s |  max ms |");
                w.WriteLine("|-----------------------------|--------|-------------|----|-------------|---------|");
                foreach (var p in passes)
                    w.WriteLine($"| {p.Name,-27} | {p.Calls,6:N0} | {p.Excl,11:F3} | {(ptotal > 0 ? p.Excl * 100.0 / ptotal : 0),3:F0} | {p.Incl,11:F3} | {p.Max * 1000,7:F1} |");
                w.WriteLine($"| {"TOTAL",-27} |        | {ptotal,11:F3} |    |             |         |");
            }
            w.Flush();
            return Nil.Instance;
        }, "PHASE-REPORT", 0).WithArgCount(0, 0));

        RegisterDotcl("PHASE-RESET", new LispFunction(args => {
            Diagnostics.PhaseTimer.Reset();
            Diagnostics.PassTimer.Reset();
            return Nil.Instance;
        }, "PHASE-RESET", 0).WithArgCount(0, 0));

        // dotcl:%phase-time: charge a thunk's elapsed time to a named phase.
        // Lets the Lisp compiler mark its own phase boundaries; a no-op beyond
        // calling the thunk unless DOTCL_PHASE_PROF=1.
        // dotcl::%invoke-native-ret: call a function through the raw-return native
        // entry (long args in, long out), the way a compiled call site will once
        // those call sites exist. Diagnostic, not API: until the compiler emits
        // them, this is the only thing that reaches InvokeNativeRetN, and without
        // it the fallback arms would ship unexercised.
        RegisterDotclInternal("%INVOKE-NATIVE-RET", new LispFunction(args => {
            if (args.Length < 2 || args.Length > 5 || args[0] is not LispFunction fn)
                throw new LispErrorException(new LispProgramError(
                    "DOTCL::%INVOKE-NATIVE-RET: requires (function arg1 .. arg4)"));
            long Arg(int i) => args[i] is Fixnum f
                ? f.Value
                : throw new LispErrorException(new LispTypeError(
                      "DOTCL::%INVOKE-NATIVE-RET: arguments must be fixnums",
                      args[i], Sym("FIXNUM")));
            long r = args.Length switch
            {
                2 => fn.InvokeNativeRet1(Arg(1)),
                3 => fn.InvokeNativeRet2(Arg(1), Arg(2)),
                4 => fn.InvokeNativeRet3(Arg(1), Arg(2), Arg(3)),
                _ => fn.InvokeNativeRet4(Arg(1), Arg(2), Arg(3), Arg(4)),
            };
            return Fixnum.Make(r);
        }, "DOTCL::%INVOKE-NATIVE-RET", -1));

        // dotcl::%invoke-native: same, for the raw-argument entry (long args in,
        // LispObject out). Exercises the other fallback arm.
        RegisterDotclInternal("%INVOKE-NATIVE", new LispFunction(args => {
            if (args.Length < 2 || args.Length > 5 || args[0] is not LispFunction fn)
                throw new LispErrorException(new LispProgramError(
                    "DOTCL::%INVOKE-NATIVE: requires (function arg1 .. arg4)"));
            long Arg(int i) => args[i] is Fixnum f
                ? f.Value
                : throw new LispErrorException(new LispTypeError(
                      "DOTCL::%INVOKE-NATIVE: arguments must be fixnums",
                      args[i], Sym("FIXNUM")));
            return args.Length switch
            {
                2 => fn.InvokeNative1(Arg(1)),
                3 => fn.InvokeNative2(Arg(1), Arg(2)),
                4 => fn.InvokeNative3(Arg(1), Arg(2), Arg(3)),
                _ => fn.InvokeNative4(Arg(1), Arg(2), Arg(3), Arg(4)),
            };
        }, "DOTCL::%INVOKE-NATIVE", -1));

        // dotcl::%typed-entry-signature: the signature of a function's typed entry
        // ("LD>L": argument and result kinds, see TypedEntrySig), or NIL when it
        // has none. dotcl::%invoke-typed: call a function through that entry with
        // boxed arguments, or through its ordinary entry when it has none. Both
        // diagnostic, for tests that check the two entries agree.
        RegisterDotclInternal("%TYPED-ENTRY-SIGNATURE", new LispFunction(args => {
            if (args.Length != 1 || args[0] is not LispFunction fn)
                throw new LispErrorException(new LispProgramError(
                    "DOTCL::%TYPED-ENTRY-SIGNATURE: requires (function)"));
            int code = fn.TypedEntryCode;
            return code == 0 ? Nil.Instance : new LispString(Emitter.TypedEntrySig.FromCode(code));
        }, "DOTCL::%TYPED-ENTRY-SIGNATURE", 1));
        RegisterDotclInternal("%INVOKE-TYPED", new LispFunction(args => {
            if (args.Length < 1 || args[0] is not LispFunction fn)
                throw new LispErrorException(new LispProgramError(
                    "DOTCL::%INVOKE-TYPED: requires (function arg...)"));
            var rest = new LispObject[args.Length - 1];
            Array.Copy(args, 1, rest, 0, rest.Length);
            int code = fn.TypedEntryCode;
            var del = code == 0 ? null : fn.TypedEntryFor(code);
            if (del == null) return fn.Invoke(rest);
            var sig = Emitter.TypedEntrySig.FromCode(code);
            if (rest.Length != sig.Length - 2)
                throw new LispErrorException(new LispProgramError(
                    $"DOTCL::%INVOKE-TYPED: {sig} takes {sig.Length - 2} arguments"));
            return Emitter.TypedEntrySig.InvokeBoxed(fn, del, sig, rest);
        }, "DOTCL::%INVOKE-TYPED", -1));

        // The compiler's exclusive-time stage profiler (see PassTimer): (%pass-time name thunk) runs THUNK,
        // charging NAME; %pass-prof-enabled-p says whether DOTCL_PHASE_PROF=1 was set.
        RegisterDotclInternal("%PASS-PROF-ENABLED-P", new LispFunction(args =>
            Diagnostics.PassTimer.Enabled ? T.Instance : Nil.Instance, "DOTCL:%PASS-PROF-ENABLED-P", 0));
        RegisterDotclInternal("%PASS-TIME", new LispFunction(args => {
            if (args.Length != 2 || args[1] is not LispFunction thunk)
                throw new LispErrorException(new LispProgramError(
                    "DOTCL:%PASS-TIME: requires (name thunk)"));
            if (!Diagnostics.PassTimer.Enabled) return thunk.Invoke0();
            var name = args[0] is LispString ls ? ls.Value : args[0].ToString()!;
            return Diagnostics.PassTimer.Time(name, () => thunk.Invoke0());
        }, "DOTCL:%PASS-TIME", 2));

        RegisterDotclInternal("%PHASE-TIME", new LispFunction(args => {
            if (args.Length != 2 || args[1] is not LispFunction thunk)
                throw new LispErrorException(new LispProgramError(
                    "DOTCL:%PHASE-TIME: requires (name thunk)"));
            if (!Diagnostics.PhaseTimer.Enabled) return thunk.Invoke0();
            var name = args[0] is LispString ls ? ls.Value : args[0].ToString()!;
            return Diagnostics.PhaseTimer.Time(name, () => thunk.Invoke0());
        }, "DOTCL:%PHASE-TIME", 2));

        // dotcl:run-process: run external process, return (list exit-code stdout-string stderr-string).
        // Public API used by uiop:run-program in dotcl/asdf. Takes (exe args-list)
        // where args-list is a list of strings. No shell wrapping; caller decides.
        var runProcess = new LispFunction(args => {
            var exe = Runtime.StringValueOrNull(args[0]) ?? args[0].ToString();
            var argList = args.Length > 1 ? args[1] : Nil.Instance;
            var argStrings = new System.Collections.Generic.List<string>();
            var cur = argList;
            while (cur is Cons c) {
                argStrings.Add(Runtime.StringValueOrNull(c.Car) ?? c.Car.ToString());
                cur = c.Cdr;
            }
            // Built outside the try: an argument that cannot be passed safely to a
            // Windows batch file signals an error rather than a failed exit.
            var psi = LispProcess.MakeStartInfo(exe, argStrings);
            psi.RedirectStandardOutput = true;
            psi.RedirectStandardError = true;
            psi.UseShellExecute = false;
            psi.CreateNoWindow = true;
            // (run-process exe args :input nil): the child's standard input is closed at
            // once instead of inherited, so a child that reads it sees end of file.
            var closeInput = args.Length >= 4 && args[2] is Symbol ks && ks.Name == "INPUT"
                             && ReferenceEquals(args[3], Nil.Instance);
            if (closeInput) psi.RedirectStandardInput = true;
            try {
                using var proc = System.Diagnostics.Process.Start(psi)!;
                if (closeInput) proc.StandardInput.Close();
                // Read stdout and stderr concurrently to avoid pipe buffer deadlock
                var stdoutTask = proc.StandardOutput.ReadToEndAsync();
                var stderrTask = proc.StandardError.ReadToEndAsync();
                proc.WaitForExit();
                var stdout = stdoutTask.Result;
                var stderr = stderrTask.Result;
                return Runtime.List(new Fixnum(proc.ExitCode), new LispString(stdout), new LispString(stderr));
            } catch (System.Exception ex) {
                return Runtime.List(new Fixnum(1), new LispString(ex.Message), new LispString(""));
            }
        }).WithKeyArgs(1, 2, false, "INPUT");
        RegisterDotcl("RUN-PROCESS", runProcess);
        RegisterDotcl("%RUN-PROCESS", runProcess); // backward-compat alias

        // launch-process: streaming process handle for UIOP launch-program/process-info.
        // Unlike run-process (collect-all), this exposes the child's stdin/stdout/
        // stderr as live Lisp streams so the full run-program contract (incl. :input and
        // every output spec) can be built on UIOP's slurp-input-stream.
        //   (launch-process program arguments
        //      &key directory input output error environment
        //           if-input-does-not-exist if-output-exists if-error-output-exists
        //           external-format) -> #<PROCESS>
        // Each of input/output/error is :stream (default), a pathname (file
        // redirection), nil (EOF / discard), t/:inherit (inherit parent handle),
        // or any other Lisp stream, which a thread copies to or from the pipe
        // (as sb-ext:run-program does). :error :output sends stderr where stdout goes.
        // :environment follows sb-ext:run-program: a list of "VAR=value" strings
        // that REPLACES the child's entire environment; omit the key to inherit
        // the parent's environment (an explicit nil means an empty environment).
        // :external-format (any designator OPEN accepts, e.g. :cp932) is the
        // encoding of all three pipes, and of the files they are redirected to, as
        // in uiop:run-program. Omitted, nil or :default keeps the .NET default:
        // the console output code page, which is UTF-8 once dotcl has set it at
        // startup (and UTF-8 elsewhere).
        // All the file/null plumbing lives in LispProcess.Launch so the UIOP
        // #+dotcl branch stays small.
        RegisterDotcl("LAUNCH-PROCESS", new LispFunction(args => {
            var program = Runtime.StringValueOrNull(args[0]) ?? args[0].ToString();
            var argStrings = new System.Collections.Generic.List<string>();
            var cur = args.Length > 1 ? args[1] : (LispObject)Nil.Instance;
            while (cur is Cons c) {
                argStrings.Add(Runtime.StringValueOrNull(c.Car) ?? c.Car.ToString());
                cur = c.Cdr;
            }
            LispObject input = Keyword("STREAM"), output = Keyword("STREAM"), error = Keyword("STREAM");
            LispObject directory = Nil.Instance, environment = Nil.Instance;
            LispObject ifInputDne = Keyword("ERROR"),
                       ifOutputExists = Keyword("SUPERSEDE"),
                       ifErrorExists = Keyword("SUPERSEDE");
            // First-wins per target: UIOP's launch-program apply passes the
            // normalized specs explicitly, then appends the original `keys` plist,
            // so the same keyword can appear twice: the first (normalized) must win.
            // Accept upstream's :error/:if-error-exists names and their
            // :error-output/:if-error-output-exists aliases. :element-type
            // (unsigned-byte 8) makes the :stream targets byte streams. Other
            // keywords (UIOP's :wait) need :allow-other-keys, which UIOP passes.
            bool haveIn = false, haveOut = false, haveErr = false, haveDir = false,
                 haveIfIn = false, haveIfOut = false, haveIfErr = false, haveEnv = false,
                 haveEf = false, haveEt = false;
            LispObject externalFormat = Nil.Instance, elementType = Nil.Instance;
            for (int i = 2; i + 1 < args.Length; i += 2) {
                if (args[i] is not Symbol k) continue;
                var v = args[i + 1];
                if (!haveDir && k == Keyword("DIRECTORY")) { directory = v; haveDir = true; }
                else if (!haveEnv && k == Keyword("ENVIRONMENT")) { environment = v; haveEnv = true; }
                else if (!haveEf && k == Keyword("EXTERNAL-FORMAT")) { externalFormat = v; haveEf = true; }
                else if (!haveEt && k == Keyword("ELEMENT-TYPE")) { elementType = v; haveEt = true; }
                else if (!haveIn && k == Keyword("INPUT")) { input = v; haveIn = true; }
                else if (!haveOut && k == Keyword("OUTPUT")) { output = v; haveOut = true; }
                else if (!haveErr && (k == Keyword("ERROR") || k == Keyword("ERROR-OUTPUT"))) { error = v; haveErr = true; }
                else if (!haveIfIn && k == Keyword("IF-INPUT-DOES-NOT-EXIST")) { ifInputDne = v; haveIfIn = true; }
                else if (!haveIfOut && k == Keyword("IF-OUTPUT-EXISTS")) { ifOutputExists = v; haveIfOut = true; }
                else if (!haveIfErr && (k == Keyword("IF-ERROR-EXISTS") || k == Keyword("IF-ERROR-OUTPUT-EXISTS"))) { ifErrorExists = v; haveIfErr = true; }
            }
            string? dir = directory is LispPathname dp ? dp.ToNamestring()
                : Runtime.StringValueOrNull(directory) is { Length: > 0 } ds ? ds : null;
            System.Collections.Generic.List<string>? env = null;
            if (haveEnv)
            {
                env = new System.Collections.Generic.List<string>();
                var ec = environment;
                while (ec is Cons envCons) {
                    env.Add(Runtime.StringValueOrNull(envCons.Car) ?? envCons.Car.ToString());
                    ec = envCons.Cdr;
                }
            }
            var encoding = externalFormat is Nil
                ? null : Runtime.ParseExternalFormat(externalFormat, "LAUNCH-PROCESS");
            // Octets only: (unsigned-byte 8) or a type that means the same.
            bool binary = elementType is Cons et && et.Car is Symbol etSym
                && etSym.Name == "UNSIGNED-BYTE" && et.Cdr is Cons etArg
                && etArg.Car is Fixnum etBits && etBits.Value == 8;
            LispObject onExit = Nil.Instance;
            for (int i = 2; i + 1 < args.Length; i += 2)
                if (args[i] == Keyword("ON-EXIT")) { onExit = args[i + 1]; break; }
            if (onExit is not Nil && onExit is not LispFunction
                && !(onExit is Symbol { Function: LispFunction }))
                throw new LispErrorException(new LispTypeError(
                    "LAUNCH-PROCESS: :ON-EXIT is not a function", onExit, Sym("FUNCTION")));
            var launched = LispProcess.Launch(program, argStrings, dir, input, output, error,
                                      ifInputDne, ifOutputExists, ifErrorExists, env, encoding, binary);
            if (onExit is not Nil) launched.OnExit(onExit);
            return launched;
        }).WithKeyArgs(1, 2, false, "DIRECTORY", "ENVIRONMENT", "INPUT", "OUTPUT", "ERROR",
            "IF-INPUT-DOES-NOT-EXIST", "IF-OUTPUT-EXISTS", "IF-ERROR-EXISTS", "EXTERNAL-FORMAT",
            "ELEMENT-TYPE", "ERROR-OUTPUT", "IF-ERROR-OUTPUT-EXISTS", "ON-EXIT"));
        RegisterDotcl("PROCESS-INPUT", new LispFunction(args =>
            args[0] is LispProcess p ? p.InputStream
            : throw new LispErrorException(new LispTypeError("PROCESS-INPUT: not a process", args[0]))).WithArgCount(1, 1));
        RegisterDotcl("PROCESS-OUTPUT", new LispFunction(args =>
            args[0] is LispProcess p ? p.OutputStream
            : throw new LispErrorException(new LispTypeError("PROCESS-OUTPUT: not a process", args[0]))).WithArgCount(1, 1));
        RegisterDotcl("PROCESS-ERROR", new LispFunction(args =>
            args[0] is LispProcess p ? p.ErrorStream
            : throw new LispErrorException(new LispTypeError("PROCESS-ERROR: not a process", args[0]))).WithArgCount(1, 1));
        RegisterDotcl("PROCESS-PID", new LispFunction(args =>
            args[0] is LispProcess p ? (LispObject)new Fixnum(p.Process.Id)
            : throw new LispErrorException(new LispTypeError("PROCESS-PID: not a process", args[0]))).WithArgCount(1, 1));
        // process-wait: block until exit (and until redirection helpers finish
        // copying, so file output is fully written), return exit code (fixnum).
        RegisterDotcl("PROCESS-WAIT", new LispFunction(args => {
            if (args[0] is not LispProcess p)
                throw new LispErrorException(new LispTypeError("PROCESS-WAIT: not a process", args[0]));
            return new Fixnum(p.Wait());
        }).WithArgCount(1, 1));
        // process-alive-p: T while running, NIL once exited.
        RegisterDotcl("PROCESS-ALIVE-P", new LispFunction(args =>
            args[0] is LispProcess p
                ? (p.Process.HasExited ? (LispObject)Nil.Instance : T.Instance)
                : throw new LispErrorException(new LispTypeError("PROCESS-ALIVE-P: not a process", args[0]))).WithArgCount(1, 1));
        // process-exit-code: fixnum if exited, NIL if still running.
        RegisterDotcl("PROCESS-EXIT-CODE", new LispFunction(args => {
            if (args[0] is not LispProcess p)
                throw new LispErrorException(new LispTypeError("PROCESS-EXIT-CODE: not a process", args[0]));
            return p.Process.HasExited ? (LispObject)new Fixnum(p.Process.ExitCode) : Nil.Instance;
        }).WithArgCount(1, 1));
        // process-kill: stop the process (and its tree); returns NIL. With no signal the process is
        // asked to stop with SIGTERM (so it can clean up, and exits with 143 as under SBCL's
        // UIOP:TERMINATE-PROCESS) and killed if it is still there 3 seconds later; Windows has no such
        // signal and kills at once. A signal of :KILL or 9 kills at once; any other signal (a number, or
        // :TERM :INT :HUP :QUIT) is sent to the process group as it is.
        RegisterDotcl("PROCESS-KILL", new LispFunction(args => {
            if (args[0] is not LispProcess p)
                throw new LispErrorException(new LispTypeError("PROCESS-KILL: not a process", args[0]));
            int? signal = null;
            if (args.Length > 1 && args[1] is not Nil)
            {
                signal = args[1] switch
                {
                    Fixnum f => (int)f.Value,
                    Symbol s => s.Name switch
                    {
                        "KILL" => 9, "TERM" => 15, "INT" => 2, "HUP" => 1, "QUIT" => 3,
                        _ => throw new LispErrorException(new LispTypeError("PROCESS-KILL: unknown signal", args[1])),
                    },
                    _ => throw new LispErrorException(new LispTypeError("PROCESS-KILL: signal is a number or a keyword", args[1])),
                };
            }
            try
            {
                if (!p.Process.HasExited)
                {
                    if (signal == null) p.Process.Terminate();
                    else if (signal == 9) p.Process.Kill();
                    else p.Process.Signal(signal.Value);
                }
            }
            catch { }
            return Nil.Instance;
        }).WithArgCount(1, 2));

        // precompiled-only toggle: when set, runtime code generation
        // (eval/compile, define-class, FFI) throws. Mirrors DotclHost.PrecompiledOnly.
        RegisterDotcl("PRECOMPILED-ONLY", new LispFunction(args => {
            if (args.Length > 0)
                Emitter.CilAssembler.PrecompiledOnly = args[0] is not Nil;
            return Emitter.CilAssembler.PrecompiledOnly ? (LispObject)T.Instance : Nil.Instance;
        }).WithArgCount(0, 1));

        // Threading primitives: public dotcl: API backed by Runtime.Thread.cs.
        // bordeaux-threads impl-dotcl.lisp delegates to these.
        RegisterDotcl("DELETE-DIRECTORY",
            new LispFunction(Runtime.DeleteDirectoryFn, "DELETE-DIRECTORY", -1).WithKeyArgs(1, 1, false, "RECURSIVE"),
            "Delete the directory PATHSPEC names (in file or directory form). Unless RECURSIVE is true the directory must be empty. Signals FILE-ERROR when there is no directory there, when it is not empty, or when it cannot be deleted. Returns the directory's pathname in directory form.");
        RegisterDotcl("MAKE-THREAD",
            new LispFunction(Runtime.MakeThread, "MAKE-THREAD", -1).WithKeyArgs(1, 1, false, "NAME"));
        RegisterDotcl("CURRENT-THREAD",
            new LispFunction(Runtime.CurrentThread, "CURRENT-THREAD", 0).WithArgCount(0, 0));
        RegisterDotcl("THREADP",
            new LispFunction(Runtime.Threadp, "THREADP", 1).WithArgCount(1, 1));
        RegisterDotcl("THREAD-NAME",
            new LispFunction(Runtime.ThreadName, "THREAD-NAME", 1));
        RegisterDotcl("THREAD-ALIVE-P",
            new LispFunction(Runtime.ThreadAliveP, "THREAD-ALIVE-P", 1));
        RegisterDotcl("THREAD-OBJECT",
            new LispFunction(Runtime.ThreadObject, "THREAD-OBJECT", 1));
        RegisterDotcl("THREAD-JOIN",
            new LispFunction(Runtime.ThreadJoin, "THREAD-JOIN", 1));
        RegisterDotcl("THREAD-YIELD",
            new LispFunction(Runtime.ThreadYield, "THREAD-YIELD", 0).WithArgCount(0, 0));
        RegisterDotcl("DESTROY-THREAD",
            new LispFunction(Runtime.DestroyThread, "DESTROY-THREAD", 1));
        RegisterDotcl("INTERRUPT-THREAD",
            new LispFunction(Runtime.InterruptThread, "INTERRUPT-THREAD", 2));
        RegisterDotcl("VALID-TYPE-SPECIFIER-P",
            new LispFunction(Runtime.ValidTypeSpecifierP, "VALID-TYPE-SPECIFIER-P", 1).WithArgCount(1, 1));
        RegisterDotcl("KNOWN-TYPE-NAME-P",
            new LispFunction(Runtime.KnownTypeNameP, "KNOWN-TYPE-NAME-P", 1).WithArgCount(1, 1));
        // DEFTYPE expansion, the MACROEXPAND-1 / MACROEXPAND of type specifiers:
        // (values expansion expandedp). Portability layers such as
        // introspect-environment look for these in the implementation's
        // extension package (SB-EXT on SBCL, EXT on Clasp).
        RegisterDotcl("TYPEXPAND-1",
            new LispFunction(Runtime.TypexpandOne, "TYPEXPAND-1", -1));
        RegisterDotcl("TYPEXPAND",
            new LispFunction(Runtime.Typexpand, "TYPEXPAND", -1));
        // Two predicates the compiler asks about a symbol's proclamations. They
        // live in DOTCL beside KNOWN-TYPE-NAME-P because the compiler reaches
        // them the same way: a load-time FIND-SYMBOL probe, so the source also
        // compiles on the SBCL cross-compile host, which has no DOTCL package.
        RegisterDotcl("DECLARATION-NAME-P",
            new LispFunction(args =>
                args[0] is Symbol s && s.IsDeclarationName ? (LispObject)T.Instance : Nil.Instance,
                "DECLARATION-NAME-P", 1).WithArgCount(1, 1));
        RegisterDotcl("WATCH-FDEFINITION",
            new LispFunction(FunctionWatch.Watch, "WATCH-FDEFINITION", 2),
            "(dotcl:watch-fdefinition symbol function): call FUNCTION with SYMBOL and its new global function definition (NIL when removed) after each change to it; FUNCTION NIL stops watching.");
        // (dotcl::%set-proclaimed-inlinep symbol notinline-p inline-p): put back
        // the proclamations PROCLAIM changed; there is no standard way back to
        // neither.
        RegisterDotclInternal("%SET-PROCLAIMED-INLINEP",
            new LispFunction(args =>
            {
                var s = (Symbol)args[0];
                s.IsNotinlineProclaimed = args[1] is not Nil;
                s.IsInlineProclaimed = args[2] is not Nil;
                return args[0];
            }, "%SET-PROCLAIMED-INLINEP", 3));
        RegisterDotcl("GLOBAL-NOTINLINE-P",
            new LispFunction(args =>
                (args[0] is Symbol s ? s.IsNotinlineProclaimed
                 : Runtime.SetfNameTarget(args[0]) is Symbol t && t.IsSetfNotinlineProclaimed)
                    ? (LispObject)T.Instance : Nil.Instance,
                "GLOBAL-NOTINLINE-P", 1).WithArgCount(1, 1));
        RegisterDotcl("GLOBAL-INLINE-P",
            new LispFunction(args =>
                (args[0] is Symbol s ? s.IsInlineProclaimed
                 : Runtime.SetfNameTarget(args[0]) is Symbol t && t.IsSetfInlineProclaimed)
                    ? (LispObject)T.Instance : Nil.Instance,
                "GLOBAL-INLINE-P", 1).WithArgCount(1, 1));
        RegisterDotcl("FUNCTION-NAME",
            new LispFunction(args => Runtime.FunctionNameOf(args[0]),
                             "FUNCTION-NAME", 1).WithArgCount(1, 1));
        RegisterDotcl("FUNCTION-LAMBDA-LIST",
            new LispFunction(args => Runtime.FunctionLambdaList(args[0]),
                             "FUNCTION-LAMBDA-LIST", 1).WithArgCount(1, 1));
        RegisterDotcl("ALL-THREADS",
            new LispFunction(Runtime.AllThreads, "ALL-THREADS", 0).WithArgCount(0, 0));
        RegisterDotcl("MAKE-LOCK",
            new LispFunction(Runtime.MakeLock, "MAKE-LOCK", -1).WithArgCount(0, 1));
        var acquireLockFn = new LispFunction(Runtime.AcquireLock, "ACQUIRE-LOCK", -1);
        acquireLockFn.SetDirectDelegate((Func<LispObject, LispObject>)Runtime.AcquireLock1);
        RegisterDotcl("ACQUIRE-LOCK", acquireLockFn);
        var releaseLockFn = new LispFunction(Runtime.ReleaseLock, "RELEASE-LOCK", 1);
        releaseLockFn.SetDirectDelegate((Func<LispObject, LispObject>)Runtime.ReleaseLock1);
        RegisterDotcl("RELEASE-LOCK", releaseLockFn);
        RegisterDotcl("LOCKP",
            new LispFunction(args => args.Length > 0 && args[0] is LispLock
                ? (LispObject)T.Instance : Nil.Instance, "LOCKP", 1).WithArgCount(1, 1));
        RegisterDotcl("MAKE-RECURSIVE-LOCK",
            new LispFunction(Runtime.MakeRecursiveLock, "MAKE-RECURSIVE-LOCK", -1).WithArgCount(0, 1));
        RegisterDotcl("RECURSIVE-LOCK-P",
            new LispFunction(args => args.Length > 0 && args[0] is LispLock lk && lk.Recursive
                ? (LispObject)T.Instance : Nil.Instance, "RECURSIVE-LOCK-P", 1).WithArgCount(1, 1));
        RegisterDotcl("CONDITION-VARIABLE-P",
            new LispFunction(args => args.Length > 0 && args[0] is LispConditionVariable
                ? (LispObject)T.Instance : Nil.Instance, "CONDITION-VARIABLE-P", 1).WithArgCount(1, 1));
        RegisterDotcl("MAKE-CONDITION-VARIABLE",
            new LispFunction(Runtime.MakeConditionVariable, "MAKE-CONDITION-VARIABLE", -1).WithKeyArgs(0, 0, false, "NAME"));
        RegisterDotcl("CONDITION-WAIT",
            new LispFunction(Runtime.ConditionWait, "CONDITION-WAIT", -1).WithKeyArgs(2, 2, false, "TIMEOUT"));
        RegisterDotcl("CONDITION-NOTIFY",
            new LispFunction(Runtime.ConditionNotify, "CONDITION-NOTIFY", 1));
        RegisterDotcl("CONDITION-BROADCAST",
            new LispFunction(Runtime.ConditionBroadcast, "CONDITION-BROADCAST", 1));
        RegisterDotcl("MAKE-SEMAPHORE",
            new LispFunction(Runtime.MakeSemaphore, "MAKE-SEMAPHORE", -1).WithKeyArgs(0, 0, false, "NAME", "COUNT"));
        RegisterDotcl("SEMAPHORE-P",
            new LispFunction(args => args.Length > 0 && args[0] is LispSemaphore
                ? (LispObject)T.Instance : Nil.Instance, "SEMAPHORE-P", 1).WithArgCount(1, 1));
        RegisterDotcl("SIGNAL-SEMAPHORE",
            new LispFunction(Runtime.SignalSemaphore, "SIGNAL-SEMAPHORE", -1));
        RegisterDotcl("WAIT-ON-SEMAPHORE",
            new LispFunction(Runtime.WaitOnSemaphore, "WAIT-ON-SEMAPHORE", -1).WithKeyArgs(1, 1, false, "TIMEOUT"));

        // Opt into concurrent eval (drop the process-wide _evalLock). Default is
        // serialized/safe; hosts that call compiled functions from many threads
        // (e.g. a probe/REPL on a multi-threaded service) can turn it off.
        RegisterDotcl("SET-PARALLEL-EVAL",
            new LispFunction(args => {
                Runtime.SerializeEval = args.Length == 0 || args[0] is Nil;
                return args.Length > 0 && args[0] is not Nil ? (LispObject)T.Instance : Nil.Instance;
            }, "SET-PARALLEL-EVAL", -1).WithArgCount(0, 1));
        RegisterDotcl("PARALLEL-EVAL-P",
            new LispFunction(_ => Runtime.SerializeEval ? Nil.Instance : (LispObject)T.Instance,
                "PARALLEL-EVAL-P", 0).WithArgCount(0, 0));

        // Atomic single-cell primitives (Interlocked-backed). Concurrency layer
        // alongside MAKE-LOCK; bordeaux-threads' atomic-integer backs its counter
        // with one of these for lock-free compare-and-swap / incf / decf.
        RegisterDotcl("MAKE-ATOMIC-LONG",
            new LispFunction(Runtime.MakeAtomicLong, "MAKE-ATOMIC-LONG", -1).WithArgCount(0, 1));
        RegisterDotcl("ATOMIC-LONG-P",
            new LispFunction(args => args.Length > 0 && args[0] is LispAtomicLong
                ? (LispObject)T.Instance : Nil.Instance, "ATOMIC-LONG-P", 1).WithArgCount(1, 1));
        RegisterDotcl("ATOMIC-LONG-VALUE",
            new LispFunction(Runtime.AtomicLongValue, "ATOMIC-LONG-VALUE", 1).WithArgCount(1, 1));
        RegisterDotcl("SET-ATOMIC-LONG-VALUE",
            new LispFunction(Runtime.SetAtomicLongValue, "SET-ATOMIC-LONG-VALUE", 2).WithArgCount(2, 2));
        RegisterDotcl("ATOMIC-LONG-CAS",
            new LispFunction(Runtime.AtomicLongCas, "ATOMIC-LONG-CAS", 3).WithArgCount(3, 3));
        var atomicIncfFn = new LispFunction(Runtime.AtomicLongIncf, "ATOMIC-LONG-INCF", -1).WithArgCount(1, 2);
        atomicIncfFn.SetDirectDelegate((Func<LispObject, LispObject>)Runtime.AtomicLongIncf1);
        atomicIncfFn.SetDirectDelegate((Func<LispObject, LispObject, LispObject>)Runtime.AtomicLongIncf2);
        RegisterDotcl("ATOMIC-LONG-INCF", atomicIncfFn);
        var atomicDecfFn = new LispFunction(Runtime.AtomicLongDecf, "ATOMIC-LONG-DECF", -1).WithArgCount(1, 2);
        atomicDecfFn.SetDirectDelegate((Func<LispObject, LispObject>)Runtime.AtomicLongDecf1);
        atomicDecfFn.SetDirectDelegate((Func<LispObject, LispObject, LispObject>)Runtime.AtomicLongDecf2);
        RegisterDotcl("ATOMIC-LONG-DECF", atomicDecfFn);

        // Assembly/native resolver registration. The Default ALC's Resolving /
        // ResolvingUnmanagedDll hooks consult these tables, so a contrib (e.g.
        // the dotnet-nuget contrib, reading project.assets.json after `dotnet restore`) can teach
        // the runtime exact version-unified managed paths and RID-specific native
        // paths without baking NuGet logic into the runtime. (name path) -> path.
        RegisterDotcl("REGISTER-ASSEMBLY-PATH", new LispFunction(args =>
        {
            if (args.Length != 2) throw new LispErrorException(new LispProgramError(
                "REGISTER-ASSEMBLY-PATH: requires (name path)"));
            var path = Runtime.AsStringDesignator(args[1], "REGISTER-ASSEMBLY-PATH");
            Runtime.RegisterAssemblyPath(Runtime.AsStringDesignator(args[0], "REGISTER-ASSEMBLY-PATH"), path);
            return new LispString(path);
        }, "REGISTER-ASSEMBLY-PATH", 2));
        RegisterDotcl("REGISTER-NATIVE-PATH", new LispFunction(args =>
        {
            if (args.Length != 2) throw new LispErrorException(new LispProgramError(
                "REGISTER-NATIVE-PATH: requires (name path)"));
            var path = Runtime.AsStringDesignator(args[1], "REGISTER-NATIVE-PATH");
            Runtime.RegisterNativePath(Runtime.AsStringDesignator(args[0], "REGISTER-NATIVE-PATH"), path);
            return new LispString(path);
        }, "REGISTER-NATIVE-PATH", 2));

        RegisterDotclInternal("%ROTATE-BYTE", new LispFunction(args =>
            args.Length == 3 ? Runtime.RotateByte(args[0], args[1], args[2])
                : throw new LispErrorException(new LispProgramError("%ROTATE-BYTE: requires 3 arguments")),
            "DOTCL:%ROTATE-BYTE", 3));
        RegisterDotclInternal("%SIMD-INSTALL", new LispFunction(args =>
            args.Length == 1 ? SimdTable.Install(args[0])
                : throw new LispErrorException(new LispProgramError("%SIMD-INSTALL: requires 1 argument")),
            "DOTCL:%SIMD-INSTALL", 1));
        RegisterDotclInternal("%SIMD-FORCE-SCALAR", new LispFunction(args =>
        {
            bool old = SimdOps.ForceScalar;
            SimdOps.ForceScalar = args.Length == 1 && args[0] is not Nil;
            return old ? T.Instance : Nil.Instance;
        }, "DOTCL:%SIMD-FORCE-SCALAR", 1));
        RegisterDotclInternal("%SIMD-TYPE-NAMES", new LispFunction(args => SimdTable.TypeNames(),
            "DOTCL:%SIMD-TYPE-NAMES", 0));

        // REPL readline hook: set by (dotcl-repl:enable)
        RegisterDotclInternal("%SET-REPL-READLINE-HOOK", new LispFunction(args =>
        {
            if (args.Length != 1)
                throw new LispErrorException(new LispProgramError(
                    "DOTCL:%SET-REPL-READLINE-HOOK: requires 1 argument"));
            ReadlineHook = args[0] is Nil ? null : args[0] as LispFunction;
            return args[0];
        }, "DOTCL:%SET-REPL-READLINE-HOOK", 1));

        // Debugger read hook: set by (dotcl-repl:enable)
        RegisterDotclInternal("%SET-DEBUGGER-READ-HOOK", new LispFunction(args =>
        {
            if (args.Length != 1)
                throw new LispErrorException(new LispProgramError(
                    "DOTCL:%SET-DEBUGGER-READ-HOOK: requires 1 argument"));
            DebuggerReadHook = args[0] is Nil ? null : args[0] as LispFunction;
            return args[0];
        }, "DOTCL:%SET-DEBUGGER-READ-HOOK", 1));

        // REPL colour, for the line editor's own prompts and messages and for
        // the tests. (%REPL-PAINT role text &optional target): ROLE a keyword
        // (:prompt :debugger :shell :result :warning :error :selected
        // :location :match :string :comment :keyword), TARGET :output
        // (the default) or :error to paint as that stream is painted, a stream
        // to paint as it is painted (never, unless it is the process's own
        // standard output or error), or T / NIL to paint or not regardless.
        RegisterDotclInternal("%REPL-PAINT", new LispFunction(args =>
        {
            if (args.Length < 2 || args.Length > 3)
                throw new LispErrorException(new LispProgramError(
                    "DOTCL:%REPL-PAINT: requires (role text &optional target)"));
            var role = args[0] is Symbol rs ? rs.Name : Runtime.AsStringDesignator(args[0], "%REPL-PAINT");
            var text = Runtime.AsStringDesignator(args[1], "%REPL-PAINT");
            var target = args.Length > 2 ? args[2] : null;
            role = role.ToUpperInvariant();
            // A stream is painted only when it is the process's own standard
            // output or standard error, so text going to a string or a file
            // stays plain.
            bool enabled;
            if (target == null) enabled = ReplColor.OutOn;
            else if (target is Nil) enabled = false;
            else if (target is T) enabled = true;
            else if (target is Symbol ts)
                enabled = ts.Name == "ERROR" ? ReplColor.ErrOn : ReplColor.OutOn;
            else
                return new LispString(ReplColor.ForStream(role, text, target));
            return new LispString(ReplColor.Paint(role, text, enabled));
        }, "DOTCL:%REPL-PAINT", -1));

        // (%REPL-SET-COLORS spec): apply SPEC, in the form of DOTCL_COLORS, on
        // top of the colours in effect. Returns NIL.
        RegisterDotclInternal("%REPL-SET-COLORS", new LispFunction(args =>
        {
            if (args.Length != 1)
                throw new LispErrorException(new LispProgramError(
                    "DOTCL:%REPL-SET-COLORS: requires 1 argument"));
            ReplColor.SetColors(Runtime.AsStringDesignator(args[0], "%REPL-SET-COLORS"));
            return Nil.Instance;
        }, "DOTCL:%REPL-SET-COLORS", 1));

        // (%REPL-COLOR-DECISION mode no-color term terminal-p): the decision
        // --color makes for one stream, as a pure function. MODE is "auto",
        // "always" or "never"; NO-COLOR and TERM are the variables' values or
        // NIL when unset.
        RegisterDotclInternal("%REPL-COLOR-DECISION", new LispFunction(args =>
        {
            if (args.Length != 4)
                throw new LispErrorException(new LispProgramError(
                    "DOTCL:%REPL-COLOR-DECISION: requires (mode no-color term terminal-p)"));
            var modeText = Runtime.AsStringDesignator(args[0], "%REPL-COLOR-DECISION");
            var mode = ReplColor.ParseMode(modeText.ToLowerInvariant())
                ?? throw new LispErrorException(new LispError(
                    $"%REPL-COLOR-DECISION: not a colour mode: {modeText}"));
            string? noColor = args[1] is Nil ? null : Runtime.AsStringDesignator(args[1], "%REPL-COLOR-DECISION");
            string? term = args[2] is Nil ? null : Runtime.AsStringDesignator(args[2], "%REPL-COLOR-DECISION");
            return ReplColor.Decide(mode, noColor, term, args[3] is not Nil) ? T.Instance : Nil.Instance;
        }, "DOTCL:%REPL-COLOR-DECISION", 4));

        // (%REPL-RUN output error-output color-p readline debugger-read): run
        // the REPL on this thread, reading through READLINE (and the debugger
        // through DEBUGGER-READ, or NIL) and writing to the two streams, until
        // the end of input. For dotcl-repl:run-repl.
        RegisterDotclInternal("%REPL-RUN", new LispFunction(args =>
        {
            if (args.Length != 5 || args[3] is not LispFunction readline)
                throw new LispErrorException(new LispProgramError(
                    "DOTCL:%REPL-RUN: requires (output error-output color-p readline debugger-read)"));
            ReplLoop.RunHosted(args[0], args[1], args[2] is not Nil, readline, args[4] as LispFunction);
            return Nil.Instance;
        }, "DOTCL:%REPL-RUN", 5));

        RegisterDotclInternal("%RECEIVE-PENDING-INTERRUPT", new LispFunction(args =>
        {
            ConditionSystem.ReceivePendingInterrupt();
            return Nil.Instance;
        }, "DOTCL:%RECEIVE-PENDING-INTERRUPT", 0));

        // (%INTERACTIVE-INTERRUPT): what Ctrl+C does at a safepoint, for a
        // function handed to INTERRUPT-THREAD.
        RegisterDotclInternal("%INTERACTIVE-INTERRUPT", new LispFunction(args =>
            ConditionSystem.Error(new LispInteractiveInterrupt()),
            "DOTCL:%INTERACTIVE-INTERRUPT", 0));

        // (%REPL-LINE-EDITING-DECISION pref term input-terminal-p output-terminal-p):
        // whether the REPL reads through the line editor, as a pure function.
        // PREF is :AUTO, T (--readline) or NIL (--no-readline); TERM is the
        // variable's value or NIL when unset. The editor's menus ask it with
        // :AUTO, so they are off wherever the editor would be.
        RegisterDotclInternal("%REPL-LINE-EDITING-DECISION", new LispFunction(args =>
        {
            if (args.Length != 4)
                throw new LispErrorException(new LispProgramError(
                    "DOTCL:%REPL-LINE-EDITING-DECISION: requires (pref term input-terminal-p output-terminal-p)"));
            bool? pref = args[0] is Nil ? false
                : args[0] is Symbol ps && ps.Name == "AUTO" ? null
                : true;
            string? term = args[1] is Nil ? null : Runtime.AsStringDesignator(args[1], "%REPL-LINE-EDITING-DECISION");
            return ReplTerminal.LineEditing(pref, term, args[2] is not Nil, args[3] is not Nil)
                ? T.Instance : Nil.Instance;
        }, "DOTCL:%REPL-LINE-EDITING-DECISION", 4));

        // HTTP(S) GET to a file. Transport only: the caller resolves any
        // credentials and passes them as headers, so nothing here knows about a
        // particular host. Wrapped in Lisp by the bundled quicklisp's https
        // fetcher; kept internal until a second consumer justifies a public name.
        RegisterDotclInternal("%HTTP-FETCH",
            new LispFunction(DotclHttp.Fetch, "DOTCL:%HTTP-FETCH", 4));

        // Non-blocking async/await primitives (step B). The (async ...) macro
        // CPS-transforms its body into a chain of these. Internal (%-prefixed).
        RegisterDotclInternal("%ASYNC-BIND",
            new LispFunction(Runtime.AsyncBind, "DOTCL:%ASYNC-BIND", 2));
        RegisterDotclInternal("%ASYNC-RETURN",
            new LispFunction(Runtime.AsyncReturn, "DOTCL:%ASYNC-RETURN", 1));
        RegisterDotclInternal("%ASYNC-RETURN-MV",
            new LispFunction(Runtime.AsyncReturnMv, "DOTCL:%ASYNC-RETURN-MV", 1));
        // handler-bind inside (async ...): establish the cluster, run the CPS body
        // thunk (whose first %async-bind snapshots the cluster so continuations keep
        // it), pop. Reuses the tree-walk CallWithHandlerCluster (push/thunk/pop).
        RegisterDotclInternal("%ASYNC-WITH-HANDLERS",
            new LispFunction(Runtime.CallWithHandlerCluster, "DOTCL:%ASYNC-WITH-HANDLERS", 2));
        RegisterDotclInternal("%ASYNC-UNWIND-PROTECT",
            new LispFunction(Runtime.AsyncUnwindProtect, "DOTCL:%ASYNC-UNWIND-PROTECT", 2));
        RegisterDotclInternal("%ASYNC-TRY",
            new LispFunction(Runtime.AsyncTry, "DOTCL:%ASYNC-TRY", 2));
        RegisterDotclInternal("%ASYNC-RESTART",
            new LispFunction(Runtime.AsyncRestart, "DOTCL:%ASYNC-RESTART", 3));
        RegisterDotclInternal("%ASYNC-DECLINE",
            new LispFunction(Runtime.AsyncDecline, "DOTCL:%ASYNC-DECLINE", 0));

        // DOTNET package functions
        RegisterDotNet(DotNetPkg, "LOAD-ASSEMBLY", new LispFunction(Runtime.DotNetLoadAssembly, "DOTNET:LOAD-ASSEMBLY", -1),
            "(dotnet:load-assembly name-or-path) => full-name\nLoad a .NET assembly by simple name, file path, or partial name so its types\nbecome resolvable (cf. dotnet:resolve-type) and callable. Returns the loaded\nassembly's full name as a string.");
        RegisterDotNet(DotNetPkg, "MAKE-DELEGATE", new LispFunction(Runtime.DotNetMakeDelegate, "DOTNET:MAKE-DELEGATE", 2),
            "(dotnet:make-delegate delegate-type fn) => delegate\nWrap a Lisp function FN as a .NET delegate of DELEGATE-TYPE (a type name string).\nEach delegate call marshals the .NET args to Lisp, calls FN, and marshals the\nresult back to the delegate's return type.");
        RegisterDotNet(DotNetPkg, "CALL-OUT", new LispFunction(Runtime.DotNetCallOut, "DOTNET:CALL-OUT", -1),
            "(dotnet:call-out object \"Method\" &rest args) => value, out1, out2, ...\nInvoke an instance method that has out/ref parameters. Supply every argument\nexcept the out ones; a ref parameter is in-out, so pass its initial value.\nReturns the method's return value (T for void) as the primary value, followed\nby each out/ref argument as additional values.");
        RegisterDotNet(DotNetPkg, "CALL-OUT-GENERIC", new LispFunction(Runtime.DotNetCallOutGeneric, "DOTNET:CALL-OUT-GENERIC", -1),
            "(dotnet:call-out-generic type-or-obj \"Method\" (type-arg ...) &rest in-args) => value, out1, ...\nGeneric counterpart of dotnet:call-out: instantiate an open generic method with\nthe given type-argument name strings (MakeGenericMethod), then invoke it handling\nout/ref parameters. type-or-obj is a type-name string (static) or a .NET object\n(instance). Returns the method's return value (T for void) followed by each\nout/ref argument. Example:\n(multiple-value-bind (ok day) (dotnet:call-out-generic \"System.Enum\" \"TryParse\" '(\"System.DayOfWeek\") \"Monday\") ...)");
        RegisterDotNet(DotNetPkg, "STATIC-GENERIC", new LispFunction(Runtime.DotNetStaticGeneric, "DOTNET:STATIC-GENERIC", -1),
            "(dotnet:static-generic \"Type\" \"Method\" (type-arg ...) &rest args) => value\nInvoke a generic static method, instantiating it with the given type arguments\n(MakeGenericMethod) before calling it.");
        RegisterDotNet(DotNetPkg, "INVOKE-GENERIC", new LispFunction(Runtime.DotNetInvokeGeneric, "DOTNET:INVOKE-GENERIC", -1),
            "(dotnet:invoke-generic object \"Method\" (type-arg ...) &rest args) => value\nInstance counterpart of dotnet:static-generic: invoke a generic instance method on\nOBJECT, instantiating it with the given type-argument name strings before the\ncall (e.g. (dotnet:invoke-generic cm \"Load\" '(\"Texture2D\") \"images/logo\")).");
        RegisterDotNet(DotNetPkg, "AWAIT", new LispFunction(Runtime.DotNetAwait, "DOTNET:AWAIT", 1),
            "(dotnet:await awaitable) => value\nBlock until a .NET Task / Task<T> / ValueTask / ValueTask<T> completes and return\nits result marshalled to Lisp (NIL for a void/non-generic awaitable). A faulted\nawaitable rethrows its inner exception so handler-case sees the real condition.\nHolds the calling thread, so run it on a worker thread (bordeaux-threads) when the\ncaller must stay responsive. Non-blocking (async ...) is tracked separately.");
        RegisterDotNet(DotNetPkg, "RESOLVE-TYPE", new LispFunction(Runtime.DotNetResolveType, "DOTNET:RESOLVE-TYPE", 1),
            "(dotnet:resolve-type type-name) => type\nResolve a .NET System.Type from a name string, searching loaded assemblies\n(loading by namespace prefix, probing the app base directory, and COM ProgIDs on\nWindows). Results are memoized until an assembly loads. Errors if not found.");
        RegisterDotNet(DotNetPkg, "CLEAR-TYPE-CACHE", new LispFunction(Runtime.DotNetClearTypeCache, "DOTNET:CLEAR-TYPE-CACHE", 0).WithArgCount(0, 0),
            "(dotnet:clear-type-cache) => t\nDrop all memoized resolve-type entries so the next resolution re-searches the\ncurrent set of loaded assemblies. Rarely needed; a new assembly load\ninvalidates the cache automatically.");
        RegisterDotNet(DotNetPkg, "CLASS-FOR-TYPE", new LispFunction(Runtime.DotNetClassForType, "DOTNET:CLASS-FOR-TYPE", 1),
            "(dotnet:class-for-type type) => class\nReturn the CLOS class dotcl uses for a .NET type, registering it lazily on first\ncall. TYPE is a System.Type (from dotnet:resolve-type / dotnet:make-generic-type) or\na type-name string/symbol. Use the returned class object directly as a defmethod\nspecializer (via read-time #.), so you never hand-spell a class symbol; handy for\nclosed generics whose auto-derived name is a long assembly-qualified string. e.g.\n(defmethod area ((s #.(dotnet:class-for-type \"MyLib.Shape\"))) ...).");
#if !DOTCL_NO_JSON
        // DOTNET:REQUIRE pulls NuGet packages at run time (Assembly.LoadFrom +
        // System.Text.Json manifest parsing): inherently incompatible with AOT/
        // IL2CPP/WebGL, and the only consumer of the System.Text.Json dependency.
        // The DotclNoJson build drops both (see DotCL.Runtime.csproj).
        RegisterDotNet(DotNetPkg, "REQUIRE", new LispFunction(DotNetNuGet.Require, "DOTNET:REQUIRE", -1),
            "(dotnet:require package &optional version) => t\nDownload (if needed) and load a NuGet package and its dependencies, making the\nassemblies available for resolution and calls.");
#endif
#if !DOTCL_NO_STA
        RegisterDotNet(DotNetPkg, "UI-INVOKE", new LispFunction(DotNetSta.UiInvoke, "DOTNET:UI-INVOKE", -1),
            "(dotnet:ui-invoke fn) => value\nRun FN on the UI (message-loop) thread and wait for it, returning its value.\nUse for code that must touch UI controls from a background thread.");
        RegisterDotNet(DotNetPkg, "UI-POST", new LispFunction(DotNetSta.UiPost, "DOTNET:UI-POST", -1),
            "(dotnet:ui-post fn) => nil\nQueue FN to run on the UI (message-loop) thread asynchronously and return\nimmediately without waiting for the result.");
#endif
        RegisterDotNet(DotNetPkg, "ADD-EVENT", new LispFunction(DotNetEvents.AddEvent, "DOTNET:ADD-EVENT", -1),
            "(dotnet:add-event object \"EventName\" handler) => handler\nSubscribe HANDLER (a Lisp function) to a .NET event on OBJECT. The handler is\ncalled with the event's arguments. Keep the returned handler to remove it later.");
        RegisterDotNet(DotNetPkg, "REMOVE-EVENT", new LispFunction(DotNetEvents.RemoveEvent, "DOTNET:REMOVE-EVENT", -1),
            "(dotnet:remove-event object \"EventName\" handler) => nil\nUnsubscribe a HANDLER previously attached with dotnet:add-event.");
        RegisterDotNet(DotNetPkg, "STATIC", new LispFunction(Runtime.DotNetStatic, "DOTNET:STATIC", -1),
            "(dotnet:static \"Type\" \"Member\" &rest args) => value\nRead-side access to a static method, property, or field. Dispatch is chosen by\nmember kind and argument count. Settable with (setf (dotnet:static ...) value).");
        RegisterDotNet(DotNetPkg, "%SET-STATIC", new LispFunction(Runtime.DotNetSetStatic, "DOTNET:%SET-STATIC", -1));
        RegisterDotNet(DotNetPkg, "INVOKE", new LispFunction(Runtime.DotNetInvoke, "DOTNET:INVOKE", -1),
            "(dotnet:invoke object \"Member\" &rest args) => value\nRead-side access to an instance method, property, field, or COM IDispatch member\non OBJECT. Dispatch is chosen by member kind and argument count. Settable with\n(setf (dotnet:invoke ...) value).");
        RegisterDotNet(DotNetPkg, "%SET-INVOKE", new LispFunction(Runtime.DotNetSetInvoke, "DOTNET:%SET-INVOKE", -1));
        RegisterDotNet(DotNetPkg, "CALL-BASE", new LispFunction(Runtime.DotNetCallBase, "DOTNET:CALL-BASE", -1),
            "(dotnet:call-base self \"Method\" &rest args) => value\nCall the base-class implementation of a virtual method non-virtually (like C#\nbase.Method(args)). SELF must be an instance of a dotcl-defined class; the base\ntype is self's BaseType.");
        RegisterDotNet(DotNetPkg, "NEW", new LispFunction(Runtime.DotNetNew, "DOTNET:NEW", -1),
            "(dotnet:new type-name &rest args) => instance\nConstruct a new instance of the named .NET type, selecting the constructor by\nargument count and types. ARGS are marshalled from Lisp values.");
        RegisterDotNet(DotNetPkg, "NULL", new LispFunction(Runtime.DotNetNull, "DOTNET:NULL", 0),
            "(dotnet:null) => marker\nReturn a marker that marshals to an explicit .NET null, for a reference or\nNullable<T> parameter. Distinct from Lisp NIL, which marshals to false for a\nbool / Nullable<bool> target.");
        RegisterDotNet(DotNetPkg, "EXCEPTION-TYPE", new LispFunction(args => Runtime.DotNetExceptionType(args[0]), "DOTNET:EXCEPTION-TYPE", 1).WithArgCount(1, 1),
            "(dotnet:exception-type condition) => type-or-nil\nFor a condition wrapping a raw .NET exception (e.g. caught in handler-case),\nreturn the original CLR exception System.Type; NIL for an ordinary Lisp condition.");
        RegisterDotNet(DotNetPkg, "EXCEPTION-OBJECT", new LispFunction(args => Runtime.DotNetExceptionObject(args[0]), "DOTNET:EXCEPTION-OBJECT", 1).WithArgCount(1, 1),
            "(dotnet:exception-object condition) => exception-or-nil\nFor a condition wrapping a raw .NET exception, return the exception instance\nitself as a .NET object; e.g. to read SocketException.SocketErrorCode or walk\nthe InnerException chain. NIL for an ordinary Lisp condition.");
        RegisterDotNet(DotNetPkg, "EXCEPTION-TYPEP", new LispFunction(args => Runtime.DotNetExceptionTypep(args[0], args[1]), "DOTNET:EXCEPTION-TYPEP", 2).WithArgCount(2, 2),
            "(dotnet:exception-typep condition type) => boolean\nT if CONDITION wraps a raw .NET exception whose CLR type is TYPE or a subtype\n(Type.IsAssignableFrom). TYPE is a type-name string/symbol or System.Type. This is\nthe matcher dotnet:handler-bind uses.");
        RegisterDotNet(DotNetPkg, "MAKE-GENERIC-TYPE", new LispFunction(Runtime.DotNetMakeGenericType, "DOTNET:MAKE-GENERIC-TYPE", 2),
            "(dotnet:make-generic-type open-type type-args-list) => type\nConstruct a closed generic System.Type from an open generic type definition and a\nlist of type-argument names. OPEN-TYPE may carry the CLR backtick-arity suffix\n(\"...Dictionary`2\") or omit it (arity inferred from the list). The result is\nusable with dotnet:new and other type args. e.g.\n(dotnet:make-generic-type \"System.Collections.Generic.Dictionary\" '(\"System.String\" \"System.Int32\")).");
        RegisterDotNet(DotNetPkg, "ENUM-OR", new LispFunction(Runtime.DotNetEnumOr, "DOTNET:ENUM-OR", -1),
            "(dotnet:enum-or enum-type &rest members) => enum-value\nCombine [Flags] enum members with bitwise OR. ENUM-TYPE is a type-name\nstring/symbol or System.Type. Each member is a member-name string/symbol\n(case-insensitive), an integer, or an existing enum value of the type.\ne.g. (dotnet:enum-or \"System.IO.FileAccess\" \"Read\" \"Write\").");
        RegisterDotNet(DotNetPkg, "IS-INSTANCE-OF", new LispFunction(Runtime.DotNetIsInstanceOf, "DOTNET:IS-INSTANCE-OF", 2),
            "(dotnet:is-instance-of obj type) => boolean\nReturn T if OBJ is an instance of TYPE (a type-name string/symbol or System.Type),\nelse NIL. OBJ may be a wrapped .NET object or a plain Lisp value (marshalled to its\nnatural .NET type first). Replaces manual Type.IsAssignableFrom checks.");
        RegisterDotNet(DotNetPkg, "CAST", new LispFunction(Runtime.DotNetCast, "DOTNET:CAST", 2),
            "(dotnet:cast obj type) => object\nReference cast: verify OBJ is an instance of TYPE (error if not) and return it\nre-wrapped carrying TYPE as its static hint, so later dotnet:invoke/new overload\nresolution treats it as TYPE (upcast to a base class/interface). For value-type\nconversions use dotnet:box instead.");
        RegisterDotNet(DotNetPkg, "MAKE-ARRAY", new LispFunction(Runtime.DotNetMakeArray, "DOTNET:MAKE-ARRAY", -1),
            "(dotnet:make-array element-type dimensions &key initial-element initial-contents) => array\nCreate a typed .NET array of ELEMENT-TYPE. DIMENSIONS is a list of sizes or\none integer per axis; one size => 1-D array, several => multi-dimensional.\n:INITIAL-ELEMENT fills every element; :INITIAL-CONTENTS is a flat sequence for\nrank 1 and a nested sequence for higher ranks. ELEMENT-TYPE is a type-name\nstring/symbol or a resolved System.Type. e.g. (dotnet:make-array \"System.Int32\"\n100) or (dotnet:make-array \"System.Single\" '(10 20) :initial-element 0).\nAccess elements via (dotnet:invoke arr \"get_Item\"/\"set_Item\" idx... [val]) or AREF.");
        RegisterDotNet(DotNetPkg, "NEW-ARRAY", new LispFunction(Runtime.DotNetNewArray, "DOTNET:NEW-ARRAY", -1),
            "(dotnet:new-array element-type &rest elements) => array\nCreate a typed .NET array (element-type[]) filled with the marshalled ELEMENTS.\nELEMENT-TYPE is a type-name string/symbol or a resolved System.Type. Build from\na Lisp list with (apply #'dotnet:new-array element-type list). A Lisp list or\nvector is also auto-marshalled to an array-typed parameter or property.");
        RegisterDotNet(DotNetPkg, "%DEFINE-CLASS", new LispFunction(Runtime.DotNetDefineClass, "DOTNET:%DEFINE-CLASS", -1));
        RegisterDotNet(DotNetPkg, "%SAVE-LIBRARY", new LispFunction(Runtime.DotNetSaveLibrary, "DOTNET:%SAVE-LIBRARY", -1));
        RegisterDotNet(DotNetPkg, "%PACK-LIBRARY", new LispFunction(Runtime.DotNetPackLibrary, "DOTNET:%PACK-LIBRARY", -1));
        RegisterDotNet(DotNetPkg, "%REGISTER-CLASS-HANDLERS", new LispFunction(Runtime.DotNetRegisterClassHandlers, "DOTNET:%REGISTER-CLASS-HANDLERS", -1));
        RegisterDotNet(DotNetPkg, "BOX", new LispFunction(Runtime.DotNetBox, "DOTNET:BOX", -1),
            "(dotnet:box value type-name) => boxed-value\nMarshal a Lisp VALUE to the named .NET type and keep it boxed at that static\ntype, so the right overload is chosen when it is passed to a subsequent call.");
        RegisterDotNet(DotNetPkg, "HINT-TYPE", new LispFunction(args => {
            if (args.Length != 1) throw new LispErrorException(new LispProgramError($"DOTNET:HINT-TYPE: requires 1 argument, got {args.Length}"));
            return Runtime.DotNetHintType(args[0]);
        }, "DOTNET:HINT-TYPE", 1),
            "(dotnet:hint-type obj) => type-or-nil\nFor a dotnet:box value, return its hint type (the user-supplied static type used\nto choose overloads) as a System.Type; NIL if OBJ carries no hint. See\ndotnet:object-type for the actual runtime type.");
        RegisterDotNet(DotNetPkg, "TYPE-NAMES", new LispFunction(Runtime.DotNetTypeNames, "DOTNET:TYPE-NAMES", -1).WithKeyArgs(1, 1, false, "LIMIT", "WAIT"),
            "(dotnet:type-names prefix &key limit) => list of plists\nThe type names starting with PREFIX, as (:name :kind). KIND is :class for a type and\n:namespace for a name that only leads to more names, so \"System.Te\" answers with the\nnamespace \"System.Text.\" as well as the types directly under it. LIMIT caps the\nwhole result, namespaces first (default 200). Indexed once per change to the loaded assemblies, so a package\npulled in with nuget:require shows up without restarting.");
        RegisterDotNet(DotNetPkg, "DOCUMENTATION", new LispFunction(Runtime.DotNetDocumentation, "DOTNET:DOCUMENTATION", -1),
            "(dotnet:documentation type-or-object &optional member-name) => plist-or-nil\nThe prose .NET ships for a type, or for one of its members: (:summary :parameters\n:returns :exceptions), where :parameters and :exceptions are alists. Read from the XML\nfile beside the assembly, or from the reference pack for the shared framework (which\nships none). NIL when nothing documents it. A property accessor is answered under the\nproperty (get_Length as Length), and an inherited member under the type that declares\nit. e.g. (dotnet:documentation \"System.Text.StringBuilder\" \"AppendLine\").");
        RegisterDotNet(DotNetPkg, "MEMBERS", new LispFunction(Runtime.DotNetMembers, "DOTNET:MEMBERS", -1)
            .WithKeyArgs(1, 1, false, "KIND", "PREFIX", "STATIC", "INHERITED", "EXTENSIONS", "DOCUMENTATION"),
            "(dotnet:members type-or-object &key kind prefix static inherited extensions documentation) => list of plists\nList what can be called on a type, or on the runtime type of an object: each entry is a plist\n(:name :kind :static :signature :declaring-type). KIND keeps one of :method :property :field\n:event :constructor; PREFIX keeps names starting with a string (case-insensitive); STATIC is\n:both (default), :static or :instance; INHERITED defaults to T; EXTENSIONS defaults to T and\nadds the extension methods that apply to the type. DOCUMENTATION adds :documentation, the\nsentence .NET ships for the member, to the entries that have one: T uses the files already read\nand never waits (the first call may carry none), :WAIT reads the file first. Property accessors are listed under the\nnames dotnet:invoke takes (get_Item, set_Width).");
        RegisterDotNet(DotNetPkg, "OBJECT-TYPE", new LispFunction(args => {
            if (args.Length != 1) throw new LispErrorException(new LispProgramError($"DOTNET:OBJECT-TYPE: requires 1 argument, got {args.Length}"));
            return Runtime.DotNetObjectType(args[0]);
        }, "DOTNET:OBJECT-TYPE", 1),
            "(dotnet:object-type obj) => type-or-nil\nReturn the actual runtime type of a .NET object as a System.Type; NIL if OBJ is\nnot a .NET object. For a dotnet:box value this may differ from dotnet:hint-type.");
        RegisterDotNet(DotNetPkg, "TO-STREAM", new LispFunction(Runtime.DotNetToStream, "DOTNET:TO-STREAM", -1).WithKeyArgs(1, 1, false, "BINARY", "BIVALENT"),
            "(dotnet:to-stream net-stream &key binary bivalent) => stream\nWrap a .NET System.IO.Stream as a Lisp stream: characters (UTF-8, no BOM),\nbytes with :BINARY, or both on one stream with :BIVALENT. CLOSE on the Lisp\nstream closes the .NET stream (for a socket, the connection).");
#if DOTCL_EMIT
        // %FFI-CALL / FFI use DynamicMethod + calli (Runtime.FFI.cs): emit-only.
        RegisterDotNet(DotNetPkg, "%FFI-CALL", new LispFunction(Runtime.FfiCall, "DOTNET:%FFI-CALL", -1));
        RegisterDotNet(DotNetPkg, "FFI", new LispFunction(Runtime.FfiCallKeyword, "DOTNET:FFI", -1),
            "(dotnet:ffi dll func :args '(type ...) :ret type &rest args) => value\nCall a native (P/Invoke) function FUNC in shared library DLL. :args gives the\nparameter types and :ret the return type; ARGS are marshalled accordingly.");
        // make-ffi-callback builds its native thunk with DynamicMethod
        // (NativeFFI.MakeCallback in Runtime.FFI.cs, excluded from the emit-free
        // build): register it under the same gate.
        RegisterDotNet(DotNetPkg, "MAKE-FFI-CALLBACK", new LispFunction(Runtime.MakeFfiCallback, "DOTNET:MAKE-FFI-CALLBACK", -1),
            "(dotnet:make-ffi-callback fn arg-types ret-type) => pointer\nExpose the Lisp function FN as a native function pointer callable from C. ARG-TYPES\nis a list of type keywords, RET-TYPE a keyword or NIL for void.");
#endif
        RegisterDotNet(DotNetPkg, "%FFI-CALL-PTR", new LispFunction(Runtime.FfiCallPtr, "DOTNET:%FFI-CALL-PTR", -1).WithArgCount(3, -1));
#if DOTCL_EMIT
        // (dotnet:%ffi-typed-stubs [on]): whether integer / pointer calls take the typed fast path; returns the setting.
        RegisterDotNet(DotNetPkg, "%FFI-TYPED-STUBS", new LispFunction(a => {
            if (a.Length > 0) NativeFFI.TypedStubs = a[0] is not Nil;
            return NativeFFI.TypedStubs ? T.Instance : (LispObject)Nil.Instance;
        }, "DOTNET:%FFI-TYPED-STUBS", -1).WithArgCount(0, 1));
#else
        RegisterDotNet(DotNetPkg, "%FFI-TYPED-STUBS", new LispFunction(a => (LispObject)Nil.Instance, "DOTNET:%FFI-TYPED-STUBS", -1).WithArgCount(0, 1));
#endif
        RegisterDotNet(DotNetPkg, "ALLOC-MEM", new LispFunction(Runtime.AllocMem, "DOTNET:ALLOC-MEM", -1).WithArgCount(1, 1),
            "(dotnet:alloc-mem size) => pointer\nAllocate SIZE bytes of unmanaged memory and return a pointer. Free it with\ndotnet:free-mem.");
        RegisterDotNet(DotNetPkg, "FREE-MEM", new LispFunction(Runtime.FreeMem, "DOTNET:FREE-MEM", -1).WithArgCount(1, 1),
            "(dotnet:free-mem pointer) => nil\nFree unmanaged memory previously allocated with dotnet:alloc-mem.");
        var memReadFn = new LispFunction(Runtime.MemRead, "DOTNET:MEM-READ", -1).WithArgCount(2, 3);
        memReadFn.SetDirectDelegate((Func<LispObject, LispObject, LispObject>)Runtime.MemRead2);
        memReadFn.SetDirectDelegate((Func<LispObject, LispObject, LispObject, LispObject>)Runtime.MemRead3);
        RegisterDotNet(DotNetPkg, "MEM-READ", memReadFn,
            "(dotnet:mem-read type pointer &optional offset) => value\nRead a value of TYPE (e.g. :int, :double, :pointer, \"int\") from unmanaged memory\nat POINTER plus optional OFFSET bytes. TYPE comes first, as it does in\ndotnet:mem-write.");
        var memWriteFn = new LispFunction(Runtime.MemWrite, "DOTNET:MEM-WRITE", -1).WithArgCount(3, 4);
        memWriteFn.SetDirectDelegate((Func<LispObject, LispObject, LispObject, LispObject>)Runtime.MemWrite3);
        memWriteFn.SetDirectDelegate((Func<LispObject, LispObject, LispObject, LispObject, LispObject>)Runtime.MemWrite4);
        RegisterDotNet(DotNetPkg, "MEM-WRITE", memWriteFn,
            "(dotnet:mem-write value type pointer &optional offset) => value\nWrite VALUE as TYPE into unmanaged memory at POINTER plus optional OFFSET bytes.");
        RegisterDotNet(DotNetPkg, "MEM-READ-UTF8", new LispFunction(Runtime.MemReadUtf8, "DOTNET:MEM-READ-UTF8", -1).WithArgCount(1, 2),
            "(dotnet:mem-read-utf8 pointer &optional count) => string, byte-count\nDecode COUNT bytes of UTF-8 at POINTER (up to the first zero byte when COUNT is\nomitted) into a string. NIL when the bytes are not valid UTF-8 or name a character\noutside the BMP.");
        RegisterDotNet(DotNetPkg, "ALLOC-UTF8", new LispFunction(Runtime.AllocUtf8, "DOTNET:ALLOC-UTF8", -1).WithArgCount(1, 1),
            "(dotnet:alloc-utf8 string) => pointer, size\nAllocate a zero-terminated UTF-8 copy of STRING like dotnet:alloc-mem (free it with\ndotnet:free-mem). SIZE counts the zero byte. NIL when STRING holds a character outside the BMP or is not a plain string.");
        RegisterDotNet(DotNetPkg, "TYPE-SIZE", new LispFunction(Runtime.TypeSize, "DOTNET:TYPE-SIZE", -1).WithArgCount(1, 1),
            "(dotnet:type-size type) => bytes\nReturn the marshalled size in bytes of TYPE (cf. C sizeof).");
        RegisterDotNet(DotNetPkg, "TYPE-ALIGN", new LispFunction(Runtime.TypeAlign, "DOTNET:TYPE-ALIGN", -1).WithArgCount(1, 1),
            "(dotnet:type-align type) => bytes\nReturn the alignment requirement in bytes of TYPE (cf. C alignof).");
        RegisterDotNet(DotNetPkg, "LOAD-LIBRARY", new LispFunction(Runtime.LoadLibrary, "DOTNET:LOAD-LIBRARY", -1).WithArgCount(1, 1),
            "(dotnet:load-library name) => handle\nLoad a native shared library (.dll/.so/.dylib) by name or path and return its\nhandle for use with dotnet:find-symbol / dotnet:free-library.");
        RegisterDotNet(DotNetPkg, "FREE-LIBRARY", new LispFunction(Runtime.FreeLibrary, "DOTNET:FREE-LIBRARY", -1).WithArgCount(1, 1),
            "(dotnet:free-library handle) => nil\nUnload a native library previously loaded with dotnet:load-library.");
        RegisterDotNet(DotNetPkg, "FIND-SYMBOL", new LispFunction(Runtime.FindSymbolInLib, "DOTNET:FIND-SYMBOL", -1).WithArgCount(2, 2),
            "(dotnet:find-symbol name handle) => pointer\nLook up exported symbol NAME in the native library HANDLE, returning its address.");
        RegisterDotNet(DotNetPkg, "FIND-SYMBOL-ANY", new LispFunction(Runtime.FindSymbolAny, "DOTNET:FIND-SYMBOL-ANY", -1).WithArgCount(1, 1),
            "(dotnet:find-symbol-any name) => pointer\nLook up exported symbol NAME across already-loaded native libraries.");
        RegisterDotNet(DotNetPkg, "LIBRARY-PATH", new LispFunction(Runtime.LibraryPath, "DOTNET:LIBRARY-PATH", -1).WithArgCount(1, 1),
            "(dotnet:library-path handle) => path\nReturn the file path of the native library identified by HANDLE.");
        // Accessor the stdlib uses to install the above docstrings into the Lisp
        // *documentation-table* once DOCUMENTATION is defined (#25).
        Emitter.CilAssembler.RegisterFunction("%DOTNET-DOC-ALIST",
            new LispFunction(DotnetDocAlist, "%DOTNET-DOC-ALIST", 0));
    }

    // Docstrings for DOTNET: built-ins, applied into the Lisp *documentation-table* after
    // the stdlib (which defines DOCUMENTATION) loads, via %DOTNET-DOC-ALIST (#25).
    private static List<(Symbol Sym, string Doc)>? _lz__dotnetDocs;
    private static List<(Symbol Sym, string Doc)> _dotnetDocs => System.Threading.Volatile.Read(ref _lz__dotnetDocs) ?? System.Threading.Interlocked.CompareExchange(ref _lz__dotnetDocs, new(), null) ?? _lz__dotnetDocs!;

    private static void RegisterDotNet(Package pkg, string name, LispFunction fn, string? doc = null)
    {
        var (sym, _) = pkg.Intern(name);
        pkg.Export(sym);
        Emitter.CilAssembler.RegisterFunction($"DOTNET:{name}", fn);
        sym.Function = fn;
        if (doc != null) _dotnetDocs.Add((sym, doc));
    }

    /// <summary>(%dotnet-doc-alist) => ((symbol . docstring) ...). The stdlib applies these
    /// via (setf (documentation sym 'function) doc) once DOCUMENTATION is defined (#25).</summary>
    public static LispObject DotnetDocAlist(LispObject[] args)
    {
        LispObject result = Nil.Instance;
        for (int i = _dotnetDocs.Count - 1; i >= 0; i--)
            result = new Cons(new Cons(_dotnetDocs[i].Sym, new LispString(_dotnetDocs[i].Doc)), result);
        return result;
    }

    internal static Symbol InternExport(string name)
    {
        var (sym, _) = CL.Intern(name);
        CL.Export(sym);
        return sym;
    }
}

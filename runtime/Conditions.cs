namespace DotCL;

public class LispCondition : LispObject
{
    private string? _message;
    private System.Func<string>? _messageThunk;

    /// <summary>
    /// The condition's message. May be supplied as a thunk, in which case it is
    /// rendered on first access rather than at construction. WARN and friends build
    /// this by running the caller's format control over the caller's arguments, and
    /// those arguments are arbitrary objects: rendering them when the condition is
    /// created runs the printer under whatever printer variables happened to be in
    /// effect at the signalling site, not the ones in effect where the condition is
    /// finally reported. SBCL's compiler relies on the difference: it binds
    /// *PRINT-CIRCLE* to T around reporting, and the type objects it reports on hold
    /// each other, so rendering early printed a cycle with no circle detection and
    /// never came back.
    /// </summary>
    public string Message
    {
        get
        {
            if (_message == null)
            {
                var thunk = _messageThunk;
                _messageThunk = null;   // render once
                _message = thunk != null ? thunk() : "";
            }
            return _message;
        }
    }
    /// <summary>CL condition type name (used for TYPE-OF). Defaults to "CONDITION".</summary>
    public string ConditionTypeName { get; set; } = "CONDITION";
    /// <summary>Original format control string (for simple-condition-format-control).</summary>
    public LispObject FormatControl { get; set; } = Nil.Instance;
    /// <summary>Original format arguments list (for simple-condition-format-arguments).</summary>
    public LispObject FormatArguments { get; set; } = Nil.Instance;
    /// <summary>Package reference for PACKAGE-ERROR conditions.</summary>
    public LispObject? PackageRef { get; set; }
    /// <summary>Pathname reference for FILE-ERROR conditions.</summary>
    public LispObject? FileErrorPathnameRef { get; set; }
    /// <summary>Stream reference for STREAM-ERROR conditions.</summary>
    public LispObject? StreamErrorStreamRef { get; set; }
    /// <summary>Operation reference for ARITHMETIC-ERROR conditions.</summary>
    public LispObject? OperationRef { get; set; }
    /// <summary>Operands reference for ARITHMETIC-ERROR conditions.</summary>
    public LispObject? OperandsRef { get; set; }
    /// <summary>The object PRINT-NOT-READABLE was signalled about, so a handler can
    /// ask what could not be printed rather than parsing it out of the message.</summary>
    public LispObject? PrintNotReadableObjectRef { get; set; }
    /// <summary>For a condition wrapping a raw .NET exception: the original CLR
    /// exception type, so dotnet:exception-type / dotnet:handler-bind can dispatch
    /// on the specific .NET type. Null for ordinary Lisp conditions. (dotcl/dotcl#45)</summary>
    public System.Type? ClrExceptionType { get; set; }
    /// <summary>For a condition wrapping a raw .NET exception: the exception
    /// instance itself, exposed via dotnet:exception-object so handlers can read
    /// type-specific detail the message loses: SocketException.SocketErrorCode,
    /// the InnerException chain (an IOException around a socket timeout), etc.
    /// Null for ordinary Lisp conditions.</summary>
    public System.Exception? ClrException { get; set; }
    /// <summary>Source position copied from the compiler context when the condition
    /// was signalled, so a handler can ask after the compilation has moved on.</summary>
    internal object? CompilerSource { get; set; }
    // Original ERROR arguments for report-time formatting.
    internal LispObject[]? RawFormatArgs { get; set; }
    public LispCondition(string message) => _message = message;
    public LispCondition(System.Func<string> messageThunk) => _messageThunk = messageThunk;
    public override string ToString() => $"#<{ConditionTypeName}: {Message}>";
}

public class LispError : LispCondition
{
    public LispError(string message) : base(message) { ConditionTypeName = "ERROR"; }
    public LispError(System.Func<string> messageThunk) : base(messageThunk) { ConditionTypeName = "ERROR"; }
}

public class LispTypeError : LispError
{
    // Settable so MOP slot-access (setf slot-value / slot-makunbound) can reach
    // the DATUM / EXPECTED-TYPE slots of a native (runtime-signaled) type-error.
    public LispObject Datum { get; set; }
    private LispObject? _expectedType;
    private readonly string _message;
    /// <summary>The type the datum was expected to be. When the runtime did not say
    /// (most of the several hundred places that signal a type error name the
    /// expectation only in the message, "GETHASH: not a hash-table"), it is read
    /// from the message; NIL, the empty type, only when nothing can be told.</summary>
    public LispObject ExpectedType
    {
        // A datum that is a cons is a list the runtime found to be dotted or otherwise not
        // proper: it is a LIST, so naming LIST, SEQUENCE or CONS as the expected type would
        // say the datum is of the expected type. Nothing is inferred then; any other type
        // (CHARACTER, a string designator ...) a cons is plainly not.
        get => _expectedType ??= (Datum is Cons && InferExpectedType(_message) is Symbol { Name: "LIST" or "SEQUENCE" or "CONS" } ? null : InferExpectedType(_message)) ?? Nil.Instance;
        set => _expectedType = value;
    }

    public LispTypeError(string message, LispObject? datum = null, LispObject? expectedType = null)
        : base(datum != null && NamesNoValue(message)
                   ? () => WithDatum(message, datum)
                   : datum != null && NamesNoValueMore(message)
                       ? () => message.Contains(DatumText(datum), System.StringComparison.Ordinal)
                                   ? message : WithDatum(message, datum)
                       : (System.Func<string>)(() => message))
    {
        ConditionTypeName = "TYPE-ERROR";
        Datum = datum ?? Nil.Instance;
        _message = message;
        _expectedType = expectedType;
    }

    private static LispObject? InferExpectedType(string message)
    {
        int colon = message.IndexOf(": ", System.StringComparison.Ordinal);
        string rest = colon >= 0 ? message.Substring(colon + 2) : message;
        // Only the expectation, not the value some messages append after it.
        int next = rest.IndexOf(": ", System.StringComparison.Ordinal);
        if (next >= 0) rest = rest.Substring(0, next);
        rest = rest.Trim();
        static LispObject Sym(string n) => Startup.Sym(n);
        static LispObject Or(params string[] n)
        {
            LispObject l = Nil.Instance;
            for (int i = n.Length - 1; i >= 0; i--) l = new Cons(Sym(n[i]), l);
            return new Cons(Sym("OR"), l);
        }
        switch (rest)
        {
            case "not a list": case "not a proper list": case "not a proper plist":
            case "argument is not a list": return Sym("LIST");
            case "not a sequence": case "not a proper sequence": return Sym("SEQUENCE");
            case "not an array": return Sym("ARRAY");
            case "not a vector": return Sym("VECTOR");
            case "not a hash-table": case "not a hash table": return Sym("HASH-TABLE");
            case "not a function designator": return Or("FUNCTION", "SYMBOL");
            case "not a string designator": return Or("STRING", "SYMBOL", "CHARACTER");
            case "not a pathname designator": case "not a string or pathname":
                return Or("STRING", "PATHNAME", "SYNONYM-STREAM", "FILE-STREAM");
            case "not a symbol": return Sym("SYMBOL");
            case "not an integer": return Sym("INTEGER");
            case "not a number": return Sym("NUMBER");
            case "not a character": return Sym("CHARACTER");
            case "not a string": return Sym("STRING");
            case "not a cons": return Sym("CONS");
            case "not a method": return Sym("METHOD");
            case "not a stream": return Sym("STREAM");
            case "not a package": return Sym("PACKAGE");
            case "not a pathname": return Sym("PATHNAME");
            case "not a structure": return Sym("STRUCTURE-OBJECT");
            case "not a generic function": return Sym("GENERIC-FUNCTION");
            case "not a CLOS instance": return Sym("STANDARD-OBJECT");
            case "not a class": return Sym("CLASS");
            case "not a restart": return Sym("RESTART");
            case "not rational": return Sym("RATIONAL");
            case "not real": return Sym("REAL");
            case "not characters": return Sym("CHARACTER");
            case "not a bit-array":
                return new Cons(Sym("ARRAY"), new Cons(Sym("BIT"), Nil.Instance));
            case "argument must be a string designator":
                return Or("STRING", "SYMBOL", "CHARACTER");
            case "not a character designator": return Or("CHARACTER", "STRING");
            case "not a vector with fill-pointer": case "not a vector with fill pointer":
                return new Cons(Sym("AND"), new Cons(Sym("VECTOR"), new Cons(
                    new Cons(Sym("SATISFIES"), new Cons(Sym("ARRAY-HAS-FILL-POINTER-P"), Nil.Instance)), Nil.Instance)));
            case "index must be integer": return Sym("INTEGER");
            case "argument must be a symbol": return Sym("SYMBOL");
            case "predicate must be a function": return Or("FUNCTION", "SYMBOL");
            case "prefix must be a string": return Sym("STRING");
            case "not a non-negative integer": return Sym("UNSIGNED-BYTE");
            case "count not an integer": return Sym("INTEGER");
            case "invalid class specifier": return Or("CLASS", "SYMBOL");
            case "invalid package designator": return Or("STRING", "SYMBOL", "CHARACTER", "PACKAGE");
        }
        if (rest.EndsWith(" must be integer", System.StringComparison.Ordinal)) return Sym("INTEGER");
        var outOfRange = System.Text.RegularExpressions.Regex.Match(rest,
            @"^index -?\d+ out of range for (?:string|vector|array|list)[^\d]*(\d+)$");
        if (outOfRange.Success)
        {
            long n = long.Parse(outOfRange.Groups[1].Value, System.Globalization.CultureInfo.InvariantCulture);
            return n > 0
                ? new Cons(Sym("INTEGER"), new Cons(Fixnum.Make(0), new Cons(Fixnum.Make(n - 1), Nil.Instance)))
                : Sym("INTEGER");
        }
        var bounds = System.Text.RegularExpressions.Regex.Match(rest, @"is not in \[0, (\d+)\]$");
        if (bounds.Success)
            return new Cons(Sym("INTEGER"), new Cons(Fixnum.Make(0),
                new Cons(Fixnum.Make(long.Parse(bounds.Groups[1].Value, System.Globalization.CultureInfo.InvariantCulture)), Nil.Instance)));
        if (rest.StartsWith("condition is not of type WARNING", System.StringComparison.Ordinal)) return Sym("WARNING");
        const string coerceTo = "cannot coerce to ";
        if (rest.StartsWith(coerceTo, System.StringComparison.Ordinal) && rest.Length > coerceTo.Length
            && rest.IndexOf(' ', coerceTo.Length) < 0)
            return Sym(rest.Substring(coerceTo.Length).ToUpperInvariant());
        if (rest == "cannot convert to pathname") return Sym("PATHNAME");
        if (message.StartsWith("Not a pathname designator", System.StringComparison.Ordinal))
            return Or("STRING", "PATHNAME", "SYNONYM-STREAM", "FILE-STREAM");
        return null;
    }

    /// <summary>True for a message of the form "OP: not a THING" or "OP: index must be integer"
    /// that says what was expected but not what was given, so the value is added when it is
    /// reported.</summary>
    private static bool NamesNoValue(string message)
    {
        int colon = message.IndexOf(": ", System.StringComparison.Ordinal);
        if (colon <= 0 || message.IndexOf(": ", colon + 2, System.StringComparison.Ordinal) >= 0) return false;
        var rest = message.AsSpan(colon + 2);
        return rest.StartsWith("not a ", System.StringComparison.Ordinal) || rest.StartsWith("not an ", System.StringComparison.Ordinal)
               || rest.StartsWith("cannot coerce to ", System.StringComparison.Ordinal)
               || rest.IndexOf(" must be ", System.StringComparison.Ordinal) > 0;
    }

    /// <summary>The other shapes that say what was expected and not what was given:
    /// "not an integer" with no operator, "RATIONAL: not real", "GCD: argument is not an
    /// integer", "ASH: count not an integer", "FORMAT: invalid destination" and the like.
    /// The value is added unless the message already shows it.</summary>
    private static bool NamesNoValueMore(string message)
    {
        int colon = message.IndexOf(": ", System.StringComparison.Ordinal);
        if (colon < 0)
            return message.StartsWith("not a ", System.StringComparison.Ordinal)
                   || message.StartsWith("not an ", System.StringComparison.Ordinal);
        if (colon == 0 || message.IndexOf(": ", colon + 2, System.StringComparison.Ordinal) >= 0) return false;
        var rest = message.AsSpan(colon + 2);
        return rest.StartsWith("not real", System.StringComparison.Ordinal) || rest.StartsWith("not rational", System.StringComparison.Ordinal)
               || rest.StartsWith("invalid destination", System.StringComparison.Ordinal) || rest.StartsWith("invalid argument", System.StringComparison.Ordinal)
               || rest.StartsWith("last argument is not ", System.StringComparison.Ordinal)
               || rest.Equals("cannot convert to pathname", System.StringComparison.Ordinal)
               || rest.IndexOf(" is not a", System.StringComparison.Ordinal) > 0
               || rest.IndexOf(" not an ", System.StringComparison.Ordinal) > 0;
    }

    private static string WithDatum(string message, LispObject datum)
    {
        const string coerce = ": cannot coerce to ";
        int at = message.IndexOf(coerce, System.StringComparison.Ordinal);
        if (at > 0)
            return message.Substring(0, at) + ": cannot coerce " + DatumText(datum) + " to "
                   + message.Substring(at + coerce.Length);
        return message + ": " + DatumText(datum);
    }

    private static string DatumText(LispObject datum)
    {
        string text;
        try { text = Runtime.FormatObject(datum, true); }
        catch (System.Exception) { text = datum.ToString() ?? "?"; }
        return text.Length > 80 ? text.Substring(0, 77) + "..." : text;
    }
}

public class LispProgramError : LispError
{
    public LispProgramError(string message) : base(message) {
        ConditionTypeName = "PROGRAM-ERROR";
    }
    public override string ToString() => $"#<PROGRAM-ERROR: {Message}>";
}

/// <summary>STORAGE-CONDITION (stack or heap exhaustion). Deliberately NOT a
/// LispError: the spec places it under SERIOUS-CONDITION but outside ERROR, so
/// handler-case (error ...) must not catch it: matching SBCL, whose
/// control-stack-exhausted / heap-exhausted-error are pure storage-conditions.</summary>
public class LispStorageCondition : LispCondition
{
    public LispStorageCondition(string message) : base(message)
    {
        ConditionTypeName = "STORAGE-CONDITION";
    }
    public override string ToString() => $"#<STORAGE-CONDITION: {Message}>";
}

public class LispCellError : LispError
{
    public LispObject Name { get; set; }
    public LispCellError(string message, LispObject name) : base(message) { Name = Runtime.CanonicalValue(name); }
}

public class LispUndefinedFunction : LispCellError
{
    public LispUndefinedFunction(LispObject name)
        : base($"Undefined function: {name}{Runtime.NotAFunctionNote(name)}", name) { ConditionTypeName = "UNDEFINED-FUNCTION"; }
    public override string ToString() => $"#<UNDEFINED-FUNCTION: {Name}>";
}

public class LispUnboundVariable : LispCellError
{
    public LispUnboundVariable(LispObject name)
        : base($"Unbound variable: {name}", name) { ConditionTypeName = "UNBOUND-VARIABLE"; }
    public override string ToString() => $"#<UNBOUND-VARIABLE: {Name}>";
}

public class LispControlError : LispError
{
    public LispControlError(string message) : base(message) { ConditionTypeName = "CONTROL-ERROR"; }
    public override string ToString() => $"#<CONTROL-ERROR: {Message}>";
}

public class LispWarning : LispCondition
{
    public LispWarning(string message) : base(message) { ConditionTypeName = "WARNING"; }
    public LispWarning(System.Func<string> messageThunk) : base(messageThunk) { ConditionTypeName = "WARNING"; }
    public override string ToString() => $"#<WARNING: {Message}>";
}

/// <summary>
/// Wraps a CLOS LispInstance as a LispCondition for the condition system.
/// Used by define-condition which expands to defclass.
/// </summary>
public class LispInstanceCondition : LispCondition
{
    public LispInstance Instance { get; }
    public LispInstanceCondition(LispInstance instance)
        : base(instance.ToString())
    {
        Instance = instance;
        ConditionTypeName = instance.Class.Name.Name;
    }
    public override string ToString() => Instance.ToString();
}

/// <summary>Signaled when the user interrupts evaluation with Ctrl-C.</summary>
public class LispInteractiveInterrupt : LispCondition
{
    public LispInteractiveInterrupt()
        : base("Interactive interrupt") { ConditionTypeName = "INTERACTIVE-INTERRUPT"; }
}

/// <summary>Where a LispErrorException was raised, recorded while the Lisp frames that
/// raised it were still on the stack: the innermost frame's function and, when a
/// backtrace was asked for (DOTCL_BACKTRACE=1), the frames. A script run reports the
/// error after the stack is gone, and uses this to say which function failed.</summary>
public sealed class ErrorOrigin
{
    /// <summary>Set for a script run, which reports an unhandled error from the top.</summary>
    public static volatile bool Enabled;
    /// <summary>Whether to keep the frames too: DOTCL_BACKTRACE=1.</summary>
    public static volatile bool Backtrace;

    public static bool HasLispFrames => LispFunction.InnermostFrameName() != null;

    public string? Function { get; private init; }
    public string[]? Frames { get; private init; }

    public static ErrorOrigin? Capture()
    {
        var name = LispFunction.InnermostFrameName();
        if (name == null) return null;
        return new ErrorOrigin { Function = name, Frames = Backtrace ? LispFunction.GetCallStackForms() : null };
    }
}

public class LispErrorException : Exception
{
    public LispCondition Condition { get; }
    public ErrorOrigin? Origin { get; private set; }
    /// <summary>Above zero while the interop tries the overloads of a call in turn.</summary>
    [ThreadStatic] public static int QuietDepth;
    public LispErrorException(LispCondition condition)
        : base(condition.Message)
    {
        Condition = condition;
        // An overload being tried (QuietDepth > 0) is not an error yet: the caller
        // catches the failure and goes on to the next candidate, so no handler or
        // debugger hears of it.
        if (QuietDepth > 0) return;
        if (ErrorOrigin.Enabled) Origin = ErrorOrigin.Capture();
        // Per CL spec: error signals the condition through handler-bind before throwing.
        // If a handler does a non-local exit, this constructor never returns.
        ConditionSystem.CheckBreakOnSignals(condition);   // *BREAK-ON-SIGNALS* applies to every signalled condition
        HandlerClusterStack.Signal(condition);
        // No handler took it: this is where ERROR hands over to the debugger,
        // with the frames that signalled still on the stack.
        if (ConditionSystem.UnhandledErrorsInvokeDebugger)
            ConditionSystem.InvokeDebugger(condition);
    }

    /// <summary>Selects the constructor that does not signal.</summary>
    protected readonly struct NoSignal { }

    /// <summary>
    /// For a condition whose handlers have already run (and whose debugger, if
    /// any, has already been entered): wraps it for the unwind and nothing else.
    /// </summary>
    protected LispErrorException(LispCondition condition, NoSignal _)
        : base(condition.Message)
    {
        Condition = condition;
    }

    /// <summary>
    /// The exception that unwinds for CONDITION without signalling it again.
    /// ERROR signals first and then calls INVOKE-DEBUGGER; the throw after that
    /// is reached only if INVOKE-DEBUGGER returned, and building it with the
    /// public constructor would run every handler a second time for the same
    /// condition.
    /// </summary>
    public static LispErrorException WithoutSignal(LispCondition condition)
        => new LispErrorException(condition, default(NoSignal));

    /// <summary>
    /// The condition's report, the way PRINC prints it. A condition built from
    /// a DEFINE-CONDITION class knows only its class name until its report runs,
    /// so the text captured by the base constructor is "#&lt;SIMPLE-PACKAGE-ERROR&gt;"
    /// and any diagnostic that logs Message alone -- the pack and build
    /// subcommands do -- said nothing about what went wrong. Rendering on read
    /// runs the report; it falls back to the captured text if it cannot.
    /// </summary>
    public override string Message => ConditionText.Report(Condition);
}

/// <summary>
/// Thrown by a handler-case clause's handler function in HandlerClusterStack.Signal,
/// to perform the non-local exit back to the handler-case's catch block.
/// </summary>
public class HandlerCaseInvocationException : Exception
{
    public object Tag { get; }
    public int ClauseIndex { get; }
    public LispObject Condition { get; }
    public HandlerCaseInvocationException(object tag, int clauseIndex, LispObject condition)
        : base("handler-case invoked")
    {
        Tag = tag;
        ClauseIndex = clauseIndex;
        Condition = condition;
    }
}

public class LispRestart : LispObject
{
    // What a restart-case clause with no :interactive or :test and no handler function has no use for
    // is kept out of the object, which is made once per clause on every entry into a RESTART-CASE:
    // the handler (a restart-case clause is invoked by a tag, so it is null), the :interactive and :test
    // functions, and the restart-bind flag live in an Extras made when one of them is set.
    private sealed class Extras
    {
        public Func<LispObject[], LispObject>? Handler;
        public bool IsBind;
        public LispObject? Interactive, Test;
    }

    private Extras? _extras;
    private readonly object? _tag;

    public string Name { get; }
    public Func<LispObject[], LispObject> Handler => _extras?.Handler!;
    public string? Description { get; }
    public object Tag => _tag ?? this;
    public bool IsBindRestart => _extras?.IsBind ?? false;
    public LispObject? InteractiveFunction
    {
        get => _extras?.Interactive;
        set { if (value != null || _extras != null) (_extras ??= new Extras()).Interactive = value; }
    }
    public LispObject? ReportFunction { get; set; }
    public Symbol? NameSymbol { get; set; }
    public LispObject? TestFunction
    {
        get => _extras?.Test;
        set { if (value != null || _extras != null) (_extras ??= new Extras()).Test = value; }
    }

    public LispRestart(string name, Func<LispObject[], LispObject>? handler,
                       string? description = null, object? tag = null, bool isBindRestart = false)
    {
        Name = name;
        Description = description;
        _tag = tag;
        if (handler != null || isBindRestart)
            _extras = new Extras { Handler = handler, IsBind = isBindRestart };
    }

    /// <summary>What the restart prints as with *print-escape* nil (CLHS
    /// RESTART-CASE :report): the report function's output, or the :report
    /// string, or, with neither, the name as PRIN1 writes it. An anonymous
    /// restart with no report falls back to the escaped form.</summary>
    public string Report()
    {
        if (ReportFunction is LispString rs) return rs.Value;
        if (ReportFunction != null)
        {
            var sw = new System.IO.StringWriter();
            Runtime.Funcall(ReportFunction, new LispStringOutputStream(sw));
            return sw.ToString();
        }
        if (Description != null) return Description;
        if (NameSymbol != null) return Runtime.FormatObject(Runtime.CanonicalizeSymbol(NameSymbol), true);
        if (Name != "NIL") return Name;
        return ToString();
    }

    public override string ToString() => $"#<RESTART {Name}>";
}

/// <summary>
/// A handler binding: Lisp type specifier + handler function.
/// Used by handler-bind for non-unwinding handlers.
/// </summary>
public class HandlerBinding
{
    public LispObject TypeSpec { get; private set; }
    public LispFunction? Handler { get; private set; }

    // A HANDLER-CASE clause instead of a handler function: what its handler did
    // was throw HandlerCaseInvocationException(tag, index, condition), so the
    // index is kept here directly. Building a LispFunction (plus the lambda
    // closing over the pair) for each clause cost ~300 B on every ENTRY into a
    // handler-case, error or not -- and handler-case is how ordinary code guards
    // anything.
    //
    // No tag: the invocation is identified by the CLUSTER ARRAY, which is already
    // allocated per entry and already unique. Carrying a separate tag object meant
    // allocating one more thing per entry to say what an object already on hand
    // said. SIGNAL has the cluster when it throws, so the binding does not need it.
    // IsHandlerCaseClause tells the two shapes apart.
    internal readonly int HcClause;

    /// <summary>Only set by the three-argument constructor, which exists for fasls
    /// compiled before the cluster became the identity. A fasl is a shipped artifact
    /// and keeps running against a newer runtime, so the constructor it baked a
    /// token for has to stay -- and a binding built that way still has to be found
    /// by the filter that fasl also baked, which compares against this tag.</summary>
    internal readonly object? HcTag;

    public HandlerBinding(LispObject typeSpec, LispFunction handler)
    {
        TypeSpec = typeSpec;
        Handler = handler;
    }

    public HandlerBinding(LispObject typeSpec, int hcClause)
    {
        TypeSpec = typeSpec;
        HcClause = hcClause;
    }

    public HandlerBinding(LispObject typeSpec, object hcTag, int hcClause)
    {
        TypeSpec = typeSpec;
        HcTag = hcTag;
        HcClause = hcClause;
    }

    internal bool IsHandlerCaseClause => Handler == null;

    // The handler function of an interpreted HANDLER-CASE: SignalToHandlers passes it over
    // as it does a compiled clause.
    internal bool ForHandlerCase;

    internal void Set(LispObject typeSpec, LispFunction handler)
    {
        TypeSpec = typeSpec;
        Handler = handler;
    }
}

/// <summary>
/// Handler cluster stack: Lisp typep-based handler dispatch.
/// Each cluster is an array of HandlerBindings established by one handler-bind.
/// </summary>
public static class HandlerClusterStack
{
    [ThreadStatic]
    private static HandlerBinding[][]? _stack;
    [ThreadStatic]
    private static int _count;

    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static void PushCluster(HandlerBinding[] cluster)
    {
        var s = _stack;
        int count = _count;
        if (s == null)
        {
            s = new HandlerBinding[4][];
            _stack = s;
        }
        else if (count == s.Length)
        {
            Array.Resize(ref s, s.Length * 2);
            _stack = s;
        }
        s[count] = cluster;
        _count = count + 1;
    }

    /// <summary>Install one handler-bind binding in CLUSTER, reusing its slot's object on re-entry.</summary>
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static void SetBinding(HandlerBinding[] cluster, int index, LispObject typeSpec, LispFunction handler)
    {
        var binding = cluster[index];
        if (binding == null) cluster[index] = new HandlerBinding(typeSpec, handler);
        else if (!ReferenceEquals(binding.Handler, handler) || !ReferenceEquals(binding.TypeSpec, typeSpec))
            binding.Set(typeSpec, handler);
    }

    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static void PopCluster()
    {
        int count = _count;
        if (count > 0)
        {
            count--;
            _stack![count] = null!;
            _count = count;
        }
    }

    /// <summary>Current cluster-stack depth.</summary>
    public static int Depth => _count;

    /// <summary>The innermost cluster, or null.</summary>
    internal static HandlerBinding[]? Top
        => _count > 0 ? _stack![_count - 1] : null;

    /// <summary>Copy of the live cluster stack (bottom->top), or null if empty.
    /// Used to carry handler-bind clusters across an async await boundary, where
    /// the continuation runs on a different (ThreadStatic) thread. A handler-bind
    /// cluster is cloned because the compiled binding array is reused on re-entry.</summary>
    public static List<HandlerBinding[]>? Snapshot()
    {
        if (_count == 0) return null;
        var copy = new List<HandlerBinding[]>(_count);
        var stack = _stack!;
        for (int k = 0; k < _count; k++)
        {
            var cluster = stack[k];
            var handlerCase = false;
            foreach (var b in cluster) if (b.IsHandlerCaseClause) { handlerCase = true; break; }
            if (handlerCase)
            {
                copy.Add(cluster);
            }
            else
            {
                var cloned = new HandlerBinding[cluster.Length];
                for (int i = 0; i < cluster.Length; i++)
                    cloned[i] = new HandlerBinding(cluster[i].TypeSpec, cluster[i].Handler!);
                copy.Add(cloned);
            }
        }
        return copy;
    }

    /// <summary>Re-install a snapshot on top of the current stack.</summary>
    public static void Restore(List<HandlerBinding[]>? snapshot)
    {
        if (snapshot == null || snapshot.Count == 0) return;
        foreach (var cluster in snapshot) PushCluster(cluster);
    }

    /// <summary>Pop clusters down to DEPTH (no-op if already at or below it).</summary>
    public static void TruncateTo(int depth)
    {
        if (depth < 0) depth = 0;
        var stack = _stack;
        while (_count > depth)
        {
            _count--;
            if (stack != null) stack[_count] = null!;
        }
    }

    /// <summary>
    /// Signal a condition through the handler stack.
    /// Matching handlers are called without unwinding.
    /// If a handler returns normally, it declines and the next handler is tried.
    /// Per CL spec: when calling a handler, that handler's cluster and above are removed
    /// to prevent infinite recursion.
    /// </summary>
    /// <summary>0 normally; while a binding's type is being tested, the index of its cluster + 1.</summary>
    [ThreadStatic] private static int _typepLimit;

    public static void Signal(LispCondition condition)
    {
        var exit = SignalForExit(condition);
        if (exit != null) throw exit;
    }

    /// <summary>Run the HANDLER-BIND handlers that apply to CONDITION and return, ignoring the
    /// HANDLER-CASE clauses: for a condition the signaller reports itself afterwards, which only a
    /// tool watching with HANDLER-BIND should see (COMPILE-FILE's read errors).</summary>
    internal static void SignalToHandlers(LispCondition condition)
    {
        Runtime.CaptureCompilerSource(condition);
        if (_count == 0) return;
        var stack = _stack!;
        for (int i = _count - 1; i >= 0; i--)
        {
            var cluster = stack[i];
            foreach (var binding in cluster)
            {
                if (binding.IsHandlerCaseClause || binding.ForHandlerCase) continue;
                int savedLimit = _typepLimit;
                _typepLimit = i + 1;
                bool matches;
                try { matches = Runtime.IsTruthy(Runtime.Typep(condition, binding.TypeSpec)); }
                finally { _typepLimit = savedLimit; }
                if (!matches) continue;
                RunHandler(i, binding.Handler!, condition);
                stack = _stack!;
            }
        }
    }

    /// <summary>SIGNAL, except that a handler-case clause's transfer is returned
    /// for the caller to throw: each frame the throw crosses costs.</summary>
    internal static HandlerCaseInvocationException? SignalForExit(LispCondition condition)
    {
        Runtime.CaptureCompilerSource(condition);
        if (_count == 0) return null;
        var stack = _stack!;
        int top = _typepLimit > 0 && _typepLimit - 1 < _count ? _typepLimit - 1 : _count;
        for (int i = top - 1; i >= 0; i--)
        {
            var cluster = stack[i];
            foreach (var binding in cluster)
            {
                // An error raised while testing the binding's type (an unknown type
                // specifier) is signalled to the handlers outside this cluster, not to
                // this one, which would test the same type again without end.
                int savedLimit = _typepLimit;
                _typepLimit = i + 1;
                bool matches;
                try { matches = Runtime.IsTruthy(Runtime.Typep(condition, binding.TypeSpec)); }
                finally { _typepLimit = savedLimit; }
                if (!matches) continue;
                // HCTAG is set only by a binding an older fasl built; that fasl's
                // filter compares against that object.
                if (binding.IsHandlerCaseClause)
                    return new HandlerCaseInvocationException(
                        binding.HcTag ?? cluster, binding.HcClause, condition);
                RunHandler(i, binding.Handler!, condition);
                stack = _stack!;
            }
        }
        return null;
    }

    /// <summary>Call a handler-bind handler with its cluster and those above it
    /// removed. Returning normally declines.</summary>
    private static void RunHandler(int i, LispFunction handler, LispCondition condition)
    {
        var stack = _stack!;
        int n = _count - i;
        var saved = new HandlerBinding[n][];
        Array.Copy(stack, i, saved, 0, n);
        for (int k = i; k < _count; k++) stack[k] = null!;
        _count = i;
        try
        {
            handler.Invoke(condition);
            MultipleValues.Reset();
        }
        finally
        {
            for (int j = 0; j < n; j++) PushCluster(saved[j]);
        }
    }
}

/// <summary>
/// Restart cluster stack for restart-case.
/// </summary>
public static class RestartClusterStack
{
    [ThreadStatic]
    private static List<LispRestart[]>? _clusters;

    public static void PushCluster(LispRestart[] cluster)
    {
        _clusters ??= new();
        _clusters.Add(cluster);
    }

    public static void PopCluster()
    {
        if (_clusters?.Count > 0)
            _clusters.RemoveAt(_clusters.Count - 1);
    }

    public static int Depth => _clusters?.Count ?? 0;

    /// <summary>Shallow copy of the live restart-cluster stack (bottom->top), or
    /// null if empty. Carries restart-case clusters across an async await
    /// boundary so find-restart / compute-restarts / invoke-restart see them on
    /// the continuation thread (which has fresh ThreadStatic stacks). Mirrors
    /// HandlerClusterStack.Snapshot.</summary>
    public static List<LispRestart[]>? Snapshot()
        => (_clusters == null || _clusters.Count == 0)
            ? null : new List<LispRestart[]>(_clusters);

    /// <summary>Re-install a snapshot on top of the current stack.</summary>
    public static void Restore(List<LispRestart[]>? snapshot)
    {
        if (snapshot == null || snapshot.Count == 0) return;
        _clusters ??= new();
        _clusters.AddRange(snapshot);
    }

    /// <summary>Pop clusters down to DEPTH (no-op if already at or below it).</summary>
    public static void TruncateTo(int depth)
    {
        var c = _clusters;
        if (c == null) return;
        if (depth < 0) depth = 0;
        while (c.Count > depth) c.RemoveAt(c.Count - 1);
    }

    [ThreadStatic]
    private static List<(LispObject Condition, LispRestart Restart)>? _conditionRestarts;

    public static LispObject GetTopClusterRestarts()
    {
        if (_clusters == null || _clusters.Count == 0) return Nil.Instance;
        var top = _clusters[_clusters.Count - 1];
        LispObject result = Nil.Instance;
        for (int i = top.Length - 1; i >= 0; i--)
            result = new Cons(top[i], result);
        return result;
    }

    public static void AssociateConditionRestarts(LispObject condition, LispObject restartList)
    {
        _conditionRestarts ??= new List<(LispObject, LispRestart)>();
        var current = restartList;
        while (current is Cons c)
        {
            if (c.Car is LispRestart restart)
                _conditionRestarts.Add((condition, restart));
            current = c.Cdr;
        }
    }

    public static void DisassociateConditionRestarts(LispObject condition, LispObject restartList)
    {
        if (_conditionRestarts == null) return;
        var current = restartList;
        while (current is Cons c)
        {
            if (c.Car is LispRestart restart)
                _conditionRestarts.RemoveAll(pair =>
                    ReferenceEquals(pair.Condition, condition) &&
                    ReferenceEquals(pair.Restart, restart));
            current = c.Cdr;
        }
    }

    /// <summary>How many condition-restart associations this thread holds. A
    /// RESTART-CASE whose body signals takes this on entry and hands it back to
    /// <see cref="TruncateAssociations"/> on every way out, so the associations
    /// its handler made at signal time go when its restarts do. They used to stay
    /// for the life of the thread, holding every condition signalled that way
    /// and making each restart lookup scan all of them.</summary>
    public static int AssociationMark() => _conditionRestarts?.Count ?? 0;

    /// <summary>Drop the associations made since <see cref="AssociationMark"/>
    /// returned MARK. Associations are made and dropped in dynamic-extent order
    /// within a thread, so the ones above the mark are this extent's.</summary>
    public static void TruncateAssociations(int mark)
    {
        var l = _conditionRestarts;
        if (l == null || l.Count <= mark) return;
        if (mark < 0) mark = 0;
        l.RemoveRange(mark, l.Count - mark);
    }

    private static bool IsAssociatedWith(LispRestart restart, LispObject condition)
    {
        if (_conditionRestarts == null) return false;
        return _conditionRestarts.Exists(pair =>
            ReferenceEquals(pair.Condition, condition) &&
            ReferenceEquals(pair.Restart, restart));
    }

    private static bool IsAssociatedWithAny(LispRestart restart)
    {
        if (_conditionRestarts == null) return false;
        return _conditionRestarts.Exists(pair =>
            ReferenceEquals(pair.Restart, restart));
    }

    /// <summary>Whether a restart invoked with TAG is still established.</summary>
    internal static bool HasTag(object tag)
    {
        if (_clusters == null) return false;
        foreach (var cluster in _clusters)
            foreach (var r in cluster)
                if (ReferenceEquals(r.Tag, tag)) return true;
        return false;
    }

    /// <summary>Whether RESTART is still established, ignoring its test function.</summary>
    internal static bool IsActive(LispRestart restart)
    {
        if (_clusters == null) return false;
        foreach (var cluster in _clusters)
            foreach (var r in cluster)
                if (ReferenceEquals(r, restart)) return true;
        return false;
    }

    /// <summary>CLHS 9.1.4.2: a restart is visible for CONDITION (NIL included)
    /// only if its test function returns true, and, for a non-NIL condition, it
    /// is associated with that condition or with none.</summary>
    private static bool IsApplicable(LispRestart r, LispObject? condition)
    {
        if (condition == null) condition = Nil.Instance;
        if (condition is not Nil && !IsAssociatedWith(r, condition) && IsAssociatedWithAny(r))
            return false;
        if (r.TestFunction == null) return true;
        // The test's extra values must not leak out as the caller's.
        var applicable = Runtime.IsTruthy(Runtime.Funcall(r.TestFunction, condition));
        MultipleValues.Reset();
        return applicable;
    }

    public static LispRestart? FindRestartByName(string name, LispObject? condition = null)
    {
        if (_clusters == null) return null;
        for (int i = _clusters.Count - 1; i >= 0; i--)
            foreach (var r in _clusters[i])
                if (r.Name == name && IsApplicable(r, condition))
                    return r;
        return null;
    }

    public static LispRestart? FindRestart(LispObject nameOrRestart, LispObject? condition = null)
    {
        if (nameOrRestart is LispRestart restart)
        {
            if (_clusters == null) return null;
            for (int i = _clusters.Count - 1; i >= 0; i--)
                foreach (var r in _clusters[i])
                    if (ReferenceEquals(r, restart))
                        return IsApplicable(r, condition) ? r : null;
            return null;
        }
        string name = nameOrRestart switch
        {
            Symbol sym => sym.Name,
            LispString s => s.Value,
            _ => nameOrRestart.ToString() ?? ""
        };
        return FindRestartByName(name, condition);
    }

    public static LispObject ComputeRestarts(LispObject? condition = null)
    {
        if (_clusters == null) return Nil.Instance;
        LispObject result = Nil.Instance;
        // Oldest cluster first, each cluster back to front, prepending: the
        // newest cluster's first restart ends up at the head.
        for (int i = 0; i < _clusters.Count; i++)
        {
            var cluster = _clusters[i];
            for (int j = cluster.Length - 1; j >= 0; j--)
                if (IsApplicable(cluster[j], condition))
                    result = new Cons(cluster[j], result);
        }
        return result;
    }
}

public class RestartInvocationException : Exception
{
    public object Tag { get; }
    public LispObject[] Arguments { get; }
    public RestartInvocationException(object tag, LispObject[] arguments)
        : base("Restart invoked")
    {
        Tag = tag;
        Arguments = arguments;
    }
}

public static class ConditionSystem
{
    [ThreadStatic]
    private static bool t_unhandledErrorsEnterDebugger;

    /// <summary>
    /// When true, an error the runtime signals itself (a type error from CAR,
    /// an undefined function, an index out of bounds, ...) that no handler
    /// takes enters the debugger the way an unhandled ERROR does, instead of
    /// only unwinding. Per thread; the REPL sets it for the evaluation of each
    /// form it reads and nothing else does, so a script, a library's own
    /// try/catch and the REPL's reader are unaffected. It is off while the
    /// debugger (or *DEBUGGER-HOOK*) runs, so an error there unwinds as before
    /// instead of opening a debugger inside the debugger.
    /// </summary>
    public static bool UnhandledErrorsEnterDebugger
    {
        get => t_unhandledErrorsEnterDebugger;
        set => t_unhandledErrorsEnterDebugger = value;
    }

    private static readonly System.Runtime.CompilerServices.ConditionalWeakTable<LispObject, object>
        s_reportingHooks = new();

    /// <summary>Marks HOOK as one the runtime installs only to end the run or
    /// the host call on an error (script, pack / build, host API). Runtime
    /// errors treat it as NIL and unwind to the caller's report.</summary>
    public static LispFunction ReportingDebuggerHook(LispFunction hook)
    {
        s_reportingHooks.GetValue(hook, h => h);
        return hook;
    }

    private static Symbol? s_debuggerHookSym;
    private static Symbol? s_invokeDebuggerHookSym;

    /// <summary>Whether an unhandled runtime-signalled error goes on to
    /// INVOKE-DEBUGGER as ERROR does: in the REPL, or when
    /// *INVOKE-DEBUGGER-HOOK* or *DEBUGGER-HOOK* is set to a hook.</summary>
    internal static bool UnhandledErrorsInvokeDebugger
    {
        get
        {
            if (t_unhandledErrorsEnterDebugger) return true;
            var invSym = s_invokeDebuggerHookSym ??= Startup.SymInPkg("*INVOKE-DEBUGGER-HOOK*", "DOTCL");
            if (DynamicBindings.TryGet(invSym, out var invHook) && invHook is not Nil
                && !s_reportingHooks.TryGetValue(invHook, out _)) return true;
            var sym = s_debuggerHookSym ??= Startup.Sym("*DEBUGGER-HOOK*");
            return DynamicBindings.TryGet(sym, out var hook)
                && hook is not Nil
                && !s_reportingHooks.TryGetValue(hook, out _);
        }
    }

    /// <summary>
    /// Hand an unhandled error to INVOKE-DEBUGGER, which runs
    /// dotcl:*INVOKE-DEBUGGER-HOOK*, then *DEBUGGER-HOOK*, then the debugger.
    /// Returns only when there is no INVOKE-DEBUGGER to call or it returned;
    /// the caller then unwinds.
    /// </summary>
    internal static void InvokeDebugger(LispCondition condition)
    {
        if (Startup.Sym("INVOKE-DEBUGGER").Function is not LispFunction invDbgFn) return;
        bool saved = t_unhandledErrorsEnterDebugger;
        t_unhandledErrorsEnterDebugger = false;
        try
        {
            // No debugger frame: this is ERROR handing control over, not a call
            // the user made. Recording it would put INVOKE-DEBUGGER between
            // *DEBUGGER-HOOK* and the frame that signalled, shifting every index
            // the hook reads (a user (invoke-debugger c) still gets a frame: it
            // goes through the ordinary compiled call path).
            invDbgFn.InvokeNoFrame(condition);
        }
        finally
        {
            t_unhandledErrorsEnterDebugger = saved;
        }
    }

    // --- Ctrl-C interrupt delivery ---

    private static volatile bool _interruptRequested = false;

    /// <summary>Request interrupt delivery (called from Console.CancelKeyPress on another thread).
    /// Delivered on a thread that is not running a hosted REPL: Ctrl+C at the
    /// console is not for one.</summary>
    public static void RequestInterrupt()
    {
        _interruptRequested = true;
        RaisePollGate();
    }

    /// <summary>
    /// Drop a pending interrupt without delivering it; true when there was one.
    /// For a caller that ran a child process on the same terminal: Ctrl+C
    /// pressed while the child ran was meant for the child, which has had it.
    /// </summary>
    public static bool DiscardInterrupt()
    {
        var was = _interruptRequested;
        _interruptRequested = false;
        return was;
    }

    /// <summary>
    /// For a line read on a Windows console that came back null: was that Ctrl+C
    /// rather than the end of input? The console ends the pending read when the
    /// key is pressed and runs the CancelKeyPress handler on another thread, so
    /// the request may land a moment after the read returns; wait briefly for it.
    /// Consumes the request when it is there, so it is not delivered again at the
    /// next safepoint.
    /// </summary>
    public static bool TakeConsoleInterrupt()
    {
        if (!Compat.IsWindows() || Console.IsInputRedirected) return false;
        for (int i = 0; i < 10 && !_interruptRequested; i++)
            System.Threading.Thread.Sleep(10);
        if (!_interruptRequested) return false;
        _interruptRequested = false;
        return true;
    }

    /// <summary>
    /// Check and deliver a pending interrupt. Called periodically from hot paths (LispFunction.Invoke).
    /// When fired, signals INTERACTIVE-INTERRUPT through the condition system.
    /// </summary>
    internal static void CheckInterrupt()
    {
        if (System.Threading.Volatile.Read(ref Runtime.SafepointInterruptsPending) != 0)
            Runtime.RunPendingInterruptsAtSafepoint();
        if (!_interruptRequested || ReplLoop.Hosted || Runtime.InterruptsDeferred()) return;
        _interruptRequested = false;
        Error(new LispInteractiveInterrupt());
    }

    /// <summary>Diagnostic counter for PollInterrupt: how many loop back-edge
    /// safepoints have executed while <see cref="CountPolls"/> is set. Read from
    /// Lisp via dotnet:static; regression tests use the delta to prove a loop is
    /// (or is not) emitting polls.</summary>
    public static long PollCount;

    /// <summary>When set, PollInterrupt counts in <see cref="PollCount"/>. Off
    /// normally: the counter is one location shared by every thread, and a loop
    /// writing it on each iteration made threads running loops at the same time
    /// fight over its cache line (four threads ran three times slower than one).
    /// Off, the poll only reads.</summary>
    public static bool CountPolls
    {
        get => _countPolls;
        set { _countPolls = value; RaisePollGate(); }
    }
    private static bool _countPolls;

    /// <summary>Nonzero while a poll may have work (a queued INTERRUPT-THREAD
    /// function, Ctrl-C, counting). Raised after the work is queued; cleared
    /// by the slow path when it finds none.</summary>
    internal static int PollGate;

    internal static void RaisePollGate() => System.Threading.Volatile.Write(ref PollGate, 1);

    /// <summary>
    /// Loop back-edge safepoint. The compiler emits a call to this on the
    /// back-edge of compiled loops (tagbody dispatch, TCO self/mutual loops) so
    /// a loop whose body contains no Lisp calls, and therefore never reaches
    /// the periodic check in LispFunction.Invoke, can still be stopped by
    /// Ctrl-C. Bodies declared (optimize (safety 0)) opt out at compile time.
    /// </summary>
    /// A plain load: an acquire load would order the loop's later loads behind
    /// it. The slow-path call stays in the loop, so the JIT cannot hoist it.
    [System.Runtime.CompilerServices.MethodImpl(
        System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static void PollInterrupt()
    {
        if (PollGate != 0) PollInterruptSlow();
    }

    [System.Runtime.CompilerServices.MethodImpl(
        System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
    private static void PollInterruptSlow()
    {
        if (_countPolls) PollCount++;
        PollCallSlow();
    }

    /// <summary>The test of PollInterrupt alone, for a loop back-edge whose slow
    /// path saves the loop's raw float locals around the call: on x64 Unix no
    /// XMM register survives a call, and a float live across the slow call was
    /// stored and reloaded on every iteration.</summary>
    [System.Runtime.CompilerServices.MethodImpl(
        System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static bool PollPending() => PollGate != 0;

    /// <summary>True where no float register survives a call (x64 other than
    /// Windows), the only place saving the floats pays: elsewhere the JIT keeps
    /// them in callee-saved registers, and the saved path only adds moves. A
    /// static readonly field, so tiered code folds the test away.</summary>
    [System.Runtime.CompilerServices.MethodImpl(
        System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static bool PollSavesFloats() => s_pollSavesFloats;
    private static readonly bool s_pollSavesFloats =
        System.Runtime.InteropServices.RuntimeInformation.ProcessArchitecture
            == System.Runtime.InteropServices.Architecture.X64
        && !System.Runtime.InteropServices.RuntimeInformation.IsOSPlatform(
            System.Runtime.InteropServices.OSPlatform.Windows);

    /// <summary>The slow path of PollInterrupt, after PollPending.</summary>
    [System.Runtime.CompilerServices.MethodImpl(
        System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
    public static void PollInterruptSaved()
    {
        if (_countPolls) PollCount++;
        PollCallSlow();
    }

    // Not inlined, so the JIT cannot see that the buffer holds the value it
    // already has and keep the local live across the slow call. The first
    // values go in with the buffer's creation: a value saved after a call on
    // this path has to survive that call, and the JIT then stores it to the
    // frame on every iteration.
    [System.Runtime.CompilerServices.MethodImpl(
        System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
    public static double[] PollSave1(int n, double a)
    { var b = new double[n]; b[0] = a; return b; }

    [System.Runtime.CompilerServices.MethodImpl(
        System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
    public static double[] PollSave2(int n, double a, double b)
    { var r = new double[n]; r[0] = a; r[1] = b; return r; }

    [System.Runtime.CompilerServices.MethodImpl(
        System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
    public static double[] PollSave3(int n, double a, double b, double c)
    { var r = new double[n]; r[0] = a; r[1] = b; r[2] = c; return r; }

    [System.Runtime.CompilerServices.MethodImpl(
        System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
    public static double[] PollSave4(int n, double a, double b, double c, double d)
    { var r = new double[n]; r[0] = a; r[1] = b; r[2] = c; r[3] = d; return r; }

    [System.Runtime.CompilerServices.MethodImpl(
        System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
    public static void PollSaveD(double[] buffer, int i, double v) => buffer[i] = v;

    [System.Runtime.CompilerServices.MethodImpl(
        System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
    public static double PollLoadD(double[] buffer, int i) => buffer[i];

    /// <summary>The work of a poll without counting it: the call entry of a
    /// body that links its own frame polls here.</summary>
    internal static void PollCallSlow()
    {
        // Compiled loops may drop their resets of the values channel (they
        // publish nothing), so work run here must leave the count as it was.
        int mvCount = CallTls.MvCount;
        if (System.Threading.Volatile.Read(ref Runtime.SafepointInterruptsPending) != 0)
            Runtime.RunPendingInterruptsAtSafepoint();
        if (_interruptRequested && !ReplLoop.Hosted && !Runtime.InterruptsDeferred())
        {
            _interruptRequested = false;
            Error(new LispInteractiveInterrupt());
        }
        CallTls.MvCount = mvCount;
        if (PollWorkPending()) return;
        System.Threading.Volatile.Write(ref PollGate, 0);
        System.Threading.Interlocked.MemoryBarrier();
        if (PollWorkPending()) RaisePollGate();
    }

    /// <summary>Deliver what WITHOUT-INTERRUPTS held back, on leaving it.</summary>
    public static void ReceivePendingInterrupt()
    {
        if (PollGate != 0) PollCallSlow();
    }

    private static bool PollWorkPending() =>
        _countPolls || _interruptRequested
        || System.Threading.Volatile.Read(ref Runtime.SafepointInterruptsPending) != 0;

    internal static void CheckBreakOnSignals(LispCondition condition)
    {
        var bosSym = Startup.Sym("*BREAK-ON-SIGNALS*");
        if (DynamicBindings.TryGet(bosSym, out var bosVal) && bosVal is not Nil)
        {
            // Bind *break-on-signals* to NIL during check to prevent recursion
            DynamicBindings.Push(bosSym, Nil.Instance);
            try
            {
                if (Runtime.IsTruthy(Runtime.Typep(condition, bosVal)))
                {
                    if (DynamicBindings.TryGet(Startup.Sym("*BREAK-ON-SIGNALS-HOOK*"), out var hookVal)
                        && hookVal is not Nil)
                    {
                        Runtime.Funcall(hookVal, new LispObject[] { condition });
                        return;
                    }
                    var breakSym = Startup.Sym("BREAK");
                    if (breakSym.Function is LispFunction breakFn)
                        breakFn.Invoke(new LispString(ConditionText.Report(condition)));
                }
            }
            finally
            {
                DynamicBindings.Pop(bosSym);
            }
        }
    }

    public static LispObject Signal(LispCondition condition)
    {
        CheckBreakOnSignals(condition);
        HandlerClusterStack.Signal(condition);
        return Nil.Instance;
    }

    public static LispObject Error(LispCondition condition)
        => throw ErrorExit(condition);

    /// <summary>ERROR up to the throw: signals CONDITION, enters the debugger if
    /// no handler took it, and returns the exception for the caller to throw.</summary>
    internal static Exception ErrorExit(LispCondition condition)
    {
        CheckBreakOnSignals(condition);
        var exit = HandlerClusterStack.SignalForExit(condition);
        if (exit != null) return exit;
        InvokeDebugger(condition);
        // Reached only if INVOKE-DEBUGGER returned. The handlers have seen this
        // condition already.
        return LispErrorException.WithoutSignal(condition);
    }

    public static LispObject Warn(LispCondition condition)
    {
        // CLHS: warn establishes a MUFFLE-WARNING restart, then signals.
        // If a handler calls muffle-warning, the warning is suppressed.
        //
        // The restart must transfer control, not merely record that it ran: CLHS says
        // WARN's restart causes WARN to return immediately, which unwinds the handler
        // that invoked it. Marking it isBindRestart made MUFFLE-WARNING call this
        // handler in place and return, so the invoking handler kept running and
        // HANDLER-BIND went on to the next applicable clause. Code that muffles a
        // STYLE-WARNING under a handler-bind listing both STYLE-WARNING and WARNING
        // therefore ran the WARNING clause as well: SBCL's compiler does exactly that
        // (COMPILER-STYLE-WARNING-HANDLER muffles, COMPILER-WARNING-HANDLER sets
        // *FAILURE-P*), so every cross-compiled file printed its diagnostics twice and
        // any file with a style warning failed with "FAILURE-P was set".
        // The catch below is what ends the warning now.
        var muffled = false;
        var restart = new LispRestart("MUFFLE-WARNING",
            _ => Nil.Instance);
        RestartClusterStack.PushCluster(new[] { restart });
        try
        {
            // After the restart is established: the break hook may invoke MUFFLE-WARNING.
            CheckBreakOnSignals(condition);
            HandlerClusterStack.Signal(condition);
        }
        catch (RestartInvocationException rie) when (ReferenceEquals(rie.Tag, restart.Tag))
        {
            muffled = true;
        }
        finally
        {
            RestartClusterStack.PopCluster();
        }
        if (!muffled) PrintWarning(condition);
        return Nil.Instance;
    }

    /// <summary>What WARN prints when no handler muffled the warning.</summary>
    internal static void PrintWarning(LispCondition condition)
    {
        try
        {
            // Painted only where *ERROR-OUTPUT* is still the process's
            // standard error and the REPL has turned colour on for it.
            var errSym = Startup.Sym("*ERROR-OUTPUT*");
            // A STYLE-WARNING is reported as one, as SBCL does: a build log that greps
            // for WARNING: then finds only the warnings that are not about style.
            var label = Runtime.IsTruthy(Runtime.Typep(condition, Startup.Sym("STYLE-WARNING")))
                ? "STYLE-WARNING" : "WARNING";
            var text = $"{label}: {ConditionText.Report(condition)}";
            if (Runtime.CompilerWarningContext() is { } where) text += where;
            if (DynamicBindings.TryGet(errSym, out var errStream) && errStream is LispOutputStream los)
            {
                los.Writer.Write(ReplColor.ForStream("WARNING", text, los));
                los.Writer.Write('\n');
            }
            else if (errStream != null && errStream is not Nil)
                Runtime.WriteLine(new LispObject[] { new LispString(text), errStream });
            else
                Console.Error.WriteLine(ReplColor.ForErr("WARNING", text));
        }
        catch
        {
            Console.Error.WriteLine($"WARNING: {ConditionText.Report(condition)}");
        }
    }
}

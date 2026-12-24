namespace DotCL;

/// <summary>
/// Wraps a .NET object for use in Lisp code.
/// </summary>
public class LispDotNetObject : LispObject
{
    public object Value { get; }
    public Type Type { get; }

    public LispDotNetObject(object value)
    {
        Value = value ?? throw new ArgumentNullException(nameof(value));
        Type = value.GetType();
    }

    public override string ToString()
    {
        // A compiler-generated or private runtime type (the state-machine box behind a
        // Task<string> from an async method) is shown as the nearest public type it
        // derives from, and a Task says whether it has finished.
        var shown = Type;
        while (!shown.IsVisible && shown.BaseType != null) shown = shown.BaseType;
        if (Value is System.Threading.Tasks.Task task)
            return $"#<DOTNET {shown} {task.Status} (dotnet:await waits for it and gives its result)>";
        return shown == Type ? $"#<DOTNET {Type.FullName} {Value}>" : $"#<DOTNET {shown} {Value}>";
    }
}

/// <summary>
/// A LispObject that carries a type hint for .NET method resolution.
/// </summary>
public class LispDotNetBoxed : LispDotNetObject
{
    public Type HintType { get; }

    public LispDotNetBoxed(object value, Type hintType) : base(value)
    {
        HintType = hintType;
    }

    public override string ToString()
        => $"#<DOTNET-BOXED {HintType.Name} {Value}>";
}

/// <summary>Singleton marker returned by (dotnet:null): marshals to an explicit
/// .NET null, distinct from Lisp NIL (which means false for bool / bool?).</summary>
public sealed class LispDotNetNull : LispObject
{
    public static readonly LispDotNetNull Instance = new();
    private LispDotNetNull() { }
    public override string ToString() => "#<DOTNET-NULL>";
}

public static partial class Runtime
{
    internal static readonly LispObject DotNetNullMarker = LispDotNetNull.Instance;

    public static LispObject DotNetNull(LispObject[] args)
    {
        if (args.Length != 0)
            throw new LispErrorException(new LispProgramError(
                "DOTNET:NULL: takes no arguments"));
        return DotNetNullMarker;
    }

    // Tracks dynamically-defined class names (uppercase simple name -> Type) for
    // case-insensitive resolution from Lisp symbols (e.g. symbol Animal -> "ANIMAL").
    private static readonly System.Collections.Concurrent.ConcurrentDictionary<string, Type>
        _dotNetDynTypeByUpperName = new(StringComparer.OrdinalIgnoreCase);

    /// <summary>Convert a .NET object to an appropriate LispObject.</summary>
    public static LispObject DotNetToLisp(object? value)
    {
        if (value == null) return Nil.Instance;
        // A reference type is a string, a Lisp object, or a wrapped .NET object: no walk through the numeric cases.
        if (!value.GetType().IsValueType)
        {
            if (value is string str0) return new LispString(str0);
            // A void* / T* result reaches us boxed by reflection: it is the address, as an integer.
            if (value is System.Reflection.Pointer ptr0) return AddressOfPointer(ptr0);
            if (value is LispObject lisp0) return lisp0;
            return new LispDotNetObject(value);
        }
        return value switch
        {
            int i => Fixnum.Make(i),
            long l => Fixnum.Make(l),
            // C# type patterns do not implicitly widen, so the small integer types must
            // be matched explicitly or they fall through to LispDotNetObject (boxed),
            // breaking byte[] reads (UTF-8 codecs, binary protocols) and any reflection
            // call returning a byte/short-family scalar. All fit in a 64-bit fixnum
            // except ulong/nuint above long.MaxValue, which promote to a bignum.
            byte b8 => Fixnum.Make(b8),
            sbyte sb => Fixnum.Make(sb),
            short s16 => Fixnum.Make(s16),
            ushort u16 => Fixnum.Make(u16),
            uint u32 => Fixnum.Make(u32),
            ulong u64 => u64 <= long.MaxValue
                ? Fixnum.Make((long)u64)
                : (LispObject)Bignum.MakeInteger((System.Numerics.BigInteger)u64),
            nint ni => Fixnum.Make((long)ni),
            nuint nu => (ulong)nu <= long.MaxValue
                ? Fixnum.Make((long)nu)
                : (LispObject)Bignum.MakeInteger((System.Numerics.BigInteger)(ulong)nu),
            // BigInteger is the CLR's arbitrary-precision integer and CL's integer
            // type is unbounded, so it maps onto the standard tower exactly: no
            // extension value escapes. Without this a BigInteger result is an opaque
            // wrapper that numberp/arithmetic reject.
            System.Numerics.BigInteger bi => Bignum.MakeInteger(bi),
#if NET7_0_OR_GREATER
            // Int128/UInt128 are fixed-width VIEWS of values the CL tower already
            // holds exactly, so they read as ordinary integers: no extension value
            // escapes. What is distinct about them (width, overflow, unboxed
            // storage) lives on the .NET side of the boundary, not in the value.
            Int128 i128 => Bignum.MakeInteger((System.Numerics.BigInteger)i128),
            UInt128 u128 => Bignum.MakeInteger((System.Numerics.BigInteger)u128),
#endif
            double d => new DoubleFloat(d),
            // .NET float is IEEE binary32, which is exactly what CL calls a
            // single-float. Widening it to double-float kept the value but lost
            // the type: typep 'single-float went false, printing showed digits
            // the value does not have, and the caller's subsequent CL arithmetic
            // silently ran in double precision.
            float f => new SingleFloat(f),
#if NET5_0_OR_GREATER
            // Half is a 16-bit IEEE float; single-float is the narrowest CL format
            // that holds every one of its values exactly, so the widening loses
            // nothing. Like Int128, what is distinct about Half (storage width,
            // interop layout) stays on the .NET side: no new Lisp float format.
            Half h => new SingleFloat((float)h),
#endif
            // Preserve decimal as a first-class scale-keeping value (not a normalized
            // rational, which would drop trailing zeros / the .NET-specific scale).
            decimal m => new LispDecimal(m),
            string s => new LispString(s),
            char c => LispChar.Make(c),
            bool b => b ? (LispObject)T.Instance : Nil.Instance,
            LispObject lo => lo,
            _ => new LispDotNetObject(value)
        };
    }

    private static readonly System.Numerics.BigInteger DecimalMaxInt = new(decimal.MaxValue);
    private static readonly System.Numerics.BigInteger DecimalMinInt = new(decimal.MinValue);

    /// <summary>Convert an exact rational (num/den, normalized) to System.Decimal, or signal
    /// a Lisp error when it is not exactly representable: the denominator has a prime factor
    /// other than 2 or 5 (e.g. 1/3), or the value needs scale &gt; 28 / a mantissa wider than
    /// 96 bits. Used when marshalling a CL ratio into a decimal-typed .NET parameter.</summary>
    private static decimal RationalToDecimalExact(System.Numerics.BigInteger num, System.Numerics.BigInteger den, LispObject arg)
    {
        var d = den;
        int twos = 0, fives = 0;
        while (d % 2 == 0) { d /= 2; twos++; }
        while (d % 5 == 0) { d /= 5; fives++; }
        if (d != System.Numerics.BigInteger.One)
            throw new LispErrorException(new LispError(
                $"{arg} is not exactly representable as System.Decimal (denominator has a prime factor other than 2 or 5)"));
        int scale = System.Math.Max(twos, fives);
        if (scale > 28)
            throw new LispErrorException(new LispError(
                $"{arg} needs more than 28 decimal places (System.Decimal scale limit)"));
        // Exact: den = 2^twos * 5^fives divides 10^scale.
        var mantissa = num * System.Numerics.BigInteger.Pow(10, scale) / den;
        bool neg = mantissa.Sign < 0;
        var mag = System.Numerics.BigInteger.Abs(mantissa);
        if (mag > (System.Numerics.BigInteger.One << 96) - 1)
            throw new LispErrorException(new LispError(
                $"{arg} exceeds the System.Decimal 96-bit mantissa range"));
        uint lo = (uint)(mag & 0xFFFFFFFF);
        uint mid = (uint)((mag >> 32) & 0xFFFFFFFF);
        uint hi = (uint)((mag >> 64) & 0xFFFFFFFF);
        return new decimal((int)lo, (int)mid, (int)hi, neg, (byte)scale);
    }

    private static double RealToDoubleChecked(Number n, LispObject arg)
    {
        double d = Arithmetic.ToDouble(n);
        if (double.IsInfinity(d))
            throw new LispErrorException(new LispTypeError(
                $"Cannot convert {FormatTop(arg, true)} (of type {FormatTop(TypeOf(arg), true)}) to the .NET type Double: value is out of range", arg));
        return d;
    }

    private static float RealToSingleChecked(Number n, LispObject arg)
    {
        float f = (float)Arithmetic.ToDouble(n);
        if (float.IsInfinity(f))
            throw new LispErrorException(new LispTypeError(
                $"Cannot convert {FormatTop(arg, true)} (of type {FormatTop(TypeOf(arg), true)}) to the .NET type Single: value is out of range", arg));
        return f;
    }

    /// <summary>The CLR value a bignum stands for when it crosses as object: Int64
    /// or UInt64 while it fits, BigInteger beyond, matching the read side.</summary>
    private static object BoxBigInteger(Bignum bn)
    {
        var v = bn.Value;
        if (v >= long.MinValue && v <= long.MaxValue) return (long)v;
        if (v.Sign > 0 && v <= UInt64MaxInt) return (ulong)v;
        return v;
    }

    /// <summary>Normalize a Lisp-wrapped awaitable (Task / Task&lt;T&gt; / ValueTask /
    /// ValueTask&lt;T&gt;) to a System.Threading.Tasks.Task. Returns null if ARG does not
    /// wrap an awaitable.</summary>
    private static System.Threading.Tasks.Task? ToTask(LispObject arg)
    {
        if (arg is not LispDotNetObject dno) return null;
        object value = dno.Value;
        var vt = value.GetType();
        if (value is System.Threading.Tasks.ValueTask valueTask)
            return valueTask.AsTask();
        if (vt.IsGenericType
            && vt.GetGenericTypeDefinition() == typeof(System.Threading.Tasks.ValueTask<>))
            return (System.Threading.Tasks.Task)vt.GetMethod("AsTask")!.Invoke(value, null)!;
        return value as System.Threading.Tasks.Task;
    }

    /// <summary>Marshal a COMPLETED task's result to Lisp. NIL for a non-generic /
    /// void task. Caller must ensure the task is RanToCompletion.</summary>
    private static LispObject TaskResultToLisp(System.Threading.Tasks.Task task)
    {
        var rt = task.GetType();
        if (rt.IsGenericType)
        {
            var resultProp = rt.GetProperty("Result");
            if (resultProp != null)
            {
                var res = resultProp.GetValue(task);
                // An (async ...) block whose value is multiple values carries an
                // MvReturn as its payload. Re-publish it through MultipleValues on
                // THIS thread: the values were produced on a continuation thread,
                // and the thread-static side of the MV protocol did not come along.
                if (res is MvReturn mv)
                    return MultipleValues.Values(mv.ToArray());
                // Task<VoidTaskResult> is the internal shape of a non-generic async
                // Task; its Result is a private placeholder struct -> NIL.
                if (res != null && res.GetType().FullName == "System.Threading.Tasks.VoidTaskResult")
                    return Nil.Instance;
                return DotNetToLisp(res);
            }
        }
        return Nil.Instance;
    }

    /// <summary>
    /// (dotnet:await awaitable) => value
    /// Block the current thread until a .NET Task / Task&lt;T&gt; / ValueTask /
    /// ValueTask&lt;T&gt; completes, returning the result marshalled to Lisp (NIL for
    /// a non-generic / void awaitable). A faulted awaitable rethrows its inner
    /// exception (not the wrapping AggregateException), so handler-case sees the
    /// real condition. This is the blocking primitive (step A): it holds the
    /// calling thread, so run it on a worker thread (bordeaux-threads) when the
    /// caller must stay responsive. Non-blocking (async ...) builds on %async-bind.
    /// </summary>
    public static LispObject DotNetAwait(LispObject[] args)
    {
        if (args.Length != 1)
            throw new LispErrorException(new LispProgramError(
                "DOTNET:AWAIT: requires exactly 1 argument (a Task, Task<T>, ValueTask, or ValueTask<T>)"));
        var task = ToTask(args[0]);
        if (task == null)
            throw new LispErrorException(new LispProgramError(
                "DOTNET:AWAIT: not an awaitable .NET object: " + args[0]));

        try
        {
            task.GetAwaiter().GetResult();   // block; unwraps AggregateException to the inner exception
        }
        catch (Exception ex)
        {
            // This is the other half of AsyncContinuation: a THROW inside a
            // continuation did not decide "no catcher" there, because the tags
            // that could catch it are on THIS stack and the fault is how it gets
            // here. Now it has arrived, so the question can be answered -- and
            // if the answer is still no, it becomes the CLHS 5.2 CONTROL-ERROR
            // at this boundary instead of escaping as a bare .NET exception.
            // Deferred again while this thread is itself a continuation: its own
            // fault route is still ahead.
            if (!AsyncContinuation.Active)
            {
                var unmatched = UnmatchedThrowError(ex);
                if (unmatched != null) throw unmatched;
            }
            throw;
        }
        return TaskResultToLisp(task);
    }

    /// <summary>
    /// (dotcl:%async-return value) => task
    /// Lift a Lisp VALUE into an already-completed Task. The terminal continuation
    /// of an (async ...) block, so the block as a whole always yields a Task.
    /// </summary>
    public static LispObject AsyncReturn(LispObject[] args)
    {
        if (args.Length != 1)
            throw new LispErrorException(new LispProgramError(
                "DOTCL:%ASYNC-RETURN: requires exactly 1 argument"));
        return new LispDotNetObject(System.Threading.Tasks.Task.FromResult(args[0]));
    }

    /// <summary>
    /// (dotcl:%async-return-mv value-list) => task
    /// Terminal continuation of an (async ...) block that keeps multiple values.
    /// The macro hands the block's values as a list (collected with
    /// MULTIPLE-VALUE-CALL, so nothing is dropped at the call boundary); this lifts
    /// them back into the MV protocol and parks the result in a completed Task.
    /// One value stays a bare value: the common case allocates nothing extra.
    /// </summary>
    public static LispObject AsyncReturnMv(LispObject[] args)
    {
        if (args.Length != 1)
            throw new LispErrorException(new LispProgramError(
                "DOTCL:%ASYNC-RETURN-MV: requires exactly 1 argument (a list of values)"));
        var vals = new System.Collections.Generic.List<LispObject>();
        for (LispObject c = args[0]; c is Cons cc; c = cc.Cdr) vals.Add(cc.Car);
        var parked = MultipleValues.Values(vals.ToArray());
        // MultipleValues.Values set the count for the values being PARKED IN THE
        // TASK, but what this function returns is one value, the task itself.
        // Leaving the count behind made a caller that reads it, anything using
        // MULTIPLE-VALUE-CALL on this call, see (async (values)) return no values
        // at all, so the task never reached AWAIT.
        var task = new LispDotNetObject(
            System.Threading.Tasks.Task.FromResult(parked));
        MultipleValues.Reset();
        return task;
    }

    /// <summary>Run a Lisp 0-arg thunk with a captured dynamic environment installed
    /// (specials + handler clusters), unwinding it afterwards. Used to run a deferred
    /// async cleanup/handler thunk on a continuation thread under the environment that
    /// was in scope where the construct was established.</summary>
    private static LispObject InvokeWithEnv(LispFunction thunk,
        Dictionary<Symbol, LispObject>? dyn, List<HandlerBinding[]>? handlers)
    {
        var baseDepth = DynamicBindings.Depth;
        var hBaseDepth = HandlerClusterStack.Depth;
        AsyncContinuation.Enter();
        try
        {
            DynamicBindings.Restore(dyn);
            HandlerClusterStack.Restore(handlers);
            return thunk.Invoke0();
        }
        finally
        {
            AsyncContinuation.Exit();
            DynamicBindings.TruncateTo(baseDepth);
            HandlerClusterStack.TruncateTo(hBaseDepth);
        }
    }

    /// <summary>Marker returned by an (async handler-case) dispatch when no clause
    /// matched, telling %async-try to propagate the original condition.</summary>
    internal sealed class AsyncDeclineMarker : LispObject
    {
        public static readonly AsyncDeclineMarker Instance = new();
        private AsyncDeclineMarker() { }
        public override string ToString() => "#<ASYNC-DECLINE>";
    }

    /// <summary>Thrown by the filter handler %async-try installs so that a Lisp
    /// condition SIGNALED within an async handler-case body (which would otherwise
    /// reach the debugger) becomes a Task fault that %async-try can dispatch.</summary>
    internal sealed class AsyncSignalException : Exception
    {
        public LispObject Condition { get; }
        public AsyncSignalException(LispObject condition) : base("async signal")
            => Condition = condition;
    }

    // The per-clause handler %async-try pushes: rethrows the matched condition as an
    // AsyncSignalException so it unwinds to %async-try as a fault.
    private static readonly LispFunction AsyncRaiseFn = new LispFunction(
        a => throw new AsyncSignalException(a[0]), "%ASYNC-RAISE", 1);

    /// <summary>(dotcl:%async-decline) => marker. Emitted by the handler-case
    /// dispatch's default (no-match) clause.</summary>
    public static LispObject AsyncDecline(LispObject[] args) => AsyncDeclineMarker.Instance;

    private static Exception UnwrapAggregate(Exception e)
    {
        while (e is AggregateException ae && ae.InnerException != null) e = ae.InnerException;
        return e;
    }

    /// <summary>Build the LispErrorException thrown when a reflected .NET call
    /// faults, preserving the inner CLR exception's type on the condition
    /// (ClrExceptionType) so dotnet:exception-type / dotnet:handler-bind can
    /// dispatch on it. CONTEXT is the "DOTNET:OP Type.Member" prefix. (dotcl/dotcl#45)</summary>
    private static LispErrorException DotNetInvokeError(string context, System.Reflection.TargetInvocationException tie)
        => DotNetInvokeError(context, tie.InnerException, tie);

    private static LispErrorException DotNetInvokeError(string context, Exception? inner, Exception outer)
    {
        // A method that itself invokes through reflection (IQueryable execution, a
        // DynamicInvoke) throws a TargetInvocationException of its own: report what it wraps.
        while (inner is System.Reflection.TargetInvocationException nested && nested.InnerException != null)
            inner = nested.InnerException;
        // A Lisp non-local exit or condition that started inside a callback (a lambda
        // handed to LINQ, an event handler) is passing THROUGH this reflection call on
        // its way to its own target: it is not a failure of the .NET method. Let it
        // continue unchanged; wrapping it turned (return-from b ...) across a callback
        // into an error reading "DOTNET:INVOKE Func`2.Invoke: block return", and lost
        // the original condition of a Lisp error.
        if (inner is BlockReturnException || inner is CatchThrowException || inner is GoException
            || inner is HandlerCaseInvocationException || inner is RestartInvocationException
            || inner is LispErrorException)
            System.Runtime.ExceptionServices.ExceptionDispatchInfo.Capture(inner).Throw();
        // Signalled already, inside a callback this call made.
        var signalled = inner != null ? AlreadySignalled(inner) : null;
        if (signalled != null)
        {
            if (signalled is LispErrorException lee) return lee;
            System.Runtime.ExceptionServices.ExceptionDispatchInfo.Capture(signalled).Throw();
        }
        return new LispErrorException(new LispError($"{context}: {inner?.Message ?? outer.Message}")
        {
            ClrExceptionType = inner?.GetType(),
            ClrException = inner
        });
    }

    private static LispObject ConditionFromException(Exception ex)
    {
        if (ex is AsyncSignalException ase) return ase.Condition;
        if (ex is LispErrorException le) return le.Condition;
        if (ex is HandlerCaseInvocationException hce) return hce.Condition;
        // raw .NET -> program-error; append the .NET type + StackTrace only under
        // dotcl:*debug-stacktrace* so ordinary error reports stay clean. Preserve
        // the CLR type so dotnet:exception-type / dotnet:handler-bind can dispatch.
        return new LispProgramError(ClrExceptionText(ex))
        { ClrExceptionType = ex.GetType(), ClrException = ex };
    }

    private static LispObject InvokeWithEnv1(LispFunction fn, LispObject arg,
        Dictionary<Symbol, LispObject>? dyn, List<HandlerBinding[]>? handlers)
    {
        var baseDepth = DynamicBindings.Depth;
        var hBaseDepth = HandlerClusterStack.Depth;
        AsyncContinuation.Enter();
        try
        {
            DynamicBindings.Restore(dyn);
            HandlerClusterStack.Restore(handlers);
            return fn.Invoke1(arg);
        }
        finally
        {
            AsyncContinuation.Exit();
            DynamicBindings.TruncateTo(baseDepth);
            HandlerClusterStack.TruncateTo(hBaseDepth);
        }
    }

    /// <summary>
    /// (dotcl:%async-try clause-types body-thunk dispatch-fn) => task
    /// Async handler-case. CLAUSE-TYPES is the list of clause type-specifiers. A
    /// filter handler for those types is pushed around BODY-THUNK so a matching Lisp
    /// condition SIGNALED in the body (e.g. via error) unwinds as a fault instead of
    /// reaching the debugger; non-matching signals propagate normally. When the body
    /// Task faults, DISPATCH-FN(condition) (the macro-built typecase over the clauses)
    /// runs the matching clause's Task, or returns (dotcl:%async-decline) so the
    /// original condition propagates. Lisp control-flow exceptions bypass dispatch.
    /// Dispatch runs under the env captured at setup (outside the filter cluster).
    /// </summary>
    public static LispObject AsyncTry(LispObject[] args)
    {
        if (args.Length != 3)
            throw new LispErrorException(new LispProgramError(
                "DOTCL:%ASYNC-TRY: requires exactly 3 arguments (clause-types body-thunk dispatch-fn)"));
        if (args[1] is not LispFunction bodyThunk || args[2] is not LispFunction dispatchFn)
            throw new LispErrorException(new LispProgramError(
                "DOTCL:%ASYNC-TRY: body and dispatch must be functions"));

        // Capture env BEFORE installing the filter cluster, so clause bodies run
        // outside it (a re-signal in a handler must not re-enter our filter).
        var dynSnapshot = DynamicBindings.Snapshot();
        var handlerSnapshot = HandlerClusterStack.Snapshot();
        var tcs = new System.Threading.Tasks.TaskCompletionSource<LispObject>();

        var types = Runtime.ToList(args[0]);
        var cluster = new HandlerBinding[types.Count];
        for (int i = 0; i < types.Count; i++) cluster[i] = new HandlerBinding(types[i], AsyncRaiseFn);

        System.Threading.Tasks.Task bodyTask;
        HandlerClusterStack.PushCluster(cluster);
        try { bodyTask = ToTask(bodyThunk.Invoke0()) ?? throw NotATask(); }
        catch (Exception e)
        {
            HandlerClusterStack.PopCluster();
            DispatchAsyncFault(e, dispatchFn, dynSnapshot, handlerSnapshot, tcs);
            return new LispDotNetObject(tcs.Task);
        }
        HandlerClusterStack.PopCluster();

        bodyTask.ContinueWith(bt =>
        {
            if (bt.IsCanceled) { tcs.SetCanceled(); return; }
            if (!bt.IsFaulted) { tcs.SetResult(((System.Threading.Tasks.Task<LispObject>)bt).Result); return; }
            DispatchAsyncFault(bt.Exception!, dispatchFn, dynSnapshot, handlerSnapshot, tcs);
        });
        return new LispDotNetObject(tcs.Task);
    }

    private static void DispatchAsyncFault(Exception ex, LispFunction dispatchFn,
        Dictionary<Symbol, LispObject>? dyn, List<HandlerBinding[]>? handlers,
        System.Threading.Tasks.TaskCompletionSource<LispObject> tcs)
    {
        var inner = UnwrapAggregate(ex);
        // Control-flow transfers are not conditions: let them propagate.
        if (inner is BlockReturnException || inner is CatchThrowException ||
            inner is GoException || inner is RestartInvocationException)
        { tcs.SetException(inner); return; }

        LispObject result;
        try { result = InvokeWithEnv1(dispatchFn, ConditionFromException(inner), dyn, handlers); }
        catch (Exception he) { tcs.SetException(he); return; }   // a handler clause threw

        if (ReferenceEquals(result, AsyncDeclineMarker.Instance))
        { tcs.SetException(inner); return; }                     // no clause matched -> re-raise

        var next = ToTask(result);
        if (next == null) { tcs.SetResult(result); return; }
        next.ContinueWith(nt =>
        {
            if (nt.IsFaulted) tcs.SetException(nt.Exception!.InnerExceptions);
            else if (nt.IsCanceled) tcs.SetCanceled();
            else tcs.SetResult(((System.Threading.Tasks.Task<LispObject>)nt).Result);
        });
    }

    /// <summary>
    /// (dotcl:%async-unwind-protect body-thunk cleanup-thunk) => task
    /// Async unwind-protect. Runs BODY-THUNK (-> Task); once it settles (success,
    /// fault, or cancel) runs CLEANUP-THUNK (-> Task) for effect, then propagates
    /// BODY's original outcome. A fault raised by the cleanup itself supersedes the
    /// body's outcome (as in synchronous CL). The cleanup runs under the dynamic
    /// environment captured where the unwind-protect was established.
    /// </summary>
    public static LispObject AsyncUnwindProtect(LispObject[] args)
    {
        if (args.Length != 2)
            throw new LispErrorException(new LispProgramError(
                "DOTCL:%ASYNC-UNWIND-PROTECT: requires exactly 2 arguments (body-thunk cleanup-thunk)"));
        if (args[0] is not LispFunction bodyThunk || args[1] is not LispFunction cleanupThunk)
            throw new LispErrorException(new LispProgramError(
                "DOTCL:%ASYNC-UNWIND-PROTECT: arguments must be functions"));

        var dynSnapshot = DynamicBindings.Snapshot();
        var handlerSnapshot = HandlerClusterStack.Snapshot();

        System.Threading.Tasks.Task bodyTask;
        try { bodyTask = ToTask(bodyThunk.Invoke0()) ?? throw NotATask(); }
        catch (Exception e)
        {
            // Body failed to even start: still run cleanup, then rethrow.
            var ftcs = new System.Threading.Tasks.TaskCompletionSource<LispObject>();
            RunCleanupThen(cleanupThunk, dynSnapshot, handlerSnapshot, ftcs,
                onCleanupDone: () => ftcs.SetException(e));
            return new LispDotNetObject(ftcs.Task);
        }

        var tcs = new System.Threading.Tasks.TaskCompletionSource<LispObject>();
        bodyTask.ContinueWith(bt =>
            RunCleanupThen(cleanupThunk, dynSnapshot, handlerSnapshot, tcs,
                onCleanupDone: () =>
                {
                    if (bt.IsFaulted) tcs.SetException(bt.Exception!.InnerExceptions);
                    else if (bt.IsCanceled) tcs.SetCanceled();
                    else tcs.SetResult(((System.Threading.Tasks.Task<LispObject>)bt).Result);
                }));
        return new LispDotNetObject(tcs.Task);
    }

    private static LispErrorException NotATask()
        => new LispErrorException(new LispProgramError(
            "DOTCL:%ASYNC-UNWIND-PROTECT: thunk did not return an awaitable"));

    /// <summary>Run CLEANUP (-> Task) under the captured env; on its completion call
    /// onCleanupDone, unless the cleanup itself faults (which then supersedes).</summary>
    private static void RunCleanupThen(LispFunction cleanupThunk,
        Dictionary<Symbol, LispObject>? dyn, List<HandlerBinding[]>? handlers,
        System.Threading.Tasks.TaskCompletionSource<LispObject> tcs, Action onCleanupDone)
    {
        System.Threading.Tasks.Task cleanupTask;
        try { cleanupTask = ToTask(InvokeWithEnv(cleanupThunk, dyn, handlers)) ?? throw NotATask(); }
        catch (Exception ce) { tcs.SetException(ce); return; }   // cleanup error wins
        cleanupTask.ContinueWith(ct =>
        {
            if (ct.IsFaulted) tcs.SetException(ct.Exception!.InnerExceptions);  // cleanup error wins
            else if (ct.IsCanceled) tcs.SetCanceled();
            else onCleanupDone();
        });
    }

    /// <summary>
    /// (dotcl:%async-restart restart-names body-thunk dispatch-fn) => task
    /// Async restart-case. RESTART-NAMES is a Lisp list of restart name strings;
    /// a LispRestart cluster (one per name, each with a fresh tag) is pushed around
    /// BODY-THUNK so find-restart / compute-restarts / invoke-restart see them, even
    /// across an await (the cluster is snapshotted into continuations by %async-bind).
    /// When the body Task faults with a RestartInvocationException whose tag belongs
    /// to this cluster, DISPATCH-FN(name-string, args-list) (the macro-built dispatch
    /// over the clauses) runs the matching clause's Task; its value becomes the
    /// restart-case value. A non-matching restart invocation (an outer restart) or any
    /// other exception propagates. Mirrors %async-try for the restart-case shape.
    /// </summary>
    public static LispObject AsyncRestart(LispObject[] args)
    {
        if (args.Length != 3)
            throw new LispErrorException(new LispProgramError(
                "DOTCL:%ASYNC-RESTART: requires exactly 3 arguments (restart-names body-thunk dispatch-fn)"));
        if (args[1] is not LispFunction bodyThunk || args[2] is not LispFunction dispatchFn)
            throw new LispErrorException(new LispProgramError(
                "DOTCL:%ASYNC-RESTART: body and dispatch must be functions"));

        // Capture env BEFORE pushing our cluster, so clause bodies run outside it
        // (re-invoking the same restart from a clause would be a control error, not
        // a re-entry of our cluster).
        var dynSnapshot = DynamicBindings.Snapshot();
        var handlerSnapshot = HandlerClusterStack.Snapshot();
        var restartSnapshot = RestartClusterStack.Snapshot();
        var tcs = new System.Threading.Tasks.TaskCompletionSource<LispObject>();

        var names = Runtime.ToList(args[0]);
        var cluster = new LispRestart[names.Count];
        // tag -> clause name, so a caught RestartInvocationException maps back to the
        // clause to dispatch. Tags are reference-unique per LispRestart.
        var tagNames = new Dictionary<object, string>(names.Count);
        for (int i = 0; i < names.Count; i++)
        {
            string nm = names[i] switch { LispString s => s.Value, Symbol sy => sy.Name, _ => names[i].ToString() ?? "" };
            // Handler is unused for non-bind restarts (invoke-restart throws by tag);
            // supply a thrower for symmetry with the synchronous path.
            var r = new LispRestart(nm, _ => throw new RestartInvocationException(new object(), Array.Empty<LispObject>()));
            cluster[i] = r;
            tagNames[r.Tag] = nm;
        }

        System.Threading.Tasks.Task bodyTask;
        RestartClusterStack.PushCluster(cluster);
        try { bodyTask = ToTask(bodyThunk.Invoke0()) ?? throw NotATask(); }
        catch (Exception e)
        {
            RestartClusterStack.PopCluster();
            DispatchAsyncRestart(e, tagNames, dispatchFn, dynSnapshot, handlerSnapshot, tcs);
            return new LispDotNetObject(tcs.Task);
        }
        RestartClusterStack.PopCluster();

        bodyTask.ContinueWith(bt =>
        {
            if (bt.IsCanceled) { tcs.SetCanceled(); return; }
            if (!bt.IsFaulted) { tcs.SetResult(((System.Threading.Tasks.Task<LispObject>)bt).Result); return; }
            DispatchAsyncRestart(bt.Exception!, tagNames, dispatchFn, dynSnapshot, handlerSnapshot, tcs);
        });
        return new LispDotNetObject(tcs.Task);
    }

    private static void DispatchAsyncRestart(Exception ex, Dictionary<object, string> tagNames,
        LispFunction dispatchFn, Dictionary<Symbol, LispObject>? dyn, List<HandlerBinding[]>? handlers,
        System.Threading.Tasks.TaskCompletionSource<LispObject> tcs)
    {
        var inner = UnwrapAggregate(ex);
        // Only a restart invocation targeting one of OUR restarts is handled here;
        // everything else (outer restart, condition, control transfer) propagates.
        if (inner is not RestartInvocationException rie || !tagNames.TryGetValue(rie.Tag, out var name))
        { tcs.SetException(inner); return; }

        // args list (the invoke-restart arguments) -> Lisp list for the dispatch fn.
        LispObject argList = Nil.Instance;
        for (int i = rie.Arguments.Length - 1; i >= 0; i--) argList = new Cons(rie.Arguments[i], argList);

        LispObject result;
        try { result = InvokeWithEnv2(dispatchFn, new LispString(name), argList, dyn, handlers); }
        catch (Exception he) { tcs.SetException(he); return; }

        var next = ToTask(result);
        if (next == null) { tcs.SetResult(result); return; }
        next.ContinueWith(nt =>
        {
            if (nt.IsFaulted) tcs.SetException(nt.Exception!.InnerExceptions);
            else if (nt.IsCanceled) tcs.SetCanceled();
            else tcs.SetResult(((System.Threading.Tasks.Task<LispObject>)nt).Result);
        });
    }

    private static LispObject InvokeWithEnv2(LispFunction fn, LispObject a0, LispObject a1,
        Dictionary<Symbol, LispObject>? dyn, List<HandlerBinding[]>? handlers)
    {
        var baseDepth = DynamicBindings.Depth;
        var hBaseDepth = HandlerClusterStack.Depth;
        AsyncContinuation.Enter();
        try
        {
            DynamicBindings.Restore(dyn);
            HandlerClusterStack.Restore(handlers);
            return fn.Invoke(new[] { a0, a1 });
        }
        finally
        {
            AsyncContinuation.Exit();
            DynamicBindings.TruncateTo(baseDepth);
            HandlerClusterStack.TruncateTo(hBaseDepth);
        }
    }

    /// <summary>
    /// (dotcl:%async-bind awaitable fn) => task
    /// Non-blocking monadic bind for (async ...). When AWAITABLE completes, call FN
    /// (a 1-arg Lisp function = the continuation) with the marshalled result; FN
    /// returns the next Task in the chain. Returns a Task that completes with that
    /// next Task's result. Faults/cancellation propagate. The continuation runs on a
    /// thread-pool thread (ContinueWith); the caller's dynamic (special-variable)
    /// bindings are snapshotted here and re-installed around the continuation so
    /// specials established before the await stay visible across it. Still out of
    /// scope for this cut: handler-case/unwind-protect spanning an await, and
    /// multiple values from an awaited form.
    /// </summary>
    public static LispObject AsyncBind(LispObject[] args)
    {
        if (args.Length != 2)
            throw new LispErrorException(new LispProgramError(
                "DOTCL:%ASYNC-BIND: requires exactly 2 arguments (awaitable continuation)"));
        var task = ToTask(args[0]);
        if (task == null)
            throw new LispErrorException(new LispProgramError(
                "DOTCL:%ASYNC-BIND: first argument is not awaitable: " + args[0]));
        if (args[1] is not LispFunction cont)
            throw new LispErrorException(new LispProgramError(
                "DOTCL:%ASYNC-BIND: second argument is not a function"));

        // Capture the caller's dynamic environment now, while the relevant special
        // bindings and handler clusters are still in scope; the continuation runs on
        // another thread with fresh (ThreadStatic) stacks. Specials and
        // handler-bind clusters (so handlers established around an await stay active
        // when a continuation signals) are re-installed around the continuation.
        var dynSnapshot = DynamicBindings.Snapshot();
        var handlerSnapshot = HandlerClusterStack.Snapshot();
        var restartSnapshot = RestartClusterStack.Snapshot();   // restart-case across await

        var tcs = new System.Threading.Tasks.TaskCompletionSource<LispObject>();
        task.ContinueWith(t =>
        {
            if (t.IsFaulted) { tcs.SetException(t.Exception!.InnerExceptions); return; }
            if (t.IsCanceled) { tcs.SetCanceled(); return; }
            LispObject next;
            var baseDepth = DynamicBindings.Depth;
            var hBaseDepth = HandlerClusterStack.Depth;
            var rBaseDepth = RestartClusterStack.Depth;
            AsyncContinuation.Enter();
            try
            {
                DynamicBindings.Restore(dynSnapshot);    // install captured specials
                HandlerClusterStack.Restore(handlerSnapshot);  // and handler clusters
                RestartClusterStack.Restore(restartSnapshot);  // and restart clusters
                // Multiple values reach the continuation as multiple ARGUMENTS,
                // which is what makes both kinds of continuation behave: a let*
                // binder is (lambda (x &rest ignored)) and keeps the primary, as
                // (let ((x (floor 7 2)))) does, while the terminal continuation is
                // (lambda (&rest vs)) and keeps them all. Unwrapping to the primary
                // here instead would silently drop the values of a sub-construct
                // (handler-case's :no-error clause, say) on their way out.
                var v = TaskResultToLisp(t);
                next = v is MvReturn mvr
                    ? (mvr.Count == 0
                        // No values: a binder still binds NIL (CL semantics).
                        ? cont.Invoke1(Nil.Instance)
                        : cont.Invoke(mvr.ToArray()))
                    : cont.Invoke1(v);   // continuation returns the next Task
            }
            catch (Exception e) { tcs.SetException(e); return; }
            finally
            {
                AsyncContinuation.Exit();
                DynamicBindings.TruncateTo(baseDepth);
                HandlerClusterStack.TruncateTo(hBaseDepth);
                RestartClusterStack.TruncateTo(rBaseDepth);
            }

            var nextTask = ToTask(next);
            if (nextTask == null) { tcs.SetResult(next); return; }   // lenient: plain value
            nextTask.ContinueWith(nt =>
            {
                if (nt.IsFaulted) tcs.SetException(nt.Exception!.InnerExceptions);
                else if (nt.IsCanceled) tcs.SetCanceled();
                else
                {
                    try { tcs.SetResult(TaskResultToLisp(nt)); }
                    catch (Exception e) { tcs.SetException(e); }
                }
            });
        });
        return new LispDotNetObject(tcs.Task);
    }

    // Platform-width bounds for nint/nuint, as the widest signed 64-bit value that
    // can still be represented: a long never exceeds nuint's real maximum on a
    // 64-bit process, so clamping the check at long.MaxValue there is exact.
    private static readonly long NIntMin = IntPtr.Size == 8 ? long.MinValue : int.MinValue;
    private static readonly long NIntMax = IntPtr.Size == 8 ? long.MaxValue : int.MaxValue;
    private static readonly long NUIntMax = IntPtr.Size == 8 ? long.MaxValue : uint.MaxValue;

    private static long IntegerFits(long v, long min, long max, Type targetType, LispObject arg)
    {
        if (v < min || v > max)
            throw new LispErrorException(new LispTypeError(
                $"integer out of System.{targetType.Name} range", arg, Startup.Sym("INTEGER")));
        return v;
    }

    /// <summary>Marshal a CL integer into a fixed-width CLR integer parameter, signalling a
    /// Lisp type-error when it does not fit instead of wrapping silently (an unchecked
    /// (byte)300 is 44: a store that looks like it worked). Returns null when targetType is
    /// not a fixed-width integer, so the caller goes on to try float/decimal/object.
    ///
    /// A SIGNED target also accepts the value written as an unsigned N-bit pattern and
    /// reinterprets it: CL has no way to write a negative bit pattern, so (ldb (byte 32 0) x);
    /// the idiomatic name for 32 bits: is always non-negative, and that is exactly what
    /// callers hand to BitConverter.Int32BitsToSingle and friends. Unsigned targets stay
    /// strict, because (ldb ...) already produces non-negative values there and a negative
    /// argument is far likelier to be a mistake than a request for all-ones. A value that
    /// fits the width in NEITHER form is still an error, so (byte)300 stays rejected.</summary>
    private static object? IntegerToFixedWidth(long v, Type targetType, LispObject arg)
    {
        if (targetType == typeof(int)) return unchecked((int)IntegerFits(v, int.MinValue, uint.MaxValue, targetType, arg));
        if (targetType == typeof(long)) return v;
        if (targetType == typeof(uint)) return (uint)IntegerFits(v, uint.MinValue, uint.MaxValue, targetType, arg);
        if (targetType == typeof(ulong)) return (ulong)IntegerFits(v, 0, long.MaxValue, targetType, arg);
        if (targetType == typeof(short)) return unchecked((short)IntegerFits(v, short.MinValue, ushort.MaxValue, targetType, arg));
        if (targetType == typeof(ushort)) return (ushort)IntegerFits(v, ushort.MinValue, ushort.MaxValue, targetType, arg);
        if (targetType == typeof(byte)) return (byte)IntegerFits(v, byte.MinValue, byte.MaxValue, targetType, arg);
        if (targetType == typeof(sbyte)) return unchecked((sbyte)IntegerFits(v, sbyte.MinValue, byte.MaxValue, targetType, arg));
        if (targetType == typeof(nint)) return unchecked((nint)IntegerFits(v, NIntMin, NIntMax, targetType, arg));
        if (targetType == typeof(nuint)) return (nuint)IntegerFits(v, 0, NUIntMax, targetType, arg);
        // A void* / T* parameter (NativeMemory.Free): the address, boxed the way reflection passes a pointer.
        if (targetType.IsPointer) return PointerFromAddress(unchecked((nint)IntegerFits(v, NIntMin, NIntMax, targetType, arg)), targetType);
#if NET7_0_OR_GREATER
        if (targetType == typeof(Int128)) return (Int128)v;
        if (targetType == typeof(UInt128)) return (UInt128)IntegerFits(v, 0, long.MaxValue, targetType, arg);
#endif
        return null;
    }

    /// <summary>Same, for an integer too wide for a fixnum. Only the unsigned 64-bit
    /// targets can hold one; every other fixed-width target is out of range by
    /// construction and says so rather than silently truncating.</summary>
    private static object? IntegerToFixedWidth(System.Numerics.BigInteger v, Type targetType, LispObject arg)
    {
        if (v >= long.MinValue && v <= long.MaxValue)
            return IntegerToFixedWidth((long)v, targetType, arg);
        bool unsigned64 = targetType == typeof(ulong)
                          || (targetType == typeof(nuint) && IntPtr.Size == 8);
        if (unsigned64 && v.Sign > 0 && v <= UInt64MaxInt)
            return targetType == typeof(ulong) ? (object)(ulong)v : (nuint)(ulong)v;
        // Signed 64-bit targets take the unsigned 64-bit pattern too: the same
        // reinterpretation the long overload does for the narrower widths, which is
        // how (ldb (byte 64 0) x) reaches BitConverter.Int64BitsToDouble.
        bool signed64 = targetType == typeof(long)
                        || (targetType == typeof(nint) && IntPtr.Size == 8);
        if (signed64 && v.Sign > 0 && v <= UInt64MaxInt)
        {
            long reinterpreted = unchecked((long)(ulong)v);
            return targetType == typeof(long) ? (object)reinterpreted : (nint)reinterpreted;
        }
#if NET7_0_OR_GREATER
        if (targetType == typeof(Int128))
        {
            var fitted = BigIntegerFits(v, Int128MinInt, UInt128MaxInt, targetType, arg);
            // Above Int128.MaxValue the caller wrote the unsigned 128-bit pattern.
            return fitted > Int128MaxInt ? unchecked((Int128)(UInt128)fitted) : (Int128)fitted;
        }
        if (targetType == typeof(UInt128))
            return (UInt128)BigIntegerFits(v, 0, UInt128MaxInt, targetType, arg);
#endif
        // Signal only for targets this method owns; anything else falls through so
        // the caller can keep trying (BigInteger, decimal, object, ...).
        if (IntegerToFixedWidthOwns(targetType))
            throw new LispErrorException(new LispTypeError(
                $"integer out of System.{targetType.Name} range", arg, Startup.Sym("INTEGER")));
        return null;
    }

    private static readonly System.Numerics.BigInteger UInt64MaxInt = ulong.MaxValue;
#if NET7_0_OR_GREATER
    // Built from shifts, not from Int128: a conversion from Int128 stops ReadyToRun from precompiling this class's static constructor.
    private static readonly System.Numerics.BigInteger Int128MinInt = -(System.Numerics.BigInteger.One << 127);
    private static readonly System.Numerics.BigInteger Int128MaxInt = (System.Numerics.BigInteger.One << 127) - 1;
    private static readonly System.Numerics.BigInteger UInt128MaxInt = (System.Numerics.BigInteger.One << 128) - 1;
#endif

    private static System.Numerics.BigInteger BigIntegerFits(
        System.Numerics.BigInteger v, System.Numerics.BigInteger min, System.Numerics.BigInteger max,
        Type targetType, LispObject arg)
    {
        if (v < min || v > max)
            throw new LispErrorException(new LispTypeError(
                $"integer out of System.{targetType.Name} range", arg, Startup.Sym("INTEGER")));
        return v;
    }

    private static unsafe object PointerFromAddress(nint address, Type pointerType)
        => System.Reflection.Pointer.Box((void*)address, pointerType);

    private static unsafe LispObject AddressOfPointer(System.Reflection.Pointer p)
        => Fixnum.Make((long)(nint)System.Reflection.Pointer.Unbox(p));

    private static bool IntegerToFixedWidthOwns(Type t) =>
        t == typeof(int) || t == typeof(long) || t == typeof(uint) || t == typeof(ulong)
        || t == typeof(short) || t == typeof(ushort) || t == typeof(byte) || t == typeof(sbyte)
#if NET7_0_OR_GREATER
        || t == typeof(Int128) || t == typeof(UInt128)
#endif
        || t == typeof(nint) || t == typeof(nuint) || t.IsPointer;

    // --- NIL for a parameter that cannot be null -----------------------------------------
    // A numeric, character or enum parameter has no null. NIL used to reach it as
    // default(T), silently: (dotnet:static "System.Math" "Abs" nil) was 0. The type-aware marshalling
    // below still maps NIL to false for a bool and to null for a reference or Nullable<T> parameter;
    // this check refuses the call when NIL is given where every overload of the name has a value type
    // that is none of those.
    private static bool ParamTakesNil(Type t)
    {
        if (t.IsByRef) t = t.GetElementType()!;
        // A struct that is neither a primitive nor an enum keeps default(T) for NIL: CancellationToken is the
        // common one ("no token": stream.ReadAsync(buffer, nil)), and its default is what a caller means.
        return !t.IsValueType || t == typeof(bool) || Nullable.GetUnderlyingType(t) != null
               || t.ContainsGenericParameters || !(t.IsPrimitive || t.IsEnum || t == typeof(decimal));
    }

    // (type, member, arity, which arguments are NIL, kind) -> the value type to report, or null when the call is
    // fine: the overloads are looked at once per shape, not per call.
    private static System.Collections.Concurrent.ConcurrentDictionary<(Type, string, int, ulong, int), Type?>? _lz__nilValueTypeVerdicts;
    private static System.Collections.Concurrent.ConcurrentDictionary<(Type, string, int, ulong, int), Type?> _nilValueTypeVerdicts => System.Threading.Volatile.Read(ref _lz__nilValueTypeVerdicts) ?? System.Threading.Interlocked.CompareExchange(ref _lz__nilValueTypeVerdicts, new(), null) ?? _lz__nilValueTypeVerdicts!;

    private static void RejectNilForValueTypes(Type type, string name, LispObject[] lispArgs,
        bool isStatic, bool constructor = false, bool setter = false)
    {
        ulong mask = 0;
        for (int i = 0; i < lispArgs.Length && i < 64; i++)
            if (lispArgs[i] is Nil) mask |= 1UL << i;
        if (mask == 0) return;
        int kind = (isStatic ? 1 : 0) | (constructor ? 2 : 0) | (setter ? 4 : 0);
        var offending = _nilValueTypeVerdicts.GetOrAdd((type, name, lispArgs.Length, mask, kind),
            k => NilValueTypeVerdict(type, name, lispArgs.Length, mask, isStatic, constructor, setter));
        if (offending == null) return;
        throw new LispErrorException(new LispTypeError(
            $"{(constructor ? "NEW " : "")}{type.Name}{(constructor ? "" : "." + name)}: NIL is not a {offending.Name}: "
            + "a value type has no null (pass 0, 0.0, false or a value of that type; (dotnet:null) is null for a reference or Nullable parameter)",
            Nil.Instance, DotNetTypeSpec(offending)));
    }

    private static Type? NilValueTypeVerdict(Type type, string name, int argc, ulong nilMask,
        bool isStatic, bool constructor, bool setter)
    {
        var flags = System.Reflection.BindingFlags.Public
                    | (isStatic ? System.Reflection.BindingFlags.Static | System.Reflection.BindingFlags.FlattenHierarchy
                                : System.Reflection.BindingFlags.Instance);
        var candidates = new List<Type[]>();   // the parameter types of each candidate
        void AddMethod(System.Reflection.MethodBase m)
        {
            var ps = m.GetParameters();
            if (argc > ps.Length) return;
            for (int i = argc; i < ps.Length; i++)
                if (!ps[i].IsOptional) return;
            candidates.Add(ps.Take(argc).Select(p => p.ParameterType).ToArray());
        }
        if (constructor)
            foreach (var c in type.GetConstructors()) AddMethod(c);
        else
        {
            foreach (var m in type.GetMethods(flags))
                if (m.Name == name && !m.IsGenericMethodDefinition) AddMethod(m);
            // A property or field named outright: the indexers, then the value.
            foreach (var pr in type.GetProperties(flags))
            {
                if (pr.Name != name) continue;
                var ips = pr.GetIndexParameters().Select(p => p.ParameterType).ToList();
                if (setter) ips.Add(pr.PropertyType);
                if (ips.Count == argc) candidates.Add(ips.ToArray());
            }
            if (setter && argc == 1)
                foreach (var f in type.GetFields(flags))
                    if (f.Name == name) candidates.Add(new[] { f.FieldType });
        }
        if (candidates.Count == 0) return null;   // nothing to compare with: the call fails as it always did
        var refused = new List<Type>();
        foreach (var c in candidates)
        {
            Type? bad = null;
            for (int i = 0; i < argc && i < 64; i++)
                if ((nilMask & (1UL << i)) != 0 && !ParamTakesNil(c[i])) { bad = c[i]; break; }
            if (bad == null) return null;           // an overload takes the NILs as they are
            refused.Add(bad.IsByRef ? bad.GetElementType()! : bad);
        }
        // The type to name: the common ones first, so the message says "int" and not whatever overload came first.
        foreach (var pref in new[] { typeof(int), typeof(double), typeof(long), typeof(float), typeof(char) })
            if (refused.Contains(pref)) return pref;
        return refused[0];
    }

    /// <summary>The Lisp type a value-type parameter stands for, as the expected-type of the
    /// error a NIL passed to it signals: the integer types as (SIGNED-BYTE n) / (UNSIGNED-BYTE n), the
    /// floats and CHARACTER by name, anything else (an enum, a struct) as the .NET type name.</summary>
    internal static LispObject DotNetTypeSpec(Type t)
    {
        static LispObject Range(string kind, int bits) =>
            new Cons(Startup.Sym(kind), new Cons(Fixnum.Make(bits), Nil.Instance));
        if (t == typeof(int)) return Range("SIGNED-BYTE", 32);
        if (t == typeof(long)) return Range("SIGNED-BYTE", 64);
        if (t == typeof(short)) return Range("SIGNED-BYTE", 16);
        if (t == typeof(sbyte)) return Range("SIGNED-BYTE", 8);
        if (t == typeof(byte)) return Range("UNSIGNED-BYTE", 8);
        if (t == typeof(ushort)) return Range("UNSIGNED-BYTE", 16);
        if (t == typeof(uint)) return Range("UNSIGNED-BYTE", 32);
        if (t == typeof(ulong)) return Range("UNSIGNED-BYTE", 64);
        if (t == typeof(double)) return Startup.Sym("DOUBLE-FLOAT");
        if (t == typeof(float)) return Startup.Sym("SINGLE-FLOAT");
        if (t == typeof(char)) return Startup.Sym("CHARACTER");
        return new LispString(t.FullName ?? t.Name);
    }

    /// <summary>Convert a LispObject to a .NET type based on target parameter type.</summary>
    public static object? LispToDotNet(LispObject arg, Type targetType)
    {
        // (dotnet:null) marker -> an explicit .NET null, for any reference or
        // Nullable<T> target (e.g. a null/indeterminate CheckBox.IsChecked).
        if (ReferenceEquals(arg, DotNetNullMarker)) return null;

        // A collection selector may return a .NET enumerable, a Lisp list or a vector.
        if (targetType.IsGenericType
            && targetType.GetGenericTypeDefinition() == typeof(System.Collections.Generic.IEnumerable<>))
            return ToEnumerableOf(arg, targetType);

        // LispDotNetBoxed: use hint type
        if (arg is LispDotNetBoxed boxed)
        {
            if (targetType.IsAssignableFrom(boxed.HintType))
                return boxed.Value;
            return UserDefinedConversion(boxed.Value, targetType)
                   ?? Convert.ChangeType(boxed.Value, targetType);
        }

        // LispDotNetObject: unwrap
        if (arg is LispDotNetObject dno)
        {
            if (targetType.IsAssignableFrom(dno.Type))
                return dno.Value;
            // A wrapped value reaches its target through the same implicit operator
            // C# would apply (DateTime -> DateTimeOffset). Convert.ChangeType knows
            // only IConvertible, so without this the call reads as "method not found".
            return UserDefinedConversion(dno.Value, targetType)
                   ?? Convert.ChangeType(dno.Value, targetType);
        }

        // Nullable<T>: marshal to the underlying type so bool? mirrors plain bool
        // (t->true, nil->false) and int?/etc. accept their value. nil maps to null
        // for non-bool nullables (no false analog); (dotnet:null) is the explicit
        // null for all. Without this, nil -> Activator.CreateInstance(Nullable<T>)
        // = null, so bool? could never receive false.
        var underlyingType = Nullable.GetUnderlyingType(targetType);
        if (underlyingType != null)
        {
            if (arg is Nil && underlyingType != typeof(bool)) return null;
            return LispToDotNet(arg, underlyingType);
        }

        // Nil -> null or false
        if (arg is Nil)
        {
            if (targetType == typeof(bool)) return false;
            if (!targetType.IsValueType) return null;
            return Activator.CreateInstance(targetType);
        }

        // T -> true
        if (arg is T && targetType == typeof(bool))
            return true;

        // Fixnum -> numeric types
        if (arg is Fixnum fx)
        {
            // The small integer types are symmetric with DotNetToLisp's read side:
            // without them a (setf (aref a i) n) into a sbyte[]/ushort[]/uint[]/...
            // (dotnet:make-array store) fails with "Cannot convert Fixnum to SByte".
            var narrowed = IntegerToFixedWidth(fx.Value, targetType, arg);
            if (narrowed != null) return narrowed;
            if (targetType == typeof(double)) return (double)fx.Value;
            if (targetType == typeof(float)) return (float)fx.Value;
#if NET5_0_OR_GREATER
            if (targetType == typeof(Half)) return (Half)(float)fx.Value;
#endif
            if (targetType == typeof(decimal)) return (decimal)fx.Value;
            if (targetType == typeof(System.Numerics.BigInteger))
                return new System.Numerics.BigInteger(fx.Value);
            // A boxed int when it fits, as C# boxes an int literal and as LispToDotNetGeneric does: an object[] for
            // MethodBase.Invoke(null, new object[] { 3, 9 }) must hold Int32 for an (int, int) method.
            if (targetType == typeof(object))
                return fx.Value >= int.MinValue && fx.Value <= int.MaxValue ? (object)(int)fx.Value : fx.Value;
        }

        // DoubleFloat -> double/float/Half. Narrowing to float/Half rounds to nearest
        // and overflows to an infinity, exactly as the corresponding C# cast does.
        if (arg is DoubleFloat df)
        {
            if (targetType == typeof(double)) return df.Value;
            if (targetType == typeof(float)) return (float)df.Value;
#if NET5_0_OR_GREATER
            if (targetType == typeof(Half)) return (Half)df.Value;
#endif
            if (targetType == typeof(decimal)) return (decimal)df.Value;
            if (targetType == typeof(object)) return df.Value;
        }

        // SingleFloat -> float/double/Half
        if (arg is SingleFloat sf)
        {
            if (targetType == typeof(float)) return sf.Value;
            if (targetType == typeof(double)) return (double)sf.Value;
#if NET5_0_OR_GREATER
            if (targetType == typeof(Half)) return (Half)sf.Value;
#endif
            if (targetType == typeof(decimal)) return (decimal)sf.Value;
            if (targetType == typeof(object)) return sf.Value;
        }

        // LispDecimal -> decimal (exact) / float / double
        if (arg is LispDecimal ld)
        {
            if (targetType == typeof(decimal)) return ld.Value;
            if (targetType == typeof(double)) return (double)ld.Value;
            if (targetType == typeof(float)) return (float)ld.Value;
            if (targetType == typeof(object)) return ld.Value;
        }

        // Bignum -> BigInteger: the exact counterpart of the read side, so an integer
        // too wide for a fixnum can be passed into a BigInteger-typed parameter.
        if (arg is Bignum bnB)
        {
            if (targetType == typeof(System.Numerics.BigInteger)) return bnB.Value;
            // ...and into a fixed-width one it still fits. A ulong/nuint above
            // long.MaxValue comes back OUT of .NET as a bignum, so without this a
            // value an API just returned cannot be passed back IN.
            var wide = IntegerToFixedWidth(bnB.Value, targetType, arg);
            if (wide != null) return wide;
            if (targetType == typeof(double)) return RealToDoubleChecked(bnB, arg);
            if (targetType == typeof(float)) return RealToSingleChecked(bnB, arg);
            if (targetType == typeof(object)) return BoxBigInteger(bnB);
        }

        // Ratio -> double/float: COERCE rounding; out of range signals instead of infinity.
        if (arg is Ratio rtF)
        {
            if (targetType == typeof(double)) return RealToDoubleChecked(rtF, arg);
            if (targetType == typeof(float)) return RealToSingleChecked(rtF, arg);
            if (targetType == typeof(object)) return RealToDoubleChecked(rtF, arg);
        }

        // Bignum / Ratio -> decimal: exact-or-throw, so a computed CL real can be passed to
        // a decimal-typed .NET parameter without silent precision loss.
        if (arg is Bignum bnD && targetType == typeof(decimal))
        {
            if (bnD.Value < DecimalMinInt || bnD.Value > DecimalMaxInt)
                throw new LispErrorException(new LispTypeError(
                    "value out of System.Decimal range", arg, Startup.Sym("NUMBER")));
            return (decimal)bnD.Value;
        }
        if (arg is Ratio rtD && targetType == typeof(decimal))
            return RationalToDecimalExact(rtD.Numerator, rtD.Denominator, arg);

        // LispString -> string
        if (arg is LispString ls)
        {
            if (targetType == typeof(string)) return ls.Value;
            if (targetType == typeof(object)) return ls.Value;
        }

        // LispChar -> System.Char. A char-typed parameter otherwise had no
        // conversion at all, so a character reached only an (object) overload and
        // arrived as the Lisp object itself: Console.Write(#\a) printed the
        // character's printed representation instead of the character, and
        // Write(#\Newline) printed the name rather than moving the cursor.
        // Deliberately char and object only: C# has an implicit char -> int /
        // double, but taking it here would let a character bind to a numeric
        // overload, which is what CHAR-CODE is for.
        if (arg is LispChar lc)
        {
            if (targetType == typeof(char)) return lc.Value;
            if (targetType == typeof(object)) return lc.Value;
        }

        // Char-backed LispVector (BASE-STRING / fill-pointered string) -> string.
        // CL strings have two runtime representations (LispString and char
        // LispVector); both must marshal to System.String for .NET interop.
        if (arg is LispVector cv && cv.IsCharVector)
        {
            if (targetType == typeof(string)) return cv.ToCharString();
            if (targetType == typeof(object)) return cv.ToCharString();
        }

        // LispFunction -> delegate (Func<>, Action<>, EventHandler<>, etc.)
        if (arg is LispFunction fn && typeof(Delegate).IsAssignableFrom(targetType))
            return CreateLispDelegate(fn, targetType);

        // Enum target: accept an integer (underlying value) or a name. Names come
        // as a string/symbol/keyword and go through Enum.Parse (case-insensitive),
        // which also accepts flag combinations like "Tunnel, Bubble". Lets callers
        // pass RoutingStrategies / StringComparison etc. without first fetching the
        // enum field object. An actual wrapped enum value is handled above.
        if (targetType.IsEnum)
        {
            switch (arg)
            {
                case Fixnum efx: return Enum.ToObject(targetType, efx.Value);
                case LispString els: return EnumFromName(targetType, els.Value, arg);
                case LispVector ecv when ecv.IsCharVector:
                    return EnumFromName(targetType, ecv.ToCharString(), arg);
                case Symbol esym: return EnumFromName(targetType, esym.Name, arg);
            }
        }

        if (targetType.IsGenericType && LispToMemoryTarget(arg, targetType) is { } memory)
            return memory;

        // The vector's own storage, not a copy, when it is this array type.
        if ((targetType.IsArray || targetType == typeof(Array))
            && VectorAsArray(arg, targetType, out _) is { } own)
            return own;

        // Lisp sequence (list or vector) -> typed array T[]. Lets a Lisp list or
        // vector be passed where an array-typed parameter or property is expected
        // (e.g. set_FileTypeFilter with FilePickerFileType[], Patterns with
        // string[]). Each element is marshalled to the element type. An already
        // wrapped .NET array is handled by the LispDotNetObject branch above.
        if (targetType.IsArray && TryLispSequenceItems(arg, out var seqItems))
        {
            var elemType = targetType.GetElementType()!;
            var arr = System.Array.CreateInstance(elemType, seqItems.Count);
            for (int i = 0; i < seqItems.Count; i++)
                arr.SetValue(LispToDotNet(seqItems[i], elemType), i);
            return arr;
        }

        // Interface or base-class target (IComparable, IConvertible, IFormattable,
        // ValueType, ...) that a primitive value's natural .NET type satisfies: box at
        // that natural type. Lets dotnet:box / a typed parameter accept e.g. an int
        // where IComparable is wanted. Concrete primitive targets (int,
        // double, string, ...) are handled by the branches above.
        {
            object? natural = arg switch
            {
                Fixnum nfx      => nfx.Value,                // long
                Bignum nbn      => BoxBigInteger(nbn),       // long, ulong or BigInteger
                Ratio nrt       => RealToDoubleChecked(nrt, arg), // double
                DoubleFloat ndf => ndf.Value,                // double
                SingleFloat nsf => nsf.Value,                // float
                LispString nls  => nls.Value,                // string
                LispChar nlc    => nlc.Value,                // char
                LispVector ncv when ncv.IsCharVector => ncv.ToCharString(),
                _ => null
            };
            if (natural != null && targetType.IsAssignableFrom(natural.GetType()))
                return natural;
            // Integers also satisfy 32-bit-specific targets (e.g. IComparable<int>).
            if (arg is Fixnum gfx && targetType.IsAssignableFrom(typeof(int)))
                return (int)gfx.Value;
        }

        // Fallback: pass as object
        if (targetType == typeof(object)) return arg;

        // A parameter typed in terms of the Lisp object model itself (LispObject,
        // Cons, LispVector, ...) takes the value unchanged: no marshalling was
        // ever wanted. This is how Lisp code calls a host API that speaks
        // LispObject, e.g. DotclHost.ToClrArray.
        if (targetType.IsInstanceOfType(arg)) return arg;

        // A user-defined implicit conversion. C# applies these silently, and .NET
        // APIs are designed around that: ASP.NET takes StringValues, PathString and
        // HostString where the caller writes a string, and reflection offers no
        // conversion at all, so those calls read as "method not found". Only
        // implicit operators are used -- an explicit one is a cast the C# caller
        // had to write, so applying it here would convert where C# would not.
        var converted = TryUserDefinedConversion(arg, targetType);
        if (converted != null) return converted;

        // A pathname where a method takes a string: Lisp holds file names as pathnames, and
        // File / Path / Directory take their namestring. A wild pathname names no one file.
        if (arg is LispPathname pn && targetType == typeof(string))
        {
            if (Startup.Sym("WILD-PATHNAME-P").Function is LispFunction wildp && wildp.Invoke(new LispObject[] { arg }) is not Nil)
                throw new LispErrorException(new LispTypeError(
                    $"Cannot convert the wild pathname {FormatTop(arg, true)} to a .NET string: it names no single file", arg));
            return pn.ToNamestring();
        }

        string shown = FormatTop(arg, true);
        if (shown.Length > 40) shown = shown.Substring(0, 37) + "...";
        throw new LispErrorException(new LispTypeError(
            $"Cannot convert {shown} (of type {FormatTop(TypeOf(arg), true)}) to the .NET type {targetType.Name}", arg));
    }

    /// <summary>The result of an implicit conversion operator taking the marshalled
    /// form of ARG and producing TARGETTYPE, or null when neither type declares one.</summary>
    private static object? TryUserDefinedConversion(LispObject arg, Type targetType)
    {
        object? source;
        try { source = LispToDotNetGeneric(arg); }
        catch { return null; }
        return source == null ? null : UserDefinedConversion(source, targetType);
    }

    /// <summary>SOURCE converted to TARGETTYPE by an implicit conversion operator, or
    /// null when neither type declares one. Both sides are searched, as C# does.</summary>
    private static object? UserDefinedConversion(object source, Type targetType)
    {
        var sourceType = source.GetType();
        if (targetType.IsAssignableFrom(sourceType)) return source;

        foreach (var declaring in new[] { targetType, sourceType })
        {
            foreach (var m in declaring.GetMethods(System.Reflection.BindingFlags.Public
                                                   | System.Reflection.BindingFlags.Static))
            {
                if (m.Name != "op_Implicit" || m.ReturnType != targetType) continue;
                var ps = m.GetParameters();
                if (ps.Length != 1 || !ps[0].ParameterType.IsAssignableFrom(sourceType)) continue;
                try { return m.Invoke(null, new[] { source }); }
                catch (System.Reflection.TargetInvocationException) { return null; }
            }
        }
        return null;
    }

    /// <summary>A value as the IEnumerable&lt;T&gt; a delegate return type asks for.</summary>
    private static object ToEnumerableOf(LispObject arg, Type targetType)
    {
        var elem = targetType.GetGenericArguments()[0];

        if (arg is LispDotNetObject dno)
        {
            if (targetType.IsInstanceOfType(dno.Value)) return dno.Value;
            if (dno.Value is System.Collections.IEnumerable source)
                return CastEnumerableToArray(source, elem);
        }
        if (arg is LispString ls && targetType.IsAssignableFrom(typeof(string)))
            return ls.Value;
        if (arg is LispVector cv && cv.IsCharVector && targetType.IsAssignableFrom(typeof(string)))
            return cv.ToCharString();

        if (TryLispSequenceItems(arg, out var items))
        {
            var listType = typeof(System.Collections.Generic.List<>).MakeGenericType(elem);
            var list = (System.Collections.IList)Activator.CreateInstance(listType)!;
            foreach (var item in items) list.Add(LispToDotNet(item, elem));
            return list;
        }

        string shown = FormatTop(arg, true);
        if (shown.Length > 40) shown = shown.Substring(0, 37) + "...";
        throw new LispErrorException(new LispTypeError(
            $"Cannot convert {shown} (of type {FormatTop(TypeOf(arg), true)}) to the .NET return type "
            + MemberTypeName(targetType), arg));
    }

    private static object CastEnumerableToArray(System.Collections.IEnumerable source, Type elem)
    {
        var cast = typeof(System.Linq.Enumerable).GetMethods(
                System.Reflection.BindingFlags.Public | System.Reflection.BindingFlags.Static)
            .First(m => m.Name == "Cast" && m.GetGenericArguments().Length == 1
                        && m.GetParameters().Length == 1)
            .MakeGenericMethod(elem);
        var casted = cast.Invoke(null, new object[] { source });
        var toArray = typeof(System.Linq.Enumerable).GetMethods(
                System.Reflection.BindingFlags.Public | System.Reflection.BindingFlags.Static)
            .First(m => m.Name == "ToArray" && m.GetGenericArguments().Length == 1
                        && m.GetParameters().Length == 1)
            .MakeGenericMethod(elem);
        return toArray.Invoke(null, new[] { casted })!;
    }

    /// <summary>Collect the elements of a Lisp proper list or vector (non-char)
    /// into a flat list. Returns false for anything that isn't a sequence we
    /// marshal to a .NET array (e.g. a string, which is a char vector).</summary>
    private static bool TryLispSequenceItems(LispObject arg, out List<LispObject> items)
    {
        items = new List<LispObject>();
        switch (arg)
        {
            case Nil:
                return true;
            case Cons:
                var cur = arg;
                while (cur is Cons c) { items.Add(c.Car); cur = c.Cdr; }
                return cur is Nil; // proper list only
            case LispVector v when !v.IsCharVector:
                for (int i = 0; i < v.Length; i++) items.Add(v.GetElement(i));
                return true;
            default:
                return false;
        }
    }

    /// <summary>The name a type-name or member-name argument spells.
    /// A CL string has two runtime representations here -- LispString, and a
    /// char-backed LispVector for a base-string, one with a fill pointer, or the
    /// result of SUBSEQ on either -- and interop is reached with both, so neither
    /// may fall through to ToString and arrive as a printed vector of characters.
    /// A symbol contributes its name, without the colon a keyword prints with.</summary>
    // Types the caller passed already resolved (dotnet:resolve-type), by the name NameArg gave them.
    private static readonly System.Collections.Concurrent.ConcurrentDictionary<string, Type> _typesPassedResolved = new();

    internal static string NameArg(LispObject arg) => arg switch
    {
        // A resolved System.Type stands where a type name is taken: it keeps its identity
        // through the name-based entry points below.
        LispDotNetObject { Value: Type rt } => RememberResolvedType(rt),
        LispString s => s.Value,
        LispVector v when v.IsCharVector => v.ToCharString(),
        Symbol sym => sym.Name,
        _ => arg.ToString() ?? ""
    };

    /// <summary>Resolve a Lisp value naming a .NET type: a type-name string,
    /// a symbol, or an already-wrapped System.Type.</summary>
    internal static Type ResolveElementTypeArg(LispObject arg)
    {
        if (arg is LispDotNetObject dno && dno.Value is Type t) return t;
        string typeName = NameArg(arg);
        return ResolveDotNetType(typeName);
    }

    /// <summary>(dotnet:new-array element-type &rest elements) => T[]
    /// Create a typed .NET array of element-type, filled with the marshalled
    /// elements. element-type is a type-name string/symbol or a resolved
    /// System.Type. e.g. (dotnet:new-array "System.String" "a" "b" "c").
    /// To build from a Lisp list: (apply #'dotnet:new-array "System.String" lst).</summary>
    public static LispObject DotNetNewArray(LispObject[] args)
    {
        if (args.Length < 1)
            throw new LispErrorException(new LispProgramError(
                "DOTNET:NEW-ARRAY: requires at least 1 argument (element-type)"));
        var elemType = ResolveElementTypeArg(args[0]);
        int n = args.Length - 1;
        var arr = System.Array.CreateInstance(elemType, n);
        for (int i = 0; i < n; i++)
            arr.SetValue(LispToDotNet(args[i + 1], elemType), i);
        return new LispDotNetObject(arr);
    }

    /// <summary>(dotnet:make-array element-type dimensions &key initial-element initial-contents) => array</summary>
    public static LispObject DotNetMakeArray(LispObject[] args)
    {
        if (args.Length < 2)
            throw new LispErrorException(new LispProgramError(
                "DOTNET:MAKE-ARRAY: requires element-type and at least one dimension"));
        var elemType = ResolveElementTypeArg(args[0]);

        var dimList = new List<int>();
        int i = 1;
        if (args[1] is Cons || args[1] is Nil)
        {
            var cur = args[1];
            while (cur is Cons c) { dimList.Add(DotNetDimensionArg(c.Car)); cur = c.Cdr; }
            if (cur is not Nil)
                throw new LispErrorException(new LispTypeError(
                    "DOTNET:MAKE-ARRAY: the dimensions are not a proper list", args[1], Startup.Sym("LIST")));
            i = 2;
        }
        else
        {
            while (i < args.Length && args[i] is not Symbol)
                dimList.Add(DotNetDimensionArg(args[i++]));
            if (dimList.Count == 0)
                throw new LispErrorException(new LispTypeError(
                    "DOTNET:MAKE-ARRAY: dimension must be a non-negative fixnum", args[1],
                    Startup.Sym("UNSIGNED-BYTE")));
        }

        if ((args.Length - i) % 2 != 0)
            throw new LispErrorException(new LispProgramError(
                "DOTNET:MAKE-ARRAY: odd number of keyword arguments"));
        LispObject? initialElement = null;
        LispObject? initialContents = null;
        bool ieSet = false, icSet = false, allowOtherKeys = false;
        for (int k = i; k < args.Length - 1; k += 2)
            if (args[k] is Symbol aks && aks.Name == "ALLOW-OTHER-KEYS")
            { allowOtherKeys = args[k + 1] is not Nil; break; }
        for (int k = i; k < args.Length - 1; k += 2)
        {
            if (args[k] is not Symbol kw)
                throw new LispErrorException(new LispProgramError(
                    $"DOTNET:MAKE-ARRAY: expected keyword symbol, got {args[k]}"));
            switch (kw.Name)
            {
                case "INITIAL-ELEMENT": if (!ieSet) { initialElement = args[k + 1]; ieSet = true; } break;
                case "INITIAL-CONTENTS": if (!icSet) { initialContents = args[k + 1]; icSet = true; } break;
                case "ALLOW-OTHER-KEYS": break;
                default:
                    if (!allowOtherKeys)
                        throw new LispErrorException(new LispProgramError(
                            $"DOTNET:MAKE-ARRAY: unrecognized keyword :{kw.Name}"));
                    break;
            }
        }
        if (ieSet && icSet)
            throw new LispErrorException(new LispError(
                "DOTNET:MAKE-ARRAY: :INITIAL-ELEMENT and :INITIAL-CONTENTS are both given"));

        var dims = dimList.ToArray();
        int rank = dims.Length;
        if (rank == 0)
            throw new LispErrorException(new LispProgramError(
                "DOTNET:MAKE-ARRAY: requires at least one dimension"));
        int size = 1;
        foreach (var d in dims) size *= d;
        var arr = System.Array.CreateInstance(elemType, dims);

        if (ieSet)
        {
            var value = LispToDotNet(initialElement!, elemType);
            for (int f = 0; f < size; f++)
                arr.SetValue(value, DotNetRowMajorIndices(arr, f));
        }
        else if (icSet)
        {
            CheckContentsShape(initialContents!, dims, size, rank, 0);
            var items = new LispObject[size];
            FlattenContents(initialContents!, items, 0, rank);
            for (int f = 0; f < size; f++)
                arr.SetValue(LispToDotNet(items[f], elemType), DotNetRowMajorIndices(arr, f));
        }
        return new LispDotNetObject(arr);
    }

    private static int DotNetDimensionArg(LispObject o)
    {
        if (o is Fixnum fi && fi.Value >= 0 && fi.Value <= int.MaxValue) return (int)fi.Value;
        throw new LispErrorException(new LispTypeError(
            "DOTNET:MAKE-ARRAY: dimension must be a non-negative fixnum", o,
            Startup.Sym("UNSIGNED-BYTE")));
    }

    public static LispObject DotNetLoadAssembly(LispObject[] args)
    {
        if (args.Length != 1)
            throw new LispErrorException(new LispProgramError(
                "DOTNET:LOAD-ASSEMBLY: wrong number of arguments: " + args.Length + " (expected 1)"));

        string path = NameArg(args[0]);

        // If no path separators and no .dll extension, treat as assembly name.
        // Try Assembly.Load first (base runtime), then search shared framework dirs
        // so e.g. "System.Windows.Forms" finds Microsoft.WindowsDesktop.App.
        if (!path.Contains('/') && !path.Contains('\\')
            && !path.EndsWith(".dll", StringComparison.OrdinalIgnoreCase))
        {
            try
            {
                var byName = System.Reflection.Assembly.Load(path);
                return new LispString(byName.FullName ?? path);
            }
            catch { }

            var dllPath = FindSharedFrameworkDll(path);
            if (dllPath != null)
            {
                var byPath = System.Reflection.Assembly.LoadFrom(dllPath);
                return new LispString(byPath.FullName ?? path);
            }

            throw new LispErrorException(new LispProgramError(
                $"DOTNET:LOAD-ASSEMBLY: assembly not found: {path}"));
        }

        // LoadFrom (not Load(bytes)) so transitive references in the same
        // directory resolve automatically. Required for contribs that ship
        // their own lib/ directory with multiple interdependent DLLs (e.g.
        // dotnet-cs loading Roslyn).
        var asm = RuntimeLoadContext.LoadFrom(System.IO.Path.GetFullPath(path));
        return new LispString(asm.FullName ?? path);
    }

    // Registerable resolver tables, populated from Lisp (e.g. the dotnet-nuget contrib
    // that reads project.assets.json after `dotnet restore`). The Default ALC's
    // Resolving / ResolvingUnmanagedDll hooks (Startup.cs) consult these so a managed
    // assembly resolves to the exact version-unified path and a native library resolves
    // to its RID-specific path: without baking any NuGet logic into the runtime.
    private static readonly System.Collections.Concurrent.ConcurrentDictionary<string, string>
        _registeredAssemblyPaths = new(StringComparer.OrdinalIgnoreCase);
    private static readonly System.Collections.Concurrent.ConcurrentDictionary<string, string>
        _registeredNativePaths = new(StringComparer.OrdinalIgnoreCase);

    /// <summary>Register managed assembly simple-name -> absolute .dll path (dotcl:register-assembly-path).</summary>
    internal static void RegisterAssemblyPath(string name, string path)
    {
        _registeredAssemblyPaths[name] = path;
        _typeMissEpoch++;
    }
    /// <summary>Register native library name -> absolute path (dotcl:register-native-path).</summary>
    internal static void RegisterNativePath(string name, string path) => _registeredNativePaths[name] = path;
    /// <summary>Look up a registered managed assembly path by simple name, or null.</summary>
    internal static string? FindRegisteredAssembly(string name) =>
        _registeredAssemblyPaths.TryGetValue(name, out var p) ? p : null;
    /// <summary>Look up a registered native library path by name, or null.</summary>
    internal static string? FindRegisteredNative(string name) =>
        _registeredNativePaths.TryGetValue(name, out var p) ? p : null;

    // ----- resolve-type memoization + base-directory probe -----------------
    // resolve-type memoizes name -> Type so repeated lookups skip the
    // GetAssemblies scan. The cache is invalidated wholesale whenever the set
    // of loaded assemblies changes (AssemblyLoad fires MarkTypeCacheDirty), so
    // a module reload re-resolves every name once on next use rather than
    // returning a stale Type. Only successful resolutions of stable .NET
    // assembly types are cached: failures and dynamically-defined Lisp types
    // are never cached (a later load / redefinition must be able to change the
    // answer). Cleared strong refs also let a collectible ALC actually unload.
    private static readonly System.Collections.Concurrent.ConcurrentDictionary<string, Type>
        _typeCache = new(StringComparer.Ordinal);
    private static volatile bool _typeCacheDirty;
    // Names whose assembly-dependent search (loaded assemblies, namespace-prefix loads, facades)
    // found nothing, with the epoch of the assembly set they were searched against. A repeated
    // miss (a speculative lookup such as "System.Collections.Generic.List" before its arity
    // suffix is added) used to repeat the whole search, which includes failing Assembly.Load
    // calls: about 0.5 ms each, once per request in a hunchentoot server.
    private static readonly System.Collections.Concurrent.ConcurrentDictionary<string, int>
        _typeMissCache = new(StringComparer.Ordinal);
    private static volatile int _typeMissEpoch;
    // Whether the base-dir probe has already run since the last invalidation.
    // Bounds probing to once per assembly-set change: a name that stays
    // unresolved does not re-scan the directory on every miss.
    private static bool _probedSinceDirty;
    // Reentrancy guard: the probe's own LoadFromAssemblyPath calls fire
    // AssemblyLoad; without this the probe would mark its own cache dirty and
    // thrash. Thread-static because the AssemblyLoad handler runs synchronously
    // on the loading (== resolving) thread.
    [ThreadStatic] private static bool _inTypeResolve;

    /// <summary>Invalidate the resolve-type cache on the next resolution. Called
    /// from the AssemblyLoad hook (Startup): a new assembly may change what a
    /// name resolves to. No-op while a resolution (incl. its probe) is in flight
    /// so the probe does not invalidate itself.</summary>
    internal static void MarkTypeCacheDirty()
    {
        if (!_inTypeResolve)
        {
            _typeCacheDirty = true;
            _typeMissEpoch++;
            // The set of nameable types moved too; TypeNameIndex rebuilds on the
            // next completion rather than here, so a load stays cheap.
            _assemblySetEpoch++;
        }
    }

    /// <summary>DOTNET:CLEAR-TYPE-CACHE: drop all memoized resolve-type entries.
    /// The next resolve-type re-resolves against the current assembly set.</summary>
    internal static void ClearTypeCache()
    {
        _typeCache.Clear();
        _probedSinceDirty = false;
        _typeMissEpoch++;
        _assemblySetEpoch++;
    }

    /// <summary>Extra directories, besides AppContext.BaseDirectory, that
    /// ProbeLoadBaseDir scans for managed assemblies. A host whose referenced
    /// assemblies sit somewhere other than the app base registers them here;
    /// notably the in-process MSBuild compile task, where BaseDirectory is the
    /// .NET SDK's own dir, not the consumer project's output, so its
    /// PackageReference / ProjectReference types would otherwise be invisible to
    /// resolve-type at compile time.</summary>
    public static readonly List<string> AssemblyProbeSearchPaths = new();

    /// <summary>Eagerly load every managed assembly sitting in the app base
    /// directory (and any AssemblyProbeSearchPaths) so resolve-type's
    /// GetAssemblies scan can see PackageReference types whose assembly
    /// simple-name differs from the type's namespace (so the namespace-prefix
    /// Assembly.Load never finds them). Best-effort; run at most once per
    /// assembly-set change (see _probedSinceDirty).</summary>
    private static void ProbeLoadBaseDir()
    {
        var dirs = new List<string>();
        try { dirs.Add(AppContext.BaseDirectory); } catch { /* no base dir */ }
        dirs.AddRange(AssemblyProbeSearchPaths);
        foreach (var dir in dirs)
        {
            if (string.IsNullOrEmpty(dir) || !System.IO.Directory.Exists(dir)) continue;
            foreach (var dll in System.IO.Directory.EnumerateFiles(dir, "*.dll"))
            {
                try
                {
#if NETSTANDARD2_0
                    System.Reflection.Assembly.LoadFrom(System.IO.Path.GetFullPath(dll));
#else
                    System.Runtime.Loader.AssemblyLoadContext.Default
                        .LoadFromAssemblyPath(System.IO.Path.GetFullPath(dll));
#endif
                }
                catch { /* not a managed assembly, or already loaded; ignore */ }
            }
        }
    }

    private static (Version version, bool prerelease) ParseFrameworkVersion(string dir)
    {
        var name = System.IO.Path.GetFileName(dir);
        int dash = name.IndexOf('-');
        var core = dash >= 0 ? name.Substring(0, dash) : name;
        return (Version.TryParse(core, out var v) ? v : new Version(0, 0), dash >= 0);
    }

    internal static string? FindSharedFrameworkDll(string assemblyName)
    {
        // RuntimeEnvironment.GetRuntimeDirectory() returns e.g.
        // C:\Program Files\dotnet\shared\Microsoft.NETCore.App\10.0.5\
        // Go up two levels to reach the dotnet root's shared/ directory.
        var runtimeDir = System.Runtime.InteropServices.RuntimeEnvironment
                             .GetRuntimeDirectory();
        var sharedDir = System.IO.Path.GetDirectoryName(
                            System.IO.Path.GetDirectoryName(runtimeDir.TrimEnd('/', '\\')));
        if (sharedDir == null || !System.IO.Directory.Exists(sharedDir)) return null;

        // Several versions of a framework can sit side by side, and the newest by
        // string order is not the newest by version: "6.0.0-preview..." sorts
        // after "10.0.12". Prefer the versions with the running runtime's major
        // (what the framework resolver would bind), newest first, releases before
        // prereleases of the same number.
        int runtimeMajor = Environment.Version.Major;
        // Only the version directories that hold the file are ordered. The common
        // miss (a name that is no framework assembly) then neither sorts nor
        // instantiates the LINQ ordering code at startup.
        foreach (var fwDir in System.IO.Directory.GetDirectories(sharedDir))
        {
            string? only = null;
            List<string>? several = null;
            foreach (var verDir in System.IO.Directory.GetDirectories(fwDir))
            {
                if (!System.IO.File.Exists(System.IO.Path.Combine(verDir, assemblyName + ".dll"))) continue;
                if (only == null) only = verDir;
                else (several ??= new List<string> { only }).Add(verDir);
            }
            if (only == null) continue;
            var best = several == null
                ? only
                : several.Select(d => (dir: d, ver: ParseFrameworkVersion(d)))
                         .OrderByDescending(x => x.ver.version.Major == runtimeMajor)
                         .ThenByDescending(x => x.ver.version)
                         .ThenBy(x => x.ver.prerelease)
                         .Select(x => x.dir)
                         .First();
            return System.IO.Path.Combine(best, assemblyName + ".dll");
        }
        return null;
    }

    /// <summary>DOTNET:RESOLVE-TYPE: resolve a .NET System.Type by name (searching loaded
    /// assemblies, loading by namespace prefix, and COM ProgIDs on Windows), returning it
    /// wrapped as a .NET object. The result can be inspected or passed anywhere a
    /// System.Type is expected (it unwraps to the Type). Signals an error if not found.
    /// Exposes the previously-internal ResolveDotNetType (dotcl/dotcl#17).</summary>
    public static LispObject DotNetResolveType(LispObject[] args)
    {
        if (args.Length != 1)
            throw new LispErrorException(new LispProgramError(
                $"DOTNET:RESOLVE-TYPE: expected 1 argument, got {args.Length}"));
        // A name string, a symbol, or an already-resolved System.Type (idempotent, so a
        // composed generic type can be passed back through without special-casing).
        if (args[0] is not LispString && args[0] is not Symbol
            && !(args[0] is LispVector nv && nv.IsCharVector)
            && !(args[0] is LispDotNetObject dno && dno.Value is Type))
            throw new LispErrorException(new LispTypeError(
                "DOTNET:RESOLVE-TYPE: type must be a name string, a symbol, or a System.Type", args[0]));
        return new LispDotNetObject(ResolveElementTypeArg(args[0]));
    }

    /// <summary>DOTNET:CLEAR-TYPE-CACHE: drop all memoized resolve-type entries so
    /// the next resolution re-searches the current assembly set. Returns T.</summary>
    public static LispObject DotNetClearTypeCache(LispObject[] args)
    {
        ClearTypeCache();
        return T.Instance;
    }

    /// <summary>DOTNET:CLASS-FOR-TYPE: return the CLOS class DotCL uses (registering
    /// it lazily on first call) for a .NET type, so user code can obtain a specializer
    /// class object without hand-spelling a class symbol: which is especially awkward
    /// for closed generics, whose auto-derived name is a long assembly-qualified string.
    /// The argument is a System.Type (as from dotnet:resolve-type / dotnet:make-generic-type)
    /// or a type-name string/symbol. The returned class object is usable directly as a
    /// defmethod specializer via read-time #. (like SBCL/CCL accept a class object).
    /// (dotcl/dotcl#50)</summary>
    public static LispObject DotNetClassForType(LispObject[] args)
    {
        if (args.Length != 1)
            throw new LispErrorException(new LispProgramError(
                $"DOTNET:CLASS-FOR-TYPE: expected 1 argument, got {args.Length}"));
        var type = ResolveElementTypeArg(args[0]);
        return EnsureDotNetTypeClass(type);
    }

    /// <summary>Resolve a .NET type by full name, searching loaded assemblies.
    /// Falls back to COM ProgID lookup (Windows only) for names like "Excel.Application".</summary>
    /// <summary>Non-throwing variant of ResolveDotNetType: returns null instead of
    /// signalling when the type can't be resolved. Used where a resolution attempt
    /// is speculative (e.g. trying a name with and without a backtick-arity suffix).</summary>
    internal static Type? TryResolveDotNetType(string typeName)
        => ResolveDotNetTypeOrNull(typeName);

    private static string RememberResolvedType(Type t)
    {
        var key = t.AssemblyQualifiedName ?? t.FullName ?? t.Name;
        _typesPassedResolved[key] = t;
        return key;
    }

    internal static Type ResolveDotNetType(string typeName)
        => (_typesPassedResolved.TryGetValue(typeName, out var passed) ? passed : null)
           ?? ResolveDotNetTypeOrNull(typeName)
           ?? throw new LispErrorException(new LispError($"DOTNET: type not found: {typeName}"));

    /// <summary>
    /// The resolution itself, answering null for "no such type" rather than signalling.
    ///
    /// A speculative lookup must not signal. MAKE-GENERIC-TYPE tries a name without its
    /// backtick-arity before adding one, and when that attempt signalled, the caller's
    /// own HANDLER-BIND ran -- for an internal guess the caller never made. Worse, the
    /// old form of this function was `try { ... } catch { return null; }`, and a bare
    /// catch takes everything: a handler that answered with RETURN-FROM had its exit
    /// swallowed here, so the handler's effects stood while its transfer of control did
    /// not. That is how usocket's test suite reported a test as aborted while its value
    /// was correct -- the abort flag was set by a handler whose escape never happened.
    /// </summary>
    private static Type? ResolveDotNetTypeOrNull(string typeName)
    {
        // Outermost call owns the dirty-flag check so the probe's own loads
        // (which re-enter via AssemblyLoad, not via this method) don't clear the
        // cache mid-resolution.
        bool outer = !_inTypeResolve;
        if (outer)
        {
            _inTypeResolve = true;
            if (_typeCacheDirty) { ClearTypeCache(); _typeCacheDirty = false; }
        }
        try
        {
            if (_typeCache.TryGetValue(typeName, out var cached)) return cached;
            var t = SearchDotNetType(typeName, out var cacheable);
            if (t == null && !_probedSinceDirty)
            {
                // Miss: a PackageReference type whose assembly is present in the
                // app base dir but not yet loaded. Probe once, then retry.
                _probedSinceDirty = true;
                ProbeLoadBaseDir();
                _typeMissEpoch++;   // the probe loaded assemblies without marking the cache dirty
                t = SearchDotNetType(typeName, out cacheable);
            }
            if (t != null && cacheable) _typeCache[typeName] = t;
            return t;
        }
        finally { if (outer) _inTypeResolve = false; }
    }

    /// <summary>The actual type search: loaded assemblies, namespace-prefix load,
    /// mscorlib/netstandard facades, COM ProgID, then dynamically-defined Lisp
    /// types. Returns null (not throwing) on miss. CACHEABLE is false for a
    /// dynamic Lisp type hit: those can be redefined, so they must not be
    /// memoized.</summary>
    private static Type? SearchDotNetType(string typeName, out bool cacheable)
    {
        cacheable = true;
        var type = Type.GetType(typeName);
        if (type != null) return type;

        // "Foo.Bar&" is a byref (C# `ref` / `out`) parameter type. Type.GetType
        // handles the suffix for corelib names but not for a type that has to be
        // found by scanning loaded assemblies, so resolve the element and make
        // the byref here.
        if (typeName.EndsWith("&", StringComparison.Ordinal))
        {
            var elem = SearchDotNetType(typeName[..^1], out cacheable);
            return elem?.MakeByRefType();
        }

        // A name with type arguments, array ranks or pointer marks whose parts
        // Type.GetType cannot all find (it looks only in corelib and the calling
        // assembly): resolve each part by this same search.
        if (typeName.IndexOf('[') >= 0)
        {
            var structured = ResolveStructuredTypeName(typeName);
            if (structured != null) return structured;
        }

        // Strip ", AssemblyName" suffix before searching loaded assemblies with GetType(),
        // which only accepts unqualified type names.
        string bareTypeName = typeName;
        int commaIdx = typeName.IndexOf(',');
        if (commaIdx > 0) bareTypeName = typeName[..commaIdx].Trim();

        // The part of the search that depends only on the loaded assemblies: skipped when the
        // same name already missed against this epoch of the assembly set.
        int missEpoch = _typeMissEpoch;
        if (!(_typeMissCache.TryGetValue(typeName, out var knownMissEpoch) && knownMissEpoch == missEpoch))
        {
        foreach (var asm in AppDomain.CurrentDomain.GetAssemblies())
        {
            type = asm.GetType(bareTypeName);
            if (type != null) return type;
        }

        // Try to load the assembly based on namespace prefix
        // e.g., "System.Net.IPAddress" -> try loading "System.Net" assembly
        var parts = bareTypeName.Split('.');
        for (int len = parts.Length - 1; len >= 1; len--)
        {
            var asmName = string.Join(".", parts, 0, len);
            try
            {
                var asm = System.Reflection.Assembly.Load(asmName);
                type = asm.GetType(bareTypeName);
                if (type != null) return type;
            }
            catch { }
        }

        // A registered (NuGet) assembly whose name is longer than the type's
        // namespace: "Microsoft.EntityFrameworkCore.SqliteDbContextOptionsBuilderExtensions"
        // lives in Microsoft.EntityFrameworkCore.Sqlite, which no dotted prefix of the
        // type name reaches. Try the registered assemblies under the namespace.
        {
            int lastDot = bareTypeName.LastIndexOf('.');
            if (lastDot > 0)
            {
                var ns = bareTypeName[..lastDot];
                foreach (var regName in _registeredAssemblyPaths.Keys)
                {
                    if (!regName.StartsWith(ns + ".", StringComparison.OrdinalIgnoreCase)) continue;
                    try
                    {
                        var asm = System.Reflection.Assembly.Load(regName);
                        type = asm.GetType(bareTypeName);
                        if (type != null) return type;
                    }
                    catch { }
                }
            }
        }

        // BCL / framework types whose assembly is not yet loaded and whose name
        // doesn't match its containing assembly (so the namespace-prefix loop
        // above misses it). The mscorlib / netstandard facades type-forward most
        // of the BCL surface, so resolving through them triggers the real
        // assembly load. e.g. "System.Collections.Queue" actually lives in
        // System.Collections.NonGeneric: resolvable as "...Queue, mscorlib".
        // Crucial: this must run BEFORE the COM ProgID fallback, because some
        // legacy types (System.Collections.Queue, ArrayList, ...) are ALSO
        // registered as .NET Framework COM components (mscoree.dll). Activating
        // those via COM throws an uncatchable "Failed to load the runtime" and
        // crashes the process.
        foreach (var facade in new[] { "mscorlib", "netstandard" })
        {
            try
            {
                type = Type.GetType($"{bareTypeName}, {facade}");
                if (type != null) return type;
            }
            catch { }
        }

        // COM ProgID fallback for genuine ProgIDs (e.g. "Excel.Application",
        // "Schedule.Service"). COM registration is a Windows concept, so the
        // lookup is skipped everywhere else. Skip managed framework namespaces
        // too: they never name a wanted COM component, and "System.*" collides
        // with legacy .NET Framework COM registrations that crash on activation.
        if (!bareTypeName.StartsWith("System.", StringComparison.Ordinal)
            && System.Runtime.InteropServices.RuntimeInformation.IsOSPlatform(
                   System.Runtime.InteropServices.OSPlatform.Windows))
        {
            try
            {
                var comType = Type.GetTypeFromProgID(typeName);
                if (comType != null) return comType;
            }
            catch { }
        }
            _typeMissCache[typeName] = missEpoch;
        }


        // Fallback: case-insensitive lookup in dynamically-defined types (e.g. Lisp symbol
        // 'Animal uppercased to "ANIMAL" by reader, but dynamic type is named "Animal").
        if (_dotNetDynTypeByUpperName.TryGetValue(typeName, out var dynType))
        {
            cacheable = false;   // dynamic Lisp types can be redefined
            return dynType;
        }

        // Last resort: the user's short-name table.
        var aliased = ResolveViaTypeAlias(typeName);
        if (aliased != null)
        {
            cacheable = false;   // the table is mutable; do not freeze the mapping
            return aliased;
        }

        return null;
    }

    private static Type? ResolveStructuredTypeName(string s)
    {
        try
        {
            int i = 0;
            var t = ParseTypeName(s, ref i, true, false);
            while (i < s.Length && char.IsWhiteSpace(s[i])) i++;
            return i == s.Length ? t : null;
        }
        catch (Exception e) when (e is ArgumentException || e is InvalidOperationException
                                  || e is NotSupportedException || e is TypeLoadException
                                  || e is System.IO.IOException || e is BadImageFormatException)
        {
            return null;
        }
    }

    private static Type? ParseTypeName(string s, ref int i, bool allowAssembly, bool inBracket)
    {
        while (i < s.Length && char.IsWhiteSpace(s[i])) i++;
        int start = i;
        while (i < s.Length && "[],&*".IndexOf(s[i]) < 0) i++;
        string name = s.Substring(start, i - start).Trim();
        if (name.Length == 0) return null;

        List<Type?>? genericArgs = null;
        var marks = new List<int>();   // -1 byref, 0 pointer, 1 vector, n>1 array rank
        while (i < s.Length)
        {
            char c = s[i];
            if (c == '&') { marks.Add(-1); i++; }
            else if (c == '*') { marks.Add(0); i++; }
            else if (c == '[')
            {
                int j = i + 1;
                while (j < s.Length && char.IsWhiteSpace(s[j])) j++;
                if (j < s.Length && (s[j] == ']' || s[j] == ','))
                {
                    int rank = 1;
                    while (j < s.Length && s[j] == ',') { rank++; j++; }
                    if (j >= s.Length || s[j] != ']') return null;
                    i = j + 1;
                    marks.Add(rank);
                }
                else
                {
                    if (genericArgs != null || marks.Count > 0) return null;
                    i++;
                    genericArgs = new List<Type?>();
                    while (true)
                    {
                        while (i < s.Length && char.IsWhiteSpace(s[i])) i++;
                        bool wrapped = i < s.Length && s[i] == '[';
                        if (wrapped) i++;
                        genericArgs.Add(ParseTypeName(s, ref i, wrapped, wrapped));
                        if (wrapped)
                        {
                            while (i < s.Length && char.IsWhiteSpace(s[i])) i++;
                            if (i >= s.Length || s[i] != ']') return null;
                            i++;
                        }
                        while (i < s.Length && char.IsWhiteSpace(s[i])) i++;
                        if (i < s.Length && s[i] == ',') { i++; continue; }
                        break;
                    }
                    if (i >= s.Length || s[i] != ']') return null;
                    i++;
                }
            }
            else break;
        }

        string? assembly = null;
        if (allowAssembly && i < s.Length && s[i] == ',')
        {
            int a = i + 1;
            int end = a;
            while (end < s.Length && !(inBracket && s[end] == ']')) end++;
            assembly = s.Substring(a, end - a).Trim();
            i = end;
        }

        Type? t;
        if (genericArgs != null)
        {
            foreach (var ga in genericArgs) if (ga == null) return null;
            string def = name.IndexOf('`') >= 0 ? name : name + "`" + genericArgs.Count;
            var open = ResolveTypeNamePart(def, assembly);
            if (open == null || !open.IsGenericTypeDefinition
                || open.GetGenericArguments().Length != genericArgs.Count) return null;
            t = open.MakeGenericType(genericArgs.ToArray()!);
        }
        else t = ResolveTypeNamePart(name, assembly);
        if (t == null) return null;

        foreach (int m in marks)
            t = m == -1 ? t.MakeByRefType()
              : m == 0 ? t.MakePointerType()
              : m == 1 ? t.MakeArrayType()
              : t.MakeArrayType(m);
        return t;
    }

    private static Type? ResolveTypeNamePart(string name, string? assembly)
    {
        if (!string.IsNullOrEmpty(assembly))
        {
            try
            {
                var asm = System.Reflection.Assembly.Load(new System.Reflection.AssemblyName(assembly));
                var t = asm.GetType(name);
                if (t != null) return t;
            }
            catch (Exception e) when (e is System.IO.IOException || e is ArgumentException
                                      || e is BadImageFormatException) { }
        }
        return SearchDotNetType(name, out _);
    }

    [ThreadStatic] private static bool _inTypeAliasLookup;

    /// <summary>
    /// Resolve TYPENAME through DOTNET::*TYPE-ALIASES*, the user-extensible table of
    /// short names ("TEXTURE2D" -> "Microsoft.Xna.Framework.Graphics.Texture2D").
    /// Only DOTNET:DEFINE-CLASS consulted it, so a name registered there worked in a
    /// class definition but not as a generic type argument, a constructor name, or
    /// anywhere else a type is named (dotcl/dotcl issue 38). Resolving it here puts
    /// every type-name path on the same table.
    ///
    /// Runs only after normal resolution has failed, so an alias can never shadow a
    /// real type. Returns null when the table does not exist -- it is defined by the
    /// dotnet-class contrib, which a program need not have loaded.
    /// </summary>
    private static Type? ResolveViaTypeAlias(string typeName)
    {
        if (_inTypeAliasLookup) return null;   // an alias whose target is itself unresolvable
        var pkg = Package.FindPackage("DOTNET");
        if (pkg == null) return null;
        var (sym, status) = pkg.FindSymbol("*TYPE-ALIASES*");
        if (status == SymbolStatus.None) return null;
        if (!DynamicBindings.TryGet(sym, out var val) || val is not LispHashTable ht) return null;
        // The table is keyed by SYMBOL-NAME, i.e. upper case. Try the name as given
        // first so a table with mixed-case keys still works.
        foreach (var key in new[] { typeName, typeName.ToUpperInvariant() })
        {
            if (!ht.TryGet(new LispString(key), out var mapped)) continue;
            if (mapped is not LispString ms || ms.Value.Length == 0 || ms.Value == typeName) continue;
            _inTypeAliasLookup = true;
            try { return SearchDotNetType(ms.Value, out _); }
            finally { _inTypeAliasLookup = false; }
        }
        return null;
    }

    /// <summary>
    /// Compile-time helper for typed-return inference. Given a
    /// receiver type name, an instance method name, and a list of parameter-type
    /// name strings, resolve the method's static return type and return its FullName
    /// as a LispString: but ONLY when a value of that static type is guaranteed to
    /// marshal back (DotNetToLisp) to a LispDotNetObject, so it can serve as the
    /// receiver of a subsequent typed direct callvirt. Returns NIL for void, an
    /// unresolvable type / overload, a natively-marshaled primitive or string, or
    /// any slot type (object / ValueType / Enum / an interface) whose runtime value
    /// could itself be a string or boxed primitive (which would NOT be a
    /// LispDotNetObject). The compiler macro uses this to lower a method chain
    /// (dotnet:invoke (dotnet:invoke r "Inner" ...) "Outer" ...) without an explicit
    /// THE on the inner result. Args: (typeName methodName paramTypeList [static]);
    /// a true STATIC resolves a static member (method, getter or field) instead.
    /// </summary>
    public static LispObject DotNetMethodReturnType(LispObject[] args)
    {
        if (args.Length < 2) return Nil.Instance;
        string? typeName = args[0] is Nil ? null : NameArg(args[0]);
        string? methodName = args[1] is Nil ? null : NameArg(args[1]);
        if (typeName == null || methodName == null) return Nil.Instance;

        var paramTypeNames = new System.Collections.Generic.List<string>();
        if (args.Length >= 3)
            for (var cur = args[2]; cur is Cons cc; cur = cc.Cdr)
            {
                if (StringValueOrNull(cc.Car) is string ps) paramTypeNames.Add(ps);
                else return Nil.Instance;
            }

        var t = TryResolveDotNetType(typeName);
        if (t == null) return Nil.Instance;
        var paramTypes = new Type[paramTypeNames.Count];
        for (int i = 0; i < paramTypes.Length; i++)
        {
            var pt = TryResolveDotNetType(paramTypeNames[i]);
            if (pt == null) return Nil.Instance;
            paramTypes[i] = pt;
        }

        bool isStatic = args.Length >= 4 && args[3] is not Nil;
        var rt = (isStatic ? ResolveTypedStaticMember(t, methodName, paramTypes)
                           : ResolveTypedInstanceMember(t, methodName, paramTypes)) switch
        {
            System.Reflection.MethodInfo mi => mi.ReturnType,
            System.Reflection.FieldInfo fi => fi.FieldType,
            _ => null,
        };
        if (rt == null) return Nil.Instance;
        if (!IsDirectableReturnType(rt) || rt.FullName == null) return Nil.Instance;
        return new LispString(rt.FullName);
    }

    /// <summary>The instance method a typed DOTNET:INVOKE on static type T names, or
    /// null. NAME is a method, or a property or indexer (its getter) as the dynamic
    /// path accepts it without a get_ prefix. An interface type also answers for the
    /// members of the interfaces it extends, when exactly one of them has the member:
    /// reflection on an interface type does not look there.</summary>
    internal static System.Reflection.MethodInfo? ResolveTypedInstanceMember(Type t, string name, Type[] paramTypes)
    {
        var m = TypedMemberOn(t, name, paramTypes);
        if (m != null || !t.IsInterface) return m;
        foreach (var i in t.GetInterfaces())
        {
            var found = TypedMemberOn(i, name, paramTypes);
            if (found == null) continue;
            if (m != null && m != found) return null;
            m = found;
        }
        return m;
    }

    /// <summary>The static member a typed DOTNET:STATIC on type T names, or null:
    /// a method, a property or indexer getter named without get_, or (with no
    /// arguments) a field. Only T's own statics, as the dynamic path finds them.</summary>
    internal static System.Reflection.MemberInfo? ResolveTypedStaticMember(Type t, string name, Type[] paramTypes)
    {
        const System.Reflection.BindingFlags flags =
            System.Reflection.BindingFlags.Public | System.Reflection.BindingFlags.Static;
        // A type defined at run time can be redefined; the dynamic path looks
        // it up again at each call.
        if (t.ContainsGenericParameters || t.Assembly.IsDynamic) return null;
        try
        {
            var m = SelectEnumFriendlyMethod(t, name, paramTypes, flags)
                    ?? t.GetMethod(name, flags, null, paramTypes, null);
            if (m == null)
            {
                var getter = SelectEnumFriendlyMethod(t, "get_" + name, paramTypes, flags)
                             ?? t.GetMethod("get_" + name, flags, null, paramTypes, null);
                if (getter is { IsSpecialName: true }) m = getter;
            }
            if (m != null) return m.ContainsGenericParameters ? null : m;
            if (paramTypes.Length == 0) return t.GetField(name, flags);
        }
        catch (System.Reflection.AmbiguousMatchException) { }
        return null;
    }

    private static System.Reflection.MethodInfo? TypedMemberOn(Type t, string name, Type[] paramTypes)
    {
        System.Reflection.MethodInfo? m;
        try
        {
            m = SelectEnumFriendlyMethod(t, name, paramTypes,
                                         System.Reflection.BindingFlags.Public
                                         | System.Reflection.BindingFlags.Instance)
                ?? t.GetMethod(name, paramTypes);
            if (m == null)
            {
                var getter = SelectEnumFriendlyMethod(t, "get_" + name, paramTypes,
                                                      System.Reflection.BindingFlags.Public
                                                      | System.Reflection.BindingFlags.Instance)
                             ?? t.GetMethod("get_" + name, paramTypes);
                if (getter is { IsSpecialName: true }) m = getter;
            }
        }
        catch (System.Reflection.AmbiguousMatchException) { return null; }
        return m is { IsStatic: false } ? m : null;
    }

    /// <summary>
    /// True when EVERY runtime value of static type RT marshals (DotNetToLisp) to a
    /// LispDotNetObject: the precondition for using such a value as a typed direct
    /// callvirt receiver. Value types are exact (sealed), so any non-primitive
    /// struct / enum qualifies. Reference types are polymorphic: a slot typed as
    /// object / ValueType / Enum / an interface could hold a string or boxed
    /// primitive (which marshal to LispString / Fixnum / ...), so those are excluded;
    /// any other concrete or abstract class is safe because string and the boxed
    /// primitives are not assignable to it.
    /// </summary>
    private static bool IsDirectableReturnType(Type rt)
    {
        if (rt == typeof(void)) return false;
        if (rt.IsByRef || rt.IsPointer || rt.IsGenericParameter) return false;
        if (IsByRefLikeType(rt)) return false;
        if (rt.IsInterface) return false;
        if (rt == typeof(object) || rt == typeof(ValueType) || rt == typeof(Enum))
            return false;
        if (rt == typeof(int) || rt == typeof(long) || rt == typeof(double)
            || rt == typeof(float) || rt == typeof(string) || rt == typeof(char)
            || rt == typeof(bool)) return false;
        return true;
    }

    /// <summary>Best-fit conversion when target parameter type is unknown
    /// (InvokeMember path). Default Binder picks the overload from these
    /// runtime types.</summary>
    /// <summary>The enum value NAME of TARGETTYPE (case-insensitive, flag combinations allowed). A name that is
    /// not one is a TYPE-ERROR that names the type and lists its members, not the CLR's "Requested value 'x' was
    /// not found."</summary>
    private static object EnumFromName(Type targetType, string name, LispObject datum)
    {
        try { return Enum.Parse(targetType, name, ignoreCase: true); }
        catch (ArgumentException)
        {
            var names = Enum.GetNames(targetType);
            throw new LispErrorException(new LispTypeError(
                $"Cannot convert \"{name}\" to the .NET enum {targetType.Name}; its members are "
                + string.Join(", ", names.Take(12)) + (names.Length > 12 ? ", ..." : ""), datum));
        }
    }

    internal static object? LispToDotNetGeneric(LispObject arg)
    {
        return arg switch
        {
            LispDotNetBoxed b => b.Value,
            LispDotNetObject d => d.Value,
            Nil => null,
            LispDotNetNull => null,
            T => true,
            Fixnum fx => (fx.Value >= int.MinValue && fx.Value <= int.MaxValue)
                            ? (object)(int)fx.Value : fx.Value,
            Ratio rt => RealToDoubleChecked(rt, rt),
            DoubleFloat df => df.Value,
            SingleFloat sf => sf.Value,
            LispDecimal ld => ld.Value,
            LispString ls => ls.Value,
            // A character is System.Char, the same way a string is System.String:
            // the binder matches overloads on the runtime type of each argument,
            // so without this a character only ever matched an (object) overload
            // and the method received the Lisp object, not the character. Note a
            // one-character string stays System.String and keeps picking the
            // string overload.
            LispChar lc => lc.Value,
            // Char-backed LispVector (BASE-STRING / fill-pointered string): CL
            // strings have two representations; marshal both to System.String so
            // overload resolution (e.g. Graphics.DrawString(string,...)) binds.
            LispVector cv when cv.IsCharVector => cv.ToCharString(),
            _ => arg
        };
    }

    /// <summary>The receiver a Lisp value stands for in an instance call, or null when it
    /// does not stand for one. A .NET object is itself; a Lisp scalar that .NET hands back
    /// unwrapped, string, character, number, becomes its CLR counterpart, so a value that
    /// came OUT of a .NET call can be called back into:
    /// <c>(dotnet:invoke (dotnet:invoke x "get_Name") "ToUpper")</c>.
    /// NIL and T are deliberately excluded: NIL is ambiguous between null, false and the
    /// empty list, and a symbol receiver almost always means a type name was meant.</summary>
    private static object? InvocationReceiver(LispObject arg)
        => arg switch
        {
            LispDotNetBoxed b => b.Value,
            LispDotNetObject d => d.Value,
            LispString ls => ls.Value,
            LispVector cv when cv.IsCharVector => cv.ToCharString(),
            LispChar lc => lc.Value,
            Fixnum fx => (fx.Value >= int.MinValue && fx.Value <= int.MaxValue)
                            ? (object)(int)fx.Value : fx.Value,
            Bignum bn => bn.Value,
            DoubleFloat df => df.Value,
            SingleFloat sf => sf.Value,
            LispDecimal ld => ld.Value,
            _ => null
        };

    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static object? DirectReceiver(LispObject recv, Type type)
        => recv is LispDotNetObject d ? d.Value : DirectReceiverSlow(recv, type);

    private static object? DirectReceiverSlow(LispObject recv, Type type)
    {
        var value = LispToDotNet(recv, type);
        if (value == null)
            throw new LispErrorException(new LispTypeError(
                "DOTNET:INVOKE: first argument must be a .NET object, string, character or number",
                recv));
        return value;
    }

    private static object?[] LispArgsToDotNetGeneric(LispObject[] lispArgs)
    {
        var result = new object?[lispArgs.Length];
        for (int i = 0; i < lispArgs.Length; i++)
            result[i] = LispToDotNetGeneric(lispArgs[i]);
        return result;
    }

    private const System.Reflection.BindingFlags InstanceReadFlags =
        System.Reflection.BindingFlags.Public
        | System.Reflection.BindingFlags.Instance
        | System.Reflection.BindingFlags.InvokeMethod
        | System.Reflection.BindingFlags.GetProperty
        | System.Reflection.BindingFlags.GetField;

    private const System.Reflection.BindingFlags InstanceWriteFlags =
        System.Reflection.BindingFlags.Public
        | System.Reflection.BindingFlags.Instance
        | System.Reflection.BindingFlags.SetProperty
        | System.Reflection.BindingFlags.SetField;

    private const System.Reflection.BindingFlags StaticReadFlags =
        System.Reflection.BindingFlags.Public
        | System.Reflection.BindingFlags.Static
        | System.Reflection.BindingFlags.InvokeMethod
        | System.Reflection.BindingFlags.GetProperty
        | System.Reflection.BindingFlags.GetField;

    private const System.Reflection.BindingFlags StaticWriteFlags =
        System.Reflection.BindingFlags.Public
        | System.Reflection.BindingFlags.Static
        | System.Reflection.BindingFlags.SetProperty
        | System.Reflection.BindingFlags.SetField;

    // -- dotnet:invoke / dotnet:static method-resolution cache --------------------
    // Type.InvokeMember re-runs member-name lookup + default-Binder overload
    // resolution on every call. Cache the resolved MethodInfo keyed by (runtime
    // type OBJECT, member name, arg runtime types), exactly the inputs the binder
    // uses, so a hot interop loop pays resolution only once and then goes straight
    // to MethodInfo.Invoke (which .NET 8+ backs with a cached fast invoker stub).
    // Pure reflection, no Reflection.Emit, so the fast path is AOT/IL2CPP-safe.
    //
    // Only plain fixed-arity method calls are cached. COM/IDispatch targets (one
    // shared __ComObject type, per-object member set), params / by-ref methods,
    // generic definitions, null args, and property/field access all fall through to
    // the unchanged InvokeMember path: the cache can never alter overload
    // resolution, COM dispatch, or the #24 optional-argument fallback.
    //
    // Keying on the Type OBJECT (not its name) makes class redefinition safe: a
    // redefined type is a new object = a new key, so old entries are never served.
    // A RuntimeType's member set is otherwise immutable, so entries don't go stale
    // (the one runtime-mutation path, Hot Reload via MetadataUpdater.ApplyUpdate, is
    // dev-only; wire a MetadataUpdateHandler to flush this if it ever matters).
    private readonly struct InvokeKey : IEquatable<InvokeKey>
    {
        public readonly Type Owner;
        public readonly string Name;
        public readonly Type[] ArgTypes;
        public InvokeKey(Type owner, string name, Type[] argTypes)
        { Owner = owner; Name = name; ArgTypes = argTypes; }

        public bool Equals(InvokeKey o)
        {
            if (!ReferenceEquals(Owner, o.Owner) || Name != o.Name
                || ArgTypes.Length != o.ArgTypes.Length) return false;
            for (int i = 0; i < ArgTypes.Length; i++)
                if (!ReferenceEquals(ArgTypes[i], o.ArgTypes[i])) return false;
            return true;
        }
        public override bool Equals(object? o) => o is InvokeKey k && Equals(k);
        public override int GetHashCode()
        {
            var h = new HashCode();
            h.Add(Owner);
            h.Add(Name);
            for (int i = 0; i < ArgTypes.Length; i++) h.Add(ArgTypes[i]);
            return h.ToHashCode();
        }
    }

    // null value = "this signature is not cacheable; always use InvokeMember".
    private static System.Collections.Concurrent.ConcurrentDictionary<InvokeKey, System.Reflection.MethodInfo?>? _lz__invokeMethodCache;
    private static System.Collections.Concurrent.ConcurrentDictionary<InvokeKey, System.Reflection.MethodInfo?> _invokeMethodCache => System.Threading.Volatile.Read(ref _lz__invokeMethodCache) ?? System.Threading.Interlocked.CompareExchange(ref _lz__invokeMethodCache, new(), null) ?? _lz__invokeMethodCache!;

    // (type, method name, argument count) -> "every overload with that shape
    // returns void". Used only by the reflective entry points: the compiled typed
    // path resolves the exact overload and answers from its MethodInfo instead
    // (see EmitDotnetResultMarshal). Keyed without argument TYPES because the
    // InvokeMember path never reveals which overload its binder chose, and that
    // path is taken for things as ordinary as passing NIL -- keyed on types, the
    // same call would answer differently depending on which path ran. Measured
    // over the core BCL that costs almost nothing: of 38,700 method names, 28 mix
    // void and non-void overloads, and only Monitor.TryEnter/2 and
    // SemaphoreSlim.Wait/1 stay mixed once the argument count is taken into
    // account. Those two keep returning a value.
    private static System.Collections.Concurrent.ConcurrentDictionary<(Type, string, int), bool>? _lz__voidReturnCache;
    private static System.Collections.Concurrent.ConcurrentDictionary<(Type, string, int), bool> _voidReturnCache => System.Threading.Volatile.Read(ref _lz__voidReturnCache) ?? System.Threading.Interlocked.CompareExchange(ref _lz__voidReturnCache, new(), null) ?? _lz__voidReturnCache!;

    private static bool IsVoidReturningCall(Type type, string name, int argCount)
    {
        return _voidReturnCache.GetOrAdd((type, name, argCount), key =>
        {
            bool sawAny = false;
            System.Reflection.MethodInfo[] ms;
            try
            {
                ms = key.Item1.GetMethods(System.Reflection.BindingFlags.Public
                                          | System.Reflection.BindingFlags.Static
                                          | System.Reflection.BindingFlags.Instance);
            }
            catch { return false; }
            foreach (var m in ms)
            {
                if (m.Name != key.Item2 || m.IsGenericMethodDefinition) continue;
                if (m.GetParameters().Length != key.Item3) continue;
                if (m.ReturnType != typeof(void)) return false;
                sawAny = true;
            }
            return sawAny;
        });
    }

    /// <summary>Fast path for dotnet:invoke / dotnet:static plain method calls:
    /// resolve the MethodInfo once (cached) then invoke it directly, skipping
    /// InvokeMember's per-call name lookup and overload resolution. Returns false
    /// (caller falls back to InvokeMember) for anything not safe to cache. A
    /// TargetInvocationException from the invoked method propagates unchanged so the
    /// caller's existing handler wraps it identically.</summary>
    /// <summary>The method a call with these argument types binds to when it is not a plain fixed-arity
    /// method: a params method called in its expanded form (String.Format, Split, Path.Combine), a method
    /// with optional parameters left out, or an overload set the binder must rank. The binder picks the
    /// method once per argument-type shape; the plan says how to build the argument array for it.</summary>
    private sealed class BoundPlan
    {
        internal System.Reflection.MethodInfo Method = null!;
        internal int ParamCount;
        internal int Fixed;            // arguments passed one for one
        internal Type? PackElement;    // expanded params form: the rest go into a new array of this element type
        internal object?[] Defaults = null!;   // values for omitted optional parameters, by parameter position
        internal bool VoidResult;
    }

    private static System.Collections.Concurrent.ConcurrentDictionary<InvokeKey, BoundPlan?>? _lz__boundPlanCache;
    private static System.Collections.Concurrent.ConcurrentDictionary<InvokeKey, BoundPlan?> _boundPlanCache => System.Threading.Volatile.Read(ref _lz__boundPlanCache) ?? System.Threading.Interlocked.CompareExchange(ref _lz__boundPlanCache, new(), null) ?? _lz__boundPlanCache!;

    /// <summary>How many calls used a bound plan instead of the binder (read by tests).</summary>
    internal static long BoundPlanHits;

    private static BoundPlan? ResolveBoundPlan(Type type, string name, object?[] values, Type[] argTypes, bool isStatic)
    {
        var flags = System.Reflection.BindingFlags.Public
            | (isStatic ? System.Reflection.BindingFlags.Static | System.Reflection.BindingFlags.FlattenHierarchy
                        : System.Reflection.BindingFlags.Instance);
        var candidates = type.GetMethods(flags)
            .Where(m => m.Name == name && !m.IsGenericMethodDefinition
                        && !CachedParameters(m).Any(p => p.ParameterType.IsByRef))
            .Cast<System.Reflection.MethodBase>().ToArray();
        if (candidates.Length == 0) return null;
        var bound = (object?[])values.Clone();
        System.Reflection.MethodBase? picked;
        try
        {
            picked = Type.DefaultBinder.BindToMethod(flags, candidates, ref bound, null, null, null, out _);
        }
        catch (MissingMethodException) { return null; }
        catch (System.Reflection.AmbiguousMatchException) { return null; }
        catch (ArgumentException) { return null; }
        if (picked is not System.Reflection.MethodInfo m1 || NeedsSpanStub(m1)) return null;
        var ps = CachedParameters(m1);
        bool hasParams = ps.Length > 0 && System.Attribute.IsDefined(ps[ps.Length - 1], typeof(ParamArrayAttribute));
        var plan = new BoundPlan { Method = m1, ParamCount = ps.Length, Fixed = ps.Length,
                                   Defaults = new object?[ps.Length],
                                   VoidResult = m1.ReturnType == typeof(void) };
        if (hasParams)
        {
            var arrayType = ps[ps.Length - 1].ParameterType;
            bool asArray = argTypes.Length == ps.Length && arrayType.IsAssignableFrom(argTypes[argTypes.Length - 1]);
            if (!asArray)
            {
                var elem = arrayType.GetElementType()!;
                if (argTypes.Length < ps.Length - 1) return null;
                for (int i = ps.Length - 1; i < argTypes.Length; i++)
                    if (!elem.IsAssignableFrom(argTypes[i])) return null;
                plan.Fixed = ps.Length - 1;
                plan.PackElement = elem;
            }
        }
        else
        {
            if (argTypes.Length > ps.Length) return null;
            // A call that gives every parameter was ranked among same-arity overloads. The binder takes an
            // integer for an object parameter where the general path would convert it to the pointer the
            // sibling overload declares (Marshal.ReadIntPtr(IntPtr, int) against ReadIntPtr(object, int)): no
            // plan when a same-arity sibling has an IntPtr / UIntPtr parameter where an integer is given.
            if (argTypes.Length == ps.Length)
                foreach (System.Reflection.MethodInfo sib in candidates)
                {
                    if (sib == m1) continue;
                    var sps = CachedParameters(sib);
                    if (sps.Length != ps.Length) continue;
                    for (int i = 0; i < sps.Length; i++)
                        if ((sps[i].ParameterType == typeof(IntPtr) || sps[i].ParameterType == typeof(UIntPtr))
                            && (argTypes[i] == typeof(int) || argTypes[i] == typeof(long)))
                            return null;
                }
            // Nor when the binder reached an object parameter only because it does not narrow or make a decimal of
            // a number: a sibling that takes every argument in fewer object parameters is what the general path
            // (TryInvokeMostSpecificOverload) picks, converting by value.
            if (argTypes.Length == ps.Length && TypedSiblingTakesNumbers(m1, ps, candidates, argTypes))
                return null;
            for (int i = argTypes.Length; i < ps.Length; i++)
            {
                if (!ps[i].IsOptional) return null;
                plan.Defaults[i] = ps[i].HasDefaultValue ? ps[i].DefaultValue : null;
            }
        }
        // every argument given one for one must be assignable (or a primitive Invoke widens) to its parameter
        for (int i = 0; i < Math.Min(plan.Fixed, argTypes.Length); i++)
        {
            var pt = ps[i].ParameterType;
            if (!pt.IsAssignableFrom(argTypes[i]) && !(pt.IsPrimitive && argTypes[i].IsPrimitive) && !pt.IsEnum)
                return null;
        }
        return plan;
    }

    private static bool TryInvokeBoundPlan(Type type, string name, object? target, object?[] callArgs, Type[] argTypes,
        bool isStatic, out object? value, out bool voidResult)
    {
        value = null; voidResult = false;
        var key = new InvokeKey(type, name, argTypes);
        if (!_boundPlanCache.TryGetValue(key, out var plan))
        {
            plan = ResolveBoundPlan(type, name, callArgs, (Type[])argTypes.Clone(), isStatic);
            _boundPlanCache[new InvokeKey(type, name, (Type[])argTypes.Clone())] = plan;
        }
        if (plan is null) return false;
        var full = new object?[plan.ParamCount];
        int given = Math.Min(plan.Fixed, callArgs.Length);
        for (int i = 0; i < given; i++) full[i] = callArgs[i];
        if (plan.PackElement is { } elem)
        {
            var rest = Array.CreateInstance(elem, callArgs.Length - plan.Fixed);
            for (int i = plan.Fixed; i < callArgs.Length; i++) rest.SetValue(callArgs[i], i - plan.Fixed);
            full[plan.ParamCount - 1] = rest;
        }
        else
            for (int i = given; i < plan.ParamCount; i++) full[i] = plan.Defaults[i];
        System.Threading.Interlocked.Increment(ref BoundPlanHits);
        try
        {
            value = plan.Method.Invoke(plan.Method.IsStatic ? null : target, DoNotWrapExceptions, null, full, null);
        }
        catch (Exception e) when (!IsLispOriginatedException(e))
        {
            throw DotNetInvokeError(
                isStatic ? $"DOTNET:STATIC {type.FullName ?? type.Name}.{name}" : $"DOTNET:INVOKE {type.Name}.{name}", e, e);
        }
        voidResult = plan.VoidResult && IsVoidReturningCall(type, name, callArgs.Length);
        return true;
    }

    private static bool TryCachedInvoke(
        Type type, string name, object? target, object?[] callArgs, bool isStatic, out object? result)
    {
        result = null;
        return InvokeKeyFor(type, name, callArgs) is { } key
            && TryCachedInvoke(key, target, callArgs, isStatic, out result);
    }

    /// <summary>The cache key for a call, or null when the call cannot be cached.
    /// COM IDispatch: every __ComObject shares one Type but resolves members
    /// per-object, so caching by Type would serve another object's dispatch. A
    /// null arg has no runtime type, so it can't key or overload-resolve the call;
    /// InvokeMember's binder handles null matching.</summary>
    private static InvokeKey? InvokeKeyFor(Type type, string name, object?[] callArgs)
    {
        if (type.IsCOMObject) return null;
        var argTypes = new Type[callArgs.Length];
        for (int i = 0; i < callArgs.Length; i++)
        {
            if (callArgs[i] is null) return null;
            argTypes[i] = callArgs[i]!.GetType();
        }
        return new InvokeKey(type, name, argTypes);
    }

    private static bool TryCachedInvoke(
        InvokeKey key, object? target, object?[] callArgs, bool isStatic, out object? result)
    {
        result = null;
        var type = key.Owner;
        var name = key.Name;
        if (!_invokeMethodCache.TryGetValue(key, out var method))
        {
            method = ResolveCacheableMethod(type, name, key.ArgTypes, isStatic);
            _invokeMethodCache[key] = method;
        }
        if (method is null)
        {
            if (!TryInvokeBoundPlan(type, name, target, callArgs, key.ArgTypes, isStatic, out result, out _)) return false;
            return true;
        }

        // DoNotWrapExceptions, plus a FILTER that declines anything already Lisp:
        // both halves are about what a deep recursion through .NET callbacks costs.
        // Reflection's default wrap is catch + throw-new at EVERY level the call
        // nests, and the TargetInvocationException handler that undid it re-threw
        // with ExceptionDispatchInfo: two restarted dispatches per level, each
        // leaving a live handler funclet behind. A condition escaping recursion
        // through delegate callbacks therefore died as an uncatchable .NET
        // StackOverflowException instead of arriving as STORAGE-CONDITION.
        //
        // The .NET method's own failure is still reported with its "DOTNET:OP
        // Type.Member" context, converted at the level where it originated: every
        // enclosing level sees a Lisp exception and its filter answers "not mine"
        // without being entered.
        try
        {
            result = method.Invoke(target, DoNotWrapExceptions, null, callArgs, null);
        }
        catch (Exception e) when (!IsLispOriginatedException(e))
        {
            // Same context text the InvokeMember paths produce: the static entry
            // point names the type in full, the instance one by its short name.
            throw DotNetInvokeError(
                isStatic ? $"DOTNET:STATIC {type.FullName ?? type.Name}.{name}"
                         : $"DOTNET:INVOKE {type.Name}.{name}", e, e);
        }
        return true;
    }

    // BindingFlags.DoNotWrapExceptions (0x02000000) is absent from the
    // netstandard2.0 reference assembly, so it is spelled numerically to compile
    // for both targets; the running .NET honours the value either way.
    private const System.Reflection.BindingFlags DoNotWrapExceptions =
        (System.Reflection.BindingFlags)0x02000000;

    /// <summary>Did this exception come from Lisp, a condition already signalled,
    /// or a non-local exit on its way to its own target, rather than from the .NET
    /// method a reflected call just made?</summary>
    private static bool IsLispOriginatedException(Exception e)
        => e is LispErrorException || e is AsyncSignalException || IsLispControlFlowException(e);

    /// <summary>Pick the method InvokeMember's default binder would select, but only
    /// when it is a plain fixed-arity method (no params / by-ref params, not a
    /// generic definition). With no method of that name, the same for the getter
    /// of a property or indexer of that name, which InvokeMember tries next.
    /// Returns null otherwise so the caller keeps the InvokeMember path (which
    /// also handles field access and #24 optional defaults).</summary>
    private static System.Reflection.MethodInfo? ResolveCacheableMethod(
        Type type, string name, Type[] argTypes, bool isStatic)
    {
        var flags = System.Reflection.BindingFlags.Public
            | (isStatic ? System.Reflection.BindingFlags.Static : System.Reflection.BindingFlags.Instance);
        var methods = type.GetMethods(flags);
        if (!methods.Any(m => m.Name == name))
            return SelectCacheableMethod(methods, "get_" + name, argTypes, flags, getter: true);
        return SelectCacheableMethod(methods, name, argTypes, flags, getter: false);
    }

    private static System.Reflection.MethodInfo? SelectCacheableMethod(
        System.Reflection.MethodInfo[] methods, string name, Type[] argTypes,
        System.Reflection.BindingFlags flags, bool getter)
    {
        System.Collections.Generic.List<System.Reflection.MethodBase>? candidates = null;
        foreach (var m in methods)
        {
            if (m.Name != name || m.IsGenericMethodDefinition) continue;
            if (getter && !m.IsSpecialName) continue;
            var ps = m.GetParameters();
            if (ps.Length != argTypes.Length) continue;          // omitted optionals -> InvokeMember
            bool ok = true;
            foreach (var p in ps)
                if (p.ParameterType.IsByRef
                    || System.Attribute.IsDefined(p, typeof(ParamArrayAttribute)))
                { ok = false; break; }                            // ref/out and params -> InvokeMember
            if (!ok) continue;
            (candidates ??= new System.Collections.Generic.List<System.Reflection.MethodBase>()).Add(m);
        }
        if (candidates is null) return null;

        bool enumPreferred = EnumOverloadPreference(candidates, argTypes, out var preferred);
        try
        {
            var selected = (System.Reflection.MethodInfo?)Type.DefaultBinder.SelectMethod(
                flags, (enumPreferred ? preferred : candidates).ToArray(), argTypes, null);
            // The C# choice is the object-shaped overload, not a catch-all.
            if (enumPreferred) return selected;
            // Don't cache a catch-all (object, ...) overload when a more-specific
            // sibling of the same arity exists: the binder reached the object
            // overload only by boxing an integer/pointer arg (e.g. it picks
            // Marshal.ReadIntPtr(object,int) over (IntPtr,int) because Int64 boxes
            // to object but has no implicit conversion to IntPtr). Defer so the
            // specificity-aware path (TryInvokeMostSpecificOverload) selects the
            // typed overload instead of reading/writing a boxed value.
            if (selected != null)
            {
                int selObj = selected.GetParameters().Count(p => p.ParameterType == typeof(object));
                if (selObj > 0 && candidates.Any(c =>
                        !ReferenceEquals(c, selected) &&
                        c.GetParameters().Count(p => p.ParameterType == typeof(object)) < selObj))
                    return null;
                if (NeedsSpanStub(selected)) return null;
            }
            return selected;
        }
        catch (System.Reflection.AmbiguousMatchException) { return null; }
    }

    /// <summary>Whether a fixed-arity sibling of SELECTED has fewer object parameters and can take every argument,
    /// a number or character in any numeric parameter.</summary>
    private static bool TypedSiblingTakesNumbers(System.Reflection.MethodInfo selected,
        System.Reflection.ParameterInfo[] ps, System.Reflection.MethodBase[] candidates, Type[] argTypes)
    {
        int selected_objects = ps.Count(p => p.ParameterType == typeof(object));
        if (selected_objects == 0) return false;
        foreach (System.Reflection.MethodInfo sib in candidates)
        {
            if (sib == selected) continue;
            var sps = CachedParameters(sib);
            if (sps.Length != ps.Length || sps.Count(p => p.ParameterType == typeof(object)) >= selected_objects
                || sps.Any(p => System.Attribute.IsDefined(p, typeof(ParamArrayAttribute))))
                continue;
            bool takes = true;
            for (int i = 0; takes && i < sps.Length; i++)
                takes = sps[i].ParameterType.IsAssignableFrom(argTypes[i])
                    || (IsNumericParameter(sps[i].ParameterType) || sps[i].ParameterType == typeof(System.Numerics.BigInteger))
                       && (argTypes[i].IsPrimitive || argTypes[i] == typeof(decimal) || argTypes[i] == typeof(System.Numerics.BigInteger))
                    || ConvertsFromLisp(sps[i].ParameterType, argTypes[i]);
            if (takes) return true;
        }
        return false;
    }

    /// <summary>The conversions the general path makes from a Lisp value: a function to a delegate, a list or
    /// vector to an array, a symbol or an integer to an enum.</summary>
    private static bool ConvertsFromLisp(Type parameter, Type arg)
    {
        if (typeof(LispFunction).IsAssignableFrom(arg))
            return typeof(Delegate).IsAssignableFrom(parameter)
                && parameter != typeof(Delegate) && parameter != typeof(MulticastDelegate);
        if (arg == typeof(Cons) || typeof(LispVector).IsAssignableFrom(arg)) return parameter.IsArray;
        if (parameter.IsEnum) return arg == typeof(Symbol) || arg == typeof(int) || arg == typeof(long);
        return false;
    }

    private static bool IsNumericParameter(Type t)
        => t == typeof(sbyte) || t == typeof(byte) || t == typeof(short) || t == typeof(ushort)
        || t == typeof(int) || t == typeof(uint) || t == typeof(long) || t == typeof(ulong)
        || t == typeof(float) || t == typeof(double) || t == typeof(decimal);

    private static bool IsEnumFriendlyParameter(Type t)
        => t == typeof(object) || t == typeof(System.Enum)
        || t == typeof(System.IConvertible) || t == typeof(System.IFormattable);

    /// <summary>Drop numeric overloads when an enum-shaped alternative exists.</summary>
    private static bool EnumOverloadPreference(
        System.Collections.Generic.List<System.Reflection.MethodBase> candidates,
        Type[] argTypes, out System.Collections.Generic.List<System.Reflection.MethodBase> preferred)
    {
        preferred = candidates;
        var friendly = new bool[argTypes.Length];
        bool anyEnum = false;
        foreach (var c in candidates)
        {
            var ps = c.GetParameters();
            for (int i = 0; i < argTypes.Length; i++)
            {
                if (!argTypes[i].IsEnum) continue;
                anyEnum = true;
                if (IsEnumFriendlyParameter(ps[i].ParameterType)) friendly[i] = true;
            }
        }
        if (!anyEnum) return false;

        var kept = new System.Collections.Generic.List<System.Reflection.MethodBase>(candidates.Count);
        bool dropped = false;
        foreach (var c in candidates)
        {
            var ps = c.GetParameters();
            bool numeric = false;
            for (int i = 0; i < argTypes.Length; i++)
            {
                if (!argTypes[i].IsEnum || !friendly[i]) continue;
                if (IsNumericParameter(ps[i].ParameterType)) { numeric = true; break; }
            }
            if (numeric) dropped = true;
            else kept.Add(c);
        }
        if (!dropped || kept.Count == 0) return false;
        preferred = kept;
        return true;
    }

    /// <summary>Enum-preferring overload for a typed call, or null.</summary>
    private static System.Reflection.MethodInfo? SelectEnumFriendlyMethod(
        Type t, string name, Type[] paramTypes, System.Reflection.BindingFlags flags)
    {
        if (!paramTypes.Any(pt => pt.IsEnum)) return null;
        var candidates = new System.Collections.Generic.List<System.Reflection.MethodBase>();
        foreach (var m in t.GetMethods(flags))
        {
            if (m.Name != name || m.IsGenericMethodDefinition) continue;
            var ps = m.GetParameters();
            if (ps.Length != paramTypes.Length) continue;
            bool ok = true;
            foreach (var p in ps)
                if (p.ParameterType.IsByRef
                    || System.Attribute.IsDefined(p, typeof(ParamArrayAttribute)))
                { ok = false; break; }
            if (ok) candidates.Add(m);
        }
        if (candidates.Count == 0) return null;
        if (!EnumOverloadPreference(candidates, paramTypes, out var preferred)) return null;
        try
        {
            return (System.Reflection.MethodInfo?)Type.DefaultBinder.SelectMethod(
                flags, preferred.ToArray(), paramTypes, null);
        }
        catch (System.Reflection.AmbiguousMatchException) { return null; }
    }

    /// <summary>When no overload accepts the arguments and the cause is a value that does not fit
    /// the parameter types of every same-arity candidate (an integer outside the width of a
    /// fixed-width parameter, a ratio for a decimal), the TYPE-ERROR that conversion signals,
    /// carrying the value and the type, rather than a bare "method not found". Null when some
    /// candidate converts all arguments or the failure has another cause.</summary>
    /// <summary>The error for a member call no overload accepts, in place of the CLR's
    /// "Method 'T.M' not found.": the argument types the call had, the overloads of that
    /// name, and the usual reason when there is one (an out parameter, a Span result,
    /// a Task that is not a Task&lt;T&gt;).</summary>
    private static LispErrorException MemberNotFoundError(
        Type type, string name, LispObject[] lispArgs, bool isStatic, Exception original)
    {
        static string Arg(LispObject a) => a switch
        {
            Cons => "list",
            Nil => "NIL",
            T => "T",
            LispString => "string",
            LispChar => "character",
            LispFunction => "function",
            Fixnum or Bignum => "integer",
            DoubleFloat => "double-float",
            SingleFloat => "single-float",
            LispDotNetObject o => o.Type.Name,
            _ => a.GetType().Name,
        };
        static string Sig(System.Reflection.MethodInfo m) =>
            m.Name + (m.IsGenericMethodDefinition ? "<" + string.Join(",", m.GetGenericArguments().Select(g => g.Name)) + ">" : "")
            + "(" + string.Join(", ", m.GetParameters().Select(p =>
                (p.IsOut ? "out " : p.ParameterType.IsByRef ? "ref " : "") + p.ParameterType.Name.TrimEnd('&') + " " + p.Name))
            + ") -> " + m.ReturnType.Name;
        var flags = System.Reflection.BindingFlags.Public | System.Reflection.BindingFlags.FlattenHierarchy
            | (isStatic ? System.Reflection.BindingFlags.Static : System.Reflection.BindingFlags.Instance);
        var named = type.GetMethods(flags).Where(m => m.Name == name).ToList();
        var sb = new System.Text.StringBuilder();
        sb.Append($"No overload of {type}.{name} takes ({string.Join(", ", lispArgs.Select(Arg))}).");
        if (named.Count > 0)
        {
            sb.Append($" The {named.Count} overload{(named.Count == 1 ? "" : "s")}: ");
            sb.Append(string.Join("; ", named.Take(6).Select(Sig)));
            if (named.Count > 6) sb.Append("; ...");
            sb.Append('.');
            if (named.Any(m => m.GetParameters().Any(p => p.ParameterType.IsByRef)
                               && m.GetParameters().Count(p => !p.IsOut) == lispArgs.Length))
                sb.Append(" It has out/ref parameters: call it with dotnet:call-out, which returns them as extra values.");
            if (named.All(m => m.ReturnType.CustomAttributes.Any(a => a.AttributeType.FullName == "System.Runtime.CompilerServices.IsByRefLikeAttribute")))
                sb.Append(" It returns a ref struct (Span<T> or similar), which a Lisp variable cannot hold: pass the array to the method that takes the span instead.");
            else if (named.Any(m => m.IsGenericMethodDefinition))
                sb.Append(isStatic
                    ? " A generic method needs its type arguments named: dotnet:static-generic."
                    : " A generic method needs its type arguments named: dotnet:invoke-generic.");
            if (lispArgs.Any(a => a is Cons))
                sb.Append(" A Lisp list is not a .NET collection: build an array or a List first.");
        }
        else
        {
            var like = type.GetMembers(System.Reflection.BindingFlags.Public | System.Reflection.BindingFlags.Instance
                    | System.Reflection.BindingFlags.Static | System.Reflection.BindingFlags.FlattenHierarchy)
                .Select(m => m.Name).Distinct()
                .Where(n => string.Equals(n, name, StringComparison.OrdinalIgnoreCase)
                            || n.StartsWith(name, StringComparison.OrdinalIgnoreCase)
                            || name.StartsWith(n, StringComparison.OrdinalIgnoreCase)).Take(6).ToList();
            if ((name == "HasValue" || name == "Value") && type.IsValueType)
            {
                sb.Clear();
                sb.Append($"A Nullable<T> is boxed as its underlying T (here {type.Name}), and an empty Nullable<T> arrives as NIL; test for the empty case with (null x) instead of calling {name}.");
            }
            else if (type.GetMethods(System.Reflection.BindingFlags.Public | System.Reflection.BindingFlags.FlattenHierarchy
                         | (isStatic ? System.Reflection.BindingFlags.Instance : System.Reflection.BindingFlags.Static))
                     .Any(m => m.Name == name))
                sb.Append(isStatic
                    ? $" {type.Name} has no static method of that name, but it has an instance one: call it with dotnet:invoke."
                    : $" {type.Name} has no instance method of that name, but it has a static one: call it with dotnet:static.");
            else if (type.GetProperties(System.Reflection.BindingFlags.Public | System.Reflection.BindingFlags.Instance | System.Reflection.BindingFlags.Static)
                         .FirstOrDefault(p => p.Name == name && p.GetIndexParameters().Length == 0) is { } prop)
                sb.Append($" {type.Name}.{name} is a property of type {prop.PropertyType.Name}, not a method, so it takes no arguments; its value can be indexed only when that type has an indexer.");
            else if (!isStatic && ExtensionMethodsNamed(name) is { Length: > 0 } exts)
                sb.Append($" {type.Name} has no instance method of that name; the extension methods of that name did not take these arguments"
                          + " (a Lisp function is matched to a delegate by its number of required parameters): "
                          + string.Join("; ", exts.Take(4).Select(m => m.DeclaringType!.Name + "." + Sig(m)))
                          + (exts.Length > 4 ? "; ..." : "") + ".");
            else
                sb.Append($" {type.Name} has no method of that name.");
            if (like.Count > 0) sb.Append($" Similar members: {string.Join(", ", like)}.");
            if (typeof(System.Threading.Tasks.Task).IsAssignableFrom(type) && !(type.IsGenericType && type.GetGenericTypeDefinition() == typeof(System.Threading.Tasks.Task<>))
                && (name == "Result" || name == "get_Result"))
                sb.Append(" This is a plain Task, not a Task<T> (Task.Run(lambda) binds to Run(Action)): use dotnet:static-generic with the result type, or dotnet:await.");
        }
        return new LispErrorException(new LispProgramError(sb.ToString())
        { ClrExceptionType = original.GetType(), ClrException = original });
    }

    /// <summary>InvokeMember picked an open generic for NIL; report it as a missing overload.</summary>
    private static bool IsOpenGenericInvoke(InvalidOperationException e, Type type, string name,
        int argCount, bool isStatic)
    {
        if (e.Message.IndexOf("ContainsGenericParameters", StringComparison.Ordinal) < 0) return false;
        var flags = System.Reflection.BindingFlags.Public
            | (isStatic ? System.Reflection.BindingFlags.Static : System.Reflection.BindingFlags.Instance);
        return type.GetMethods(flags).Any(m => m.Name == name && m.IsGenericMethodDefinition
                                               && m.GetParameters().Length == argCount);
    }

    private static LispErrorException? ArgumentRangeError(Type type, string name, LispObject[] lispArgs, bool isStatic)
    {
        var flags = System.Reflection.BindingFlags.Public
            | (isStatic ? System.Reflection.BindingFlags.Static : System.Reflection.BindingFlags.Instance);
        LispCondition? first = null;
        LispCondition? preferred = null;
        int preferredScore = 0;
        int considered = 0;
        var signatures = new List<string>();
        foreach (var m in type.GetMethods(flags))
        {
            if (m.Name != name || m.IsGenericMethodDefinition) continue;
            var ps = m.GetParameters();
            if (ps.Length != lispArgs.Length) continue;
            considered++;
            signatures.Add("(" + string.Join(", ", ps.Select(p => p.ParameterType.Name)) + ")");
            LispErrorException? thrown = null;
            LispErrorException.QuietDepth++;
            try
            {
                for (int i = 0; i < ps.Length; i++)
                {
                    // A ratio has no exact System.Decimal.
                    if (lispArgs[i] is Ratio && ps[i].ParameterType == typeof(decimal))
                        throw new LispErrorException(new LispTypeError(
                            "Cannot convert Ratio to System.Decimal", lispArgs[i], Startup.Sym("REAL")));
                    LispToDotNetParam(lispArgs[i], ps[i].ParameterType);
                }
            }
            catch (LispErrorException e) { thrown = e; }
            catch (Exception) { return null; }
            finally { LispErrorException.QuietDepth--; }
            if (thrown == null || thrown.Condition is not LispTypeError) return null;
            first ??= thrown.Condition;
            int score = NumericOverloadPreference(m, lispArgs);
            if (score > preferredScore)
            {
                preferredScore = score;
                preferred = thrown.Condition;
            }
        }
        if (considered == 0 || first == null) return null;
        if (considered > 1 && first is LispTypeError te)
        {
            var reason = (preferred as LispTypeError) ?? te;
            string args = string.Join(", ", lispArgs.Select(a =>
            {
                string s = FormatTop(a, true);
                return s.Length > 40 ? s.Substring(0, 37) + "..." : s;
            }));
            return new LispErrorException(new LispTypeError(
                $"No overload of {type.Name}.{name} accepts ({args}); the parameter types are {string.Join(", ", signatures)}. {reason.Message}",
                reason.Datum, reason.ExpectedType));
        }
        return new LispErrorException(first);
    }

    /// <summary>The parameters of M's declaration that make every parameter from FROM on optional, or
    /// null. M's own parameters when they do; else those of the declaration it overrides or implements,
    /// since C# takes the defaults from the declaration the call is written against and an override
    /// (ChannelReader&lt;T&gt;.ReadAsync(CancellationToken ct = default) in an internal subclass) repeats
    /// none of them.</summary>
    private static System.Reflection.ParameterInfo[]? OptionalDeclaration(
        Type type, System.Reflection.MethodInfo m, int from)
    {
        static bool TailOptional(System.Reflection.ParameterInfo[] ps, int from)
        {
            for (int i = from; i < ps.Length; i++)
                if (!ps[i].IsOptional) return false;
            return true;
        }
        var own = m.GetParameters();
        if (TailOptional(own, from)) return own;
        if (m.IsStatic) return null;
        try
        {
            var baseDef = m.GetBaseDefinition();
            if (baseDef != m)
            {
                var bp = baseDef.GetParameters();
                if (bp.Length == own.Length && TailOptional(bp, from)) return bp;
            }
            foreach (var iface in type.GetInterfaces())
            {
                var map = type.GetInterfaceMap(iface);
                for (int k = 0; k < map.TargetMethods.Length; k++)
                {
                    if (map.TargetMethods[k] != m) continue;
                    var ip = map.InterfaceMethods[k].GetParameters();
                    if (ip.Length == own.Length && TailOptional(ip, from)) return ip;
                }
            }
        }
        catch (Exception) { }
        return null;
    }

    /// <summary>Fallback for dotnet:invoke / dotnet:static when InvokeMember finds no
    /// matching overload: locate a method NAME whose first parameters take the supplied
    /// args and whose remaining (trailing) parameters are all C# optional, then fill those
    /// with their declared default values. Lets callers omit defaulted parameters
    /// (e.g. SpriteBatch.Begin()) (dotcl/dotcl#24). Returns true and sets RESULT on success.</summary>
    private static bool TryInvokeWithOptionalDefaults(
        Type type, string name, object? target, LispObject[] lispArgs, bool isStatic, out object? result)
    {
        result = null;
        var flags = System.Reflection.BindingFlags.Public
            | (isStatic ? System.Reflection.BindingFlags.Static : System.Reflection.BindingFlags.Instance);
        var candidates = new List<System.Reflection.MethodInfo>();
        foreach (var m in type.GetMethods(flags))
        {
            if (m.Name != name || m.IsGenericMethodDefinition) continue;
            var ps = m.GetParameters();
            if (ps.Length <= lispArgs.Length) continue;           // need omitted optional params
            if (OptionalDeclaration(type, m, lispArgs.Length) == null) continue;
            candidates.Add(m);
        }
        if (candidates.Count == 0) return false;

        // Closest arity first (fewest filled-in defaults), declaration order within
        // an arity -- OrderBy is stable. Each candidate is tried in turn rather than
        // committing to one up front: an overload set can differ only in the type of
        // a parameter the caller did supply (JsonDocument.Parse has five overloads,
        // all of arity 2), and picking by arity alone lands on whichever reflection
        // returned first, then reports "method not found" when the supplied argument
        // does not convert to that one.
        foreach (var m in candidates.OrderBy(m => m.GetParameters().Length).ThenBy(SpanOverloadRank)
                     .ThenByDescending(m => NumericOverloadPreference(m, lispArgs)))
        {
            if (!SpanParamsFit(m, lispArgs)) continue;
            var bps = m.GetParameters();
            var full = new object?[bps.Length];
            bool ok = true;
            LispErrorException.QuietDepth++;
            try
            {
                for (int i = 0; i < lispArgs.Length; i++)
                    full[i] = LispToDotNetParam(lispArgs[i], bps[i].ParameterType);
            }
            catch { ok = false; }   // supplied args not convertible to this overload
            finally { LispErrorException.QuietDepth--; }
            if (!ok) continue;
            var dps = OptionalDeclaration(type, m, lispArgs.Length)!;
            for (int i = lispArgs.Length; i < bps.Length; i++)
                full[i] = dps[i].HasDefaultValue ? dps[i].DefaultValue : Type.Missing;

            try
            {
                result = InvokeMethod(m, target, full);
                if (PlainArgTypes(lispArgs, 0) is { } plainTypes && !type.IsCOMObject
                    && !ValueCanPickAnother(candidates, m, lispArgs))
                    _optionalDefaultsCache[new InvokeKey(type, name, plainTypes)] = new OptionalCall(
                        m, bps.Select(p => p.ParameterType).ToArray(),
                        Enumerable.Range(0, bps.Length)
                            .Select(i => i < lispArgs.Length ? null : (dps[i].HasDefaultValue ? dps[i].DefaultValue : Type.Missing))
                            .ToArray());
                return true;
            }
            catch (System.Reflection.TargetInvocationException tie)
            {
                throw DotNetInvokeError($"DOTNET:{(isStatic ? "STATIC" : "INVOKE")} {type.Name}.{name}", tie);
            }
        }
        return false;
    }

    /// <summary>Pre-empt InvokeMember for the one case its default binder gets
    /// wrong: when a same-arity catch-all <c>(object, ...)</c> overload coexists
    /// with a fully-typed one, InvokeMember may box an integer/pointer arg to the
    /// object overload: e.g. <c>Marshal.WriteIntPtr(object,int,IntPtr)</c> gets
    /// picked over <c>(IntPtr,int,IntPtr)</c> and writes into a boxed value
    /// instead of native memory (corrupting char** builds; dotcl/dotcl FFI
    /// regression). Fires ONLY when an object-param overload is present AND a
    /// 0-object-param overload exists that every arg marshals to; otherwise
    /// returns false and the normal InvokeMember path runs unchanged. Runs after
    /// the cache miss, so well-typed cacheable calls never reach it.</summary>
    private static bool TryInvokeMostSpecificOverload(
        Type type, string name, object? target, LispObject[] lispArgs, bool isStatic, out object? result)
    {
        result = null;
        var flags = System.Reflection.BindingFlags.Public
            | (isStatic ? System.Reflection.BindingFlags.Static : System.Reflection.BindingFlags.Instance);
        List<System.Reflection.MethodInfo> cands = new();
        bool sawObjectOverload = false;
        foreach (var m in type.GetMethods(flags))
        {
            if (m.Name != name || m.IsGenericMethodDefinition) continue;
            var ps = m.GetParameters();
            if (ps.Length != lispArgs.Length) continue;
            bool fixedArity = true;
            bool hasObjectParam = false;
            foreach (var p in ps)
            {
                if (p.ParameterType.IsByRef || System.Attribute.IsDefined(p, typeof(ParamArrayAttribute)))
                { fixedArity = false; break; }
                if (p.ParameterType == typeof(object)) hasObjectParam = true;
            }
            if (!fixedArity) continue;
            if (hasObjectParam) sawObjectOverload = true;
            cands.Add(m);
        }
        // Only intervene in the catch-all-ambiguity case; leave everything else to
        // the binder so this stays a narrow, low-risk correction.
        if (!sawObjectOverload || cands.Count < 2) return false;

        foreach (var m in cands
                     .OrderBy(mi => mi.GetParameters().Count(p => p.ParameterType == typeof(object)))
                     .ThenByDescending(mi => NumericOverloadPreference(mi, lispArgs)))
        {
            // Consider only fully-typed overloads; if none convert, defer to the
            // normal path rather than forcing an object overload here.
            if (m.GetParameters().Any(p => p.ParameterType == typeof(object))) break;
            if (!SpanParamsFit(m, lispArgs)) continue;
            var ps = m.GetParameters();
            var converted = new object?[ps.Length];
            bool ok = true;
            for (int i = 0; i < ps.Length; i++)
            {
                LispErrorException.QuietDepth++;
                try { converted[i] = LispToDotNetParam(lispArgs[i], ps[i].ParameterType); }
                catch { ok = false; break; }
                finally { LispErrorException.QuietDepth--; }
            }
            if (!ok) continue;
            try { result = m.Invoke(target, converted); return true; }
            catch (System.Reflection.TargetInvocationException tie)
            {
                throw DotNetInvokeError($"DOTNET:{(isStatic ? "STATIC" : "INVOKE")} {type.Name}.{name}", tie);
            }
            catch (ArgumentException) { /* not this overload after all; try next typed one */ }
        }
        return false;
    }

    private static bool IsRawSequenceArg(LispObject a)
        => a is Cons || (a is LispVector v && !v.IsCharVector);

    // The arguments whose declared .NET type decides the value, not the Lisp class.
    private static bool NeedsDeclaredTypeMarshal(LispObject a)
        => a is Nil || a is Ratio || a is Bignum;

    private static bool IsEnumerableParam(Type t)
        => t == typeof(System.Collections.IEnumerable)
           || (t.IsGenericType && t.GetGenericTypeDefinition() is var d
               && (d == typeof(IEnumerable<>) || d == typeof(IReadOnlyCollection<>)
                   || d == typeof(IReadOnlyList<>) || d == typeof(ICollection<>) || d == typeof(IList<>)));

    /// <summary>A Lisp list or vector passed to a method that has both a catch-all
    /// (params object[]) overload and a non-generic overload taking IEnumerable&lt;T&gt; in
    /// that position (String.Join, String.Concat): the binder takes the list as ONE
    /// object and prints it. Calls the enumerable overload instead.</summary>
    private static bool TryInvokeSequenceAsEnumerable(
        Type type, string name, object? target, bool isStatic, LispObject[] lispArgs, out object? result)
    {
        result = null;
        // Non-generic overloads first (Join(string, IEnumerable<string>)), then a generic
        // one instantiated over object (Join<T>(string, IEnumerable<T>)).
        foreach (bool generic in new[] { false, true })
        foreach (var m0 in type.GetMethods(System.Reflection.BindingFlags.Public
                     | (isStatic ? System.Reflection.BindingFlags.Static : System.Reflection.BindingFlags.Instance)))
        {
            if (m0.Name != name || m0.IsGenericMethodDefinition != generic) continue;
            if (generic && m0.GetGenericArguments().Length != 1) continue;
            System.Reflection.MethodInfo m = m0;
            if (generic)
            {
                try { m = m0.MakeGenericMethod(typeof(object)); } catch (ArgumentException) { continue; }
            }
            var ps = m.GetParameters();
            if (ps.Length != lispArgs.Length) continue;
            bool fits = true;
            for (int i = 0; i < ps.Length && fits; i++)
            {
                if (ps[i].ParameterType.IsByRef) fits = false;
                else if (IsRawSequenceArg(lispArgs[i]) && !IsEnumerableParam(ps[i].ParameterType)) fits = false;
            }
            if (!fits) continue;
            var converted = new object?[ps.Length];
            bool ok = true;
            for (int i = 0; i < ps.Length && ok; i++)
            {
                LispErrorException.QuietDepth++;
                try
                {
                    var pt = ps[i].ParameterType;
                    if (IsRawSequenceArg(lispArgs[i]))
                    {
                        // A list or vector becomes an array of the element type, which is an IEnumerable<T>.
                        var elem = pt.IsGenericType ? pt.GetGenericArguments()[0] : typeof(object);
                        converted[i] = LispToDotNetParam(lispArgs[i], elem.MakeArrayType());
                    }
                    else converted[i] = LispToDotNetParam(lispArgs[i], pt);
                }
                catch { ok = false; }
                finally { LispErrorException.QuietDepth--; }
            }
            if (!ok) continue;
            try { result = InvokeMethod(m, target, converted); return true; }
            catch (ArgumentException) { }
        }
        return false;
    }

    // An exact non-integer prefers Double over Decimal; a bignum prefers BigInteger, then Double, then Decimal.
    private static int NumericOverloadPreference(
        System.Reflection.MethodBase m, LispObject[] lispArgs)
    {
        var ps = m.GetParameters();
        int score = 0;
        for (int i = 0; i < ps.Length && i < lispArgs.Length; i++)
            score += NumericParamPreference(lispArgs[i], ps[i].ParameterType);
        return score;
    }

    private static int NumericParamPreference(LispObject arg, Type pt)
    {
        if (arg is Ratio)
        {
            if (pt == typeof(double)) return 40;
            if (pt == typeof(decimal)) return 30;
            if (pt == typeof(float)) return 20;
        }
        else if (arg is Bignum)
        {
            if (pt == typeof(System.Numerics.BigInteger)) return 50;
            if (pt == typeof(double)) return 40;
            if (pt == typeof(decimal)) return 30;
            if (pt == typeof(float)) return 20;
        }
        return 0;
    }

    /// <summary>Fallback for dotnet:invoke / dotnet:static when InvokeMember's
    /// default binder finds no overload, because it matches on the args' Lisp
    /// runtime types and can't see conversions like Lisp-list -> T[] or
    /// Lisp-fn -> delegate. Finds a same-name, same-arity, fixed (no ref/params)
    /// method whose declared parameter types every supplied arg marshals to via
    /// LispToDotNet, and invokes it. Purely additive: only runs after the binder
    /// has already failed. Prefers candidates with an array parameter so the
    /// list->T[] case is deterministic. Returns true and sets RESULT on success.</summary>
    /// <summary>How many array parameters of M take the storage of the Lisp vector given for them as it is (the same element
    /// type), less how many would take a converted copy.</summary>
    private static int StorageMatchScore(System.Reflection.MethodInfo m, LispObject[] lispArgs)
    {
        var ps = CachedParameters(m);
        int score = 0;
        for (int i = 0; i < ps.Length && i < lispArgs.Length; i++)
        {
            if (!ps[i].ParameterType.IsArray || lispArgs[i] is not LispVector) continue;
            if (VectorStorageArray(lispArgs[i]) is not { } storage) continue;
            score += storage.GetType().GetElementType() == ps[i].ParameterType.GetElementType() ? 1 : -1;
        }
        return score;
    }

    private static bool TryInvokeWithMarshalledArgs(
        Type type, string name, object? target, LispObject[] lispArgs, bool isStatic, out object? result)
    {
        result = null;
        var flags = System.Reflection.BindingFlags.Public
            | (isStatic ? System.Reflection.BindingFlags.Static : System.Reflection.BindingFlags.Instance);
        var candidates = new List<System.Reflection.MethodInfo>();
        foreach (var m in type.GetMethods(flags))
        {
            if (m.Name != name || m.IsGenericMethodDefinition) continue;
            var ps = m.GetParameters();
            if (ps.Length != lispArgs.Length) continue;
            bool ok = true;
            foreach (var p in ps)
                if (p.ParameterType.IsByRef
                    || System.Attribute.IsDefined(p, typeof(ParamArrayAttribute)))
                { ok = false; break; }
            if (ok) candidates.Add(m);
        }
        // Order candidates by specificity so the fallback picks the intended
        // overload, not a catch-all:
        //   1. fewer System.Object parameters first: an obsolete (object, ...)
        //      overload must lose to the typed one. e.g. Marshal.WriteIntPtr has
        //      both (IntPtr,int,IntPtr) and (object,int,IntPtr); since a Lisp
        //      integer marshals to object just as readily as to IntPtr, the object
        //      overload would otherwise win by iteration order and write into a
        //      boxed value instead of native memory (corrupting char** builds).
        //   2. then prefer an array parameter (the list -> T[] case this enables).
        int objParamCount(System.Reflection.MethodInfo m) =>
            m.GetParameters().Count(p => p.ParameterType == typeof(object));
        bool hasArrayParam(System.Reflection.MethodInfo m) =>
            m.GetParameters().Any(p => p.ParameterType.IsArray);
        var spanCandidates = candidates.Where(c => SpanOverloadRank(c) > 0).OrderBy(SpanOverloadRank).ToList();
        candidates.RemoveAll(spanCandidates.Contains);
        bool preferNumeric = lispArgs.Any(a => a is Ratio || a is Bignum);
        candidates.Sort((a, b) =>
        {
            int byObj = objParamCount(a) - objParamCount(b);
            if (byObj != 0) return byObj;
            if (preferNumeric)
            {
                int byNumeric = NumericOverloadPreference(b, lispArgs)
                    .CompareTo(NumericOverloadPreference(a, lispArgs));
                if (byNumeric != 0) return byNumeric;
            }
            // An array parameter whose element type is the storage type of the Lisp vector given for it takes the
            // vector's own storage (a write by the callee reaches the vector); one of another element type would
            // take a converted copy, which Marshal.Copy(byte-vector, 0, pointer, 3) would write three INTs of.
            int byStorage = StorageMatchScore(b, lispArgs) - StorageMatchScore(a, lispArgs);
            if (byStorage != 0) return byStorage;
            return (hasArrayParam(b) ? 1 : 0) - (hasArrayParam(a) ? 1 : 0);
        });
        candidates.AddRange(spanCandidates);

        (LispObject arg, Type type)? nonSimple = null;
        foreach (var m in candidates)
        {
            if (nonSimple == null && NonSimpleArrayArg(m, lispArgs) is int j and >= 0)
                nonSimple = (lispArgs[j], m.GetParameters()[j].ParameterType);
            if (!SpanParamsFit(m, lispArgs)) continue;
            var ps = m.GetParameters();
            var converted = new object?[ps.Length];
            bool converall = true;
            for (int i = 0; i < ps.Length; i++)
            {
                LispErrorException.QuietDepth++;
                try { converted[i] = LispToDotNetParam(lispArgs[i], ps[i].ParameterType); }
                catch { converall = false; break; }
                finally { LispErrorException.QuietDepth--; }
            }
            if (!converall) continue;
            try { result = InvokeMethod(m, target, converted); return true; }
            catch (System.Reflection.TargetInvocationException tie)
            {
                throw DotNetInvokeError($"DOTNET:{(isStatic ? "STATIC" : "INVOKE")} {type.Name}.{name}", tie);
            }
            catch (ArgumentException) { /* wrong overload; try next */ }
        }
        if (nonSimple is var (nsArg, nsType)) throw NonSimpleArrayArgError(nsArg, nsType);
        return false;
    }

    /// <summary>(dotnet:static "Type" "Member" &rest args)
    /// Read-side entry point for static methods, properties, and fields.
    /// Type.InvokeMember dispatches based on member kind + arg count.</summary>
    [ThreadStatic] private static Type[]?[]? _fastArgTypes;
    /// <summary>An argument the cached-method fast paths take as it is: a number, string, character, T,
    /// or a wrapped .NET object (not a cast one, which carries an interface to prefer). NIL, ratios,
    /// bignums, lists, vectors and functions are marshalled by the declared parameter type, so they
    /// take the general path.</summary>
    private static bool IsPlainFastArg(LispObject a)
        => a is Fixnum || a is DoubleFloat || a is SingleFloat || a is LispString || a is LispChar || a is T
           || (a is LispDotNetObject d && a is not LispDotNetBoxed && d.Value is not null);


    /// <summary>One entry of the direct-mapped table the plain fast paths of dotnet:invoke / dotnet:static
    /// look in first. The key is the receiver type (or the type-name string of a static call) and the member
    /// name string by reference (the call site's constant gives the same string every time), and the types of
    /// the arguments: a hit needs no hashing of the name and no dictionary probe. The entry is immutable.</summary>
    private sealed class FastCall
    {
        internal object Key = null!;
        internal string Name = null!;
        internal bool IsStatic;
        internal Type[] ArgTypes = null!;
        internal System.Reflection.MethodInfo Method = null!;
        internal bool VoidCall;
    }

    private static readonly FastCall?[] _fastCalls = new FastCall?[2048];

    /// <summary>How many calls the table answered (read by tests).</summary>
    internal static long FastCallHits;

    private static int FastCallSlot(object key, string name, bool isStatic)
        => (System.Runtime.CompilerServices.RuntimeHelpers.GetHashCode(key) * 31
            + System.Runtime.CompilerServices.RuntimeHelpers.GetHashCode(name) + (isStatic ? 1 : 0)) & 2047;

    private static bool FastCallMatches(FastCall e, object key, string name, bool isStatic, Type[] argTypes)
    {
        if (!ReferenceEquals(e.Key, key) || !ReferenceEquals(e.Name, name) || e.IsStatic != isStatic
            || e.ArgTypes.Length != argTypes.Length) return false;
        for (int i = 0; i < argTypes.Length; i++)
            if (!ReferenceEquals(e.ArgTypes[i], argTypes[i])) return false;
        return true;
    }

    /// <summary>DOTNET:STATIC with plain arguments (fixnum, float, string; no NIL, list, ratio or
    /// bignum, which the general path marshals by the declared parameter type) whose overload is
    /// already in the method cache: look the method up with no allocation beyond the argument
    /// array, invoke it, and answer. Anything else, or a first call, returns false and takes the
    /// general path, which fills the cache.</summary>
    private static bool TryStaticFastPath(LispObject[] args, out LispObject result)
    {
        result = null!;
        int n = args.Length - 2;
        if (!(args[0] is LispString || args[0] is Symbol) || !(args[1] is LispString || args[1] is Symbol)) return false;
        for (int i = 2; i < args.Length; i++)
            if (!IsPlainFastArg(args[i]))
                return false;
        string typeName = NameArg(args[0]), memberName = NameArg(args[1]);
        var callArgs = new object?[n];
        var scratch = (_fastArgTypes ??= new Type[]?[8])[n] ??= new Type[n];
        for (int i = 0; i < n; i++)
        {
            var o = FastArgToDotNet(args[i + 2]);
            if (o is null) return false;
            callArgs[i] = o;
            scratch[i] = o.GetType();
        }
        int slot = FastCallSlot(typeName, memberName, true);
        var hit = _fastCalls[slot];
        System.Reflection.MethodInfo? method;
        bool voidCall;
        Type? type = null;
        if (hit != null && FastCallMatches(hit, typeName, memberName, true, scratch))
        {
            method = hit.Method; voidCall = hit.VoidCall;
            FastCallHits++;
        }
        else
        {
            type = ResolveDotNetType(typeName);
            if (type.IsCOMObject) return false;
            if (!_invokeMethodCache.TryGetValue(new InvokeKey(type, memberName, scratch), out method))
                return false;
            if (method is null)
            {
                if (!TryInvokeBoundPlan(type, memberName, null, callArgs, scratch, true, out var planValue, out var planVoid)) return false;
                result = planVoid ? MultipleValues.Values0() : MultipleValues.Primary(DotNetToLisp(planValue));
                return true;
            }
            voidCall = method.ReturnType == typeof(void) && IsVoidReturningCall(type, memberName, n);
            _fastCalls[slot] = new FastCall { Key = typeName, Name = memberName, IsStatic = true,
                ArgTypes = (Type[])scratch.Clone(), Method = method, VoidCall = voidCall };
        }
        object? value;
        try
        {
            value = method.Invoke(null, DoNotWrapExceptions, null, callArgs, null);
        }
        catch (Exception e) when (!IsLispOriginatedException(e))
        {
            type ??= ResolveDotNetType(typeName);
            throw DotNetInvokeError($"DOTNET:STATIC {type.FullName ?? type.Name}.{memberName}", e, e);
        }
        result = voidCall ? MultipleValues.Values0() : MultipleValues.Primary(DotNetToLisp(value));
        return true;
    }

    /// <summary>DOTNET:STATIC. A void call produces no values; see DotNetInvoke.</summary>
    public static LispObject DotNetStatic(LispObject[] args)
    {
        if (args.Length >= 2 && args.Length <= 6 && TryStaticFastPath(args, out var fast))
            return fast;
        if (args.Length >= 3 && TryGenericEnumerableFast(args, out var genericEnum))
            return genericEnum;
        if ((!_genericInferredCache.IsEmpty || !_optionalDefaultsCache.IsEmpty) && args.Length >= 2 && TryInferredGenericCached(args, true, out var gen))
            return gen;
        var value = DotNetStaticImpl(args);
        try
        {
            if (args.Length >= 2
                && IsVoidReturningCall(ResolveDotNetType(NameArg(args[0])),
                                       NameArg(args[1]), args.Length - 2))
                return MultipleValues.Values0();
        }
        catch (Exception) { }
        return MultipleValues.Primary(value);
    }

    private static LispObject DotNetStaticImpl(LispObject[] args)
    {
        if (args.Length < 2)
            throw new LispErrorException(new LispProgramError(
                "DOTNET:STATIC: requires at least 2 arguments (type-name member-name &rest args)"));

        string typeName = NameArg(args[0]);
        string memberName = NameArg(args[1]);
        var type = ResolveDotNetType(typeName);
        // Task.Run(lambda): the generic inference below finds Run<TResult>'s TResult by calling the lambda
        // with default arguments (once per candidate overload) before the real run, so a lambda with an effect
        // ran three times. A Lisp function has no declared result type to find out anyway: run it once, as
        // Func<object>, and wait for the Task it returns, if it returns one, as C# does for Run(Func<Task>).
        if (type == typeof(System.Threading.Tasks.Task) && memberName == "Run"
            && args.Length == 3 && args[2] is LispFunction runFn)
            return DotNetToLisp(RunLispFunctionAsTask(runFn));
        RejectNilForValueTypes(type, memberName, args.Skip(2).ToArray(), isStatic: true);
        var callArgs = LispArgsToDotNetGeneric(args.Skip(2).ToArray());

        // Declared-type marshalling for nil defaults and for a ratio or bignum as object.
        if (args.Skip(2).Any(NeedsDeclaredTypeMarshal)
            && TryInvokeWithMarshalledArgs(type, memberName, null, args.Skip(2).ToArray(), true, out var pre))
            return DotNetToLisp(pre);

        try
        {
            if (TryInvokeGenericEnumerableOverload(type, memberName, callArgs, out var viaGenericEnum))
                return DotNetToLisp(viaGenericEnum);
            if (args.Skip(2).Any(IsRawSequenceArg)
                && TryInvokeSequenceAsEnumerable(type, memberName, null, true, args.Skip(2).ToArray(), out var viaSeq))
                return DotNetToLisp(viaSeq);
            if (TryCachedInvoke(type, memberName, null, callArgs, true, out var cached))
                return DotNetToLisp(cached);
            // Guard against InvokeMember binding an integer/pointer arg to a
            // catch-all (object, ...) overload when a typed one exists.
            if (TryInvokeMostSpecificOverload(type, memberName, null, args.Skip(2).ToArray(), true, out var spec))
                return DotNetToLisp(spec);
            object? result;
            try { result = type.InvokeMember(memberName, StaticReadFlags, null, null, callArgs); }
            catch (InvalidOperationException ioe) when (IsOpenGenericInvoke(ioe, type, memberName, callArgs.Length, true))
            {
                throw new MissingMethodException($"Method '{type.FullName}.{memberName}' not found.", ioe);
            }
            return DotNetToLisp(result);
        }
        catch (MissingMethodException mme)
        {
            // No exact overload: retry allowing omitted C# optional parameters (#24).
            if (TryInvokeWithOptionalDefaults(type, memberName, null, args.Skip(2).ToArray(), true, out var r))
                return DotNetToLisp(r);
            // A Lisp vector or a Lisp function fixes a generic method's type
            // arguments; try that before the non-generic marshalled fallback.
            if (args.Skip(2).Any(a => a is LispVector || a is LispFunction))
            {
                try
                {
                    if (TryInvokeGenericStaticInferred(type, memberName, args.Skip(2).ToArray(), out var rv))
                        return DotNetToLisp(rv);
                }
                catch (System.Reflection.TargetInvocationException tie)
                {
                    throw DotNetInvokeError($"DOTNET:STATIC {typeName}.{memberName}", tie);
                }
            }
            // Or retry marshalling each arg to a candidate's declared param types
            // (e.g. Lisp list -> T[]), which the binder's runtime-type match misses.
            if (TryInvokeWithMarshalledArgs(type, memberName, null, args.Skip(2).ToArray(), true, out var r2))
                return DotNetToLisp(r2);
            // A generic method named outright, (dotnet:static "System.Linq.Enumerable"
            // "Select" list fn), reaches none of the above: InvokeMember cannot
            // instantiate a generic definition, so the very method the caller named by
            // hand failed while calling it as an extension on the same list worked.
            // Its first parameter is the receiver, which is what the extension path
            // already infers type arguments from; restrict it to THIS type so naming a
            // class does not silently reach another class's extension method.
            var rest = args.Skip(3).ToArray();
            // This runs inside a catch block, so a TargetInvocationException it throws is
            // not seen by the sibling catch below: translate it here.
            try
            {
                if (args.Length >= 3 && LispToDotNetGeneric(args[2]) is object recv
                    && TryInvokeExtensionMethod(recv.GetType(), memberName, recv, rest, out var r3, type))
                    return DotNetToLisp(r3);
            }
            catch (System.Reflection.TargetInvocationException tie)
            {
                throw DotNetInvokeError($"DOTNET:STATIC {typeName}.{memberName}", tie);
            }
            try
            {
                if (TryInvokeGenericStaticInferred(type, memberName, args.Skip(2).ToArray(), out var r4))
                    return DotNetToLisp(r4);
            }
            catch (System.Reflection.TargetInvocationException tie)
            {
                throw DotNetInvokeError($"DOTNET:STATIC {typeName}.{memberName}", tie);
            }
            if (ArgumentRangeError(type, memberName, args.Skip(2).ToArray(), true) is { } rangeErr)
                throw rangeErr;
            throw MemberNotFoundError(type, memberName, args.Skip(2).ToArray(), true, mme);
        }
        catch (NotSupportedException)
        {
            // Reflection cannot call a method that takes or returns a Span.
            if (TryInvokeWithMarshalledArgs(type, memberName, null, args.Skip(2).ToArray(), true, out var rs))
                return DotNetToLisp(rs);
            throw RefStructReturnError("STATIC", type, memberName) ?? (Exception)new NotSupportedException();
        }
        catch (System.Reflection.TargetInvocationException tie)
        {
            throw DotNetInvokeError($"DOTNET:STATIC {typeName}.{memberName}", tie);
        }
    }

    private static System.Threading.Tasks.Task<object?> RunLispFunctionAsTask(LispFunction fn)
    {
        var del = (Func<object?>)CreateLispDelegate(fn, typeof(Func<object>));
        return System.Threading.Tasks.Task.Run<object?>(() =>
        {
            var v = del();
            if (v is System.Threading.Tasks.Task t)
            {
                t.GetAwaiter().GetResult();
                var rt = t.GetType();
                return rt.IsGenericType && rt.GetProperty("Result") is { } prop
                       && prop.PropertyType.Name != "VoidTaskResult"
                    ? prop.GetValue(t) : null;
            }
            return v;
        });
    }

    /// <summary>(dotnet:%set-static "Type" "Member" &rest indexer-args value)
    /// Write-side entry point. Last argument is the value to assign;
    /// preceding args (if any) are property indexer arguments.</summary>
    public static LispObject DotNetSetStatic(LispObject[] args)
    {
        if (args.Length < 3)
            throw new LispErrorException(new LispProgramError(
                "DOTNET:%SET-STATIC: requires at least 3 arguments (type-name member-name [indexers...] value)"));

        string typeName = NameArg(args[0]);
        string memberName = NameArg(args[1]);
        var type = ResolveDotNetType(typeName);
        RejectNilForValueTypes(type, memberName, args.Skip(2).ToArray(), isStatic: true, setter: true);
        var callArgs = LispArgsToDotNetGeneric(args.Skip(2).ToArray());

        try
        {
            type.InvokeMember(memberName, StaticWriteFlags, null, null, callArgs);
            return args[args.Length - 1];
        }
        catch (System.Reflection.TargetInvocationException tie)
        {
            throw DotNetInvokeError($"DOTNET:%SET-STATIC {typeName}.{memberName}", tie);
        }
    }

    /// <summary>(dotnet:invoke object "Member" &rest args)
    /// Read-side entry point for instance methods, properties, fields, and
    /// COM IDispatch members. Type.InvokeMember on the runtime type routes
    /// transparently for both managed and __ComObject targets.</summary>
    // Interop frames (marshalling + reflection / delegate dispatch) are far
    // fatter than plain Lisp calls, so a delegate-callback recursion can burn
    // through the whole 256-call periodic-check window and die as a fatal
    // StackOverflowException. Worse, the DEEP margin matters here: after the
    // condition is thrown, every interop level catches and rethrows
    // (TargetInvocationException unwrap), and .NET's managed exception
    // dispatch (EH.DispatchEx) runs on the remaining stack: with only the
    // fixed probe's headroom the DISPATCH itself overflows. So every 16th
    // interop call runs the margined probe (~256KB headroom, room for signal
    // + EH dispatch); the other 15 run the cheap fixed probe as a backstop.
    // 16 levels of interop frames stay well under the margin.
    [ThreadStatic] private static int s_interopStackCheckCounter;

    private static void InteropStackCheck()
    {
        if ((++s_interopStackCheckCounter & 15) == 0
                ? !Compat.TryEnsureSufficientExecutionStackWithMargin()
                : !Compat.TryEnsureSufficientExecutionStack())
            throw new LispErrorException(new LispStorageCondition(
                "Stack overflow in dotnet:invoke"));
    }

    /// <summary>
    /// DOTNET:INVOKE. A method that returns void produces no values, matching what
    /// the compiled typed path emits (EmitDotnetResultMarshal). Reflection reports
    /// a void return and a null return identically, so the answer comes from the
    /// signature rather than from the result.
    ///
    /// The single value is republished on the way out because an ARGUMENT of this
    /// call may itself have been a void call: the count is thread state, so the
    /// zero published there would otherwise still be standing.
    /// </summary>
    /// <summary>DOTNET:INVOKE of a method with plain arguments (fixnum, float, string) whose overload
    /// is already in the method cache: no per-call LINQ, no marshalling checks, one argument array.
    /// The first call of a shape, a NIL / list / ratio / bignum argument, an array or COM receiver,
    /// and anything not in the cache return false and take the general path, which fills the cache.</summary>
    /// <summary>LispToDotNetGeneric for the arguments the plain fast paths see most: the common sealed Lisp classes are
    /// told apart by an exact class test, so a fixnum or a string does not first pass the class tests (LispDotNetBoxed,
    /// LispDotNetObject) the general switch begins with, each of which is a call into the runtime's cast helper.</summary>
    /// <summary>How many arguments the exact class tests answered (read by tests).</summary>
    internal static long FastExactArgs;

    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    private static object? FastArgToDotNet(LispObject a)
    {
        var t = a.GetType();
        if (t == typeof(LispString)) { FastExactArgs++; return System.Runtime.CompilerServices.Unsafe.As<LispString>(a).Value; }
        if (t == typeof(Fixnum))
        {
            FastExactArgs++;
            long v = System.Runtime.CompilerServices.Unsafe.As<Fixnum>(a).Value;
            return (v >= int.MinValue && v <= int.MaxValue) ? (object)(int)v : v;
        }
        return LispToDotNetGeneric(a);
    }

    /// <summary>The receiver of a plain fast-path call: a wrapped .NET object (the common case) by an exact class test,
    /// anything else as InvocationReceiver does.</summary>
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    private static object? FastReceiver(LispObject a)
        => a.GetType() == typeof(LispDotNetObject)
            ? System.Runtime.CompilerServices.Unsafe.As<LispDotNetObject>(a).Value
            : InvocationReceiver(a);

    private static bool TryInstanceFastPath(LispObject[] args, out LispObject result)
    {
        result = null!;
        int n = args.Length - 2;
        if (n < 0 || !(args[1] is LispString || args[1] is Symbol)) return false;
        for (int i = 2; i < args.Length; i++)
            if (!IsPlainFastArg(args[i]))
                return false;
        var target = FastReceiver(args[0]);
        if (target is null || target is Array) return false;
        var type = target.GetType();
        string memberName = NameArg(args[1]);
        var callArgs = n == 0 ? Array.Empty<object?>() : new object?[n];
        var scratch = (_fastArgTypes ??= new Type[]?[8])[n] ??= new Type[n];
        for (int i = 0; i < n; i++)
        {
            var o = FastArgToDotNet(args[i + 2]);
            if (o is null) return false;
            callArgs[i] = o;
            scratch[i] = o.GetType();
        }
        int slot = FastCallSlot(type, memberName, false);
        var hit = _fastCalls[slot];
        System.Reflection.MethodInfo? method;
        bool voidCall;
        if (hit != null && FastCallMatches(hit, type, memberName, false, scratch))
        {
            method = hit.Method; voidCall = hit.VoidCall;
            FastCallHits++;
        }
        else
        {
            if (type.IsCOMObject) return false;
            if (!_invokeMethodCache.TryGetValue(new InvokeKey(type, memberName, scratch), out method))
                return false;
            if (method is null)
            {
                if (!TryInvokeBoundPlan(type, memberName, target, callArgs, scratch, false, out var planValue, out var planVoid)) return false;
                result = planVoid ? MultipleValues.Values0() : MultipleValues.Primary(DotNetToLisp(planValue));
                return true;
            }
            if (method.IsStatic) return false;
            // A method that returns a value is not a void call: the other overloads of that name need no look.
            voidCall = method.ReturnType == typeof(void) && IsVoidReturningCall(type, memberName, n);
            _fastCalls[slot] = new FastCall { Key = type, Name = memberName, IsStatic = false,
                ArgTypes = (Type[])scratch.Clone(), Method = method, VoidCall = voidCall };
        }
        object? value;
        try
        {
            value = method.Invoke(target, DoNotWrapExceptions, null, callArgs, null);
        }
        catch (Exception e) when (!IsLispOriginatedException(e))
        {
            throw DotNetInvokeError($"DOTNET:INVOKE {type.Name}.{memberName}", e, e);
        }
        result = voidCall ? MultipleValues.Values0() : MultipleValues.Primary(DotNetToLisp(value));
        return true;
    }

    private static System.Collections.Concurrent.ConcurrentDictionary<(Type, string), System.Reflection.PropertyInfo?>? _lz__propertyForIndexerCache;
    private static System.Collections.Concurrent.ConcurrentDictionary<(Type, string), System.Reflection.PropertyInfo?> _propertyForIndexerCache => System.Threading.Volatile.Read(ref _lz__propertyForIndexerCache) ?? System.Threading.Interlocked.CompareExchange(ref _lz__propertyForIndexerCache, new(), null) ?? _lz__propertyForIndexerCache!;

    /// <summary>How many calls took a property's value and indexed it (match.Groups[1]) without a failed method
    /// lookup first (read by tests).</summary>
    internal static long PropertyIndexerHits;

    /// <summary>The readable, non-indexed instance property NAME of TYPE when TYPE has no public instance method of
    /// that name (so a call with arguments can only mean "index the property's value"), else null.</summary>
    private static System.Reflection.PropertyInfo? PropertyForIndexer(Type type, string name)
        => _propertyForIndexerCache.GetOrAdd((type, name), static k =>
        {
            var (t, n) = k;
            if (t.IsCOMObject) return null;
            if (t.GetMethods(System.Reflection.BindingFlags.Public | System.Reflection.BindingFlags.Instance)
                 .Any(m => m.Name == n && !m.IsSpecialName))
                return null;
            return t.GetProperties(System.Reflection.BindingFlags.Public | System.Reflection.BindingFlags.Instance)
                    .FirstOrDefault(p => p.Name == n && p.CanRead && p.GetIndexParameters().Length == 0);
        });

    /// <summary>A property called with arguments is its value indexed, as in C# (match.Groups[1]): the indexer of the
    /// value takes the arguments.</summary>
    private static bool TryInvokePropertyIndexer(Type type, string memberName, object? target, LispObject[] args,
        out LispObject result)
    {
        result = null!;
        if (PropertyForIndexer(type, memberName) is not { } prop
            || DotNetToLisp(prop.GetValue(target)) is not LispDotNetObject held)
            return false;
        var viaIndexer = new LispObject[args.Length];
        viaIndexer[0] = held;
        viaIndexer[1] = ItemName;
        Array.Copy(args, 2, viaIndexer, 2, args.Length - 2);
        System.Threading.Interlocked.Increment(ref PropertyIndexerHits);
        result = DotNetInvoke(viaIndexer);
        return true;
    }

    private static readonly LispString ItemName = new LispString("Item");

    public static LispObject DotNetInvoke(LispObject[] args)
    {
        if (args.Length >= 2 && args.Length <= 7 && TryInstanceFastPath(args, out var fast))
            return fast;
        if ((args.Length == 3 || args.Length == 2) && TryClosedExtension(args, out var closedExt))
            return closedExt;
        if (args.Length > 2 && args[1] is LispString && FastReceiver(args[0]) is { } indexedTarget && !(indexedTarget is Array)
            && TryInvokePropertyIndexer(indexedTarget.GetType(), NameArg(args[1]), indexedTarget, args, out var indexed))
            return indexed;
        if ((!_genericInferredCache.IsEmpty || !_optionalDefaultsCache.IsEmpty) && args.Length >= 2 && TryInferredGenericCached(args, false, out var gen))
            return gen;
        var value = DotNetInvokeImpl(args);
        try
        {
            var target = InvocationReceiver(args[0]);
            if (target != null
                && IsVoidReturningCall(target.GetType(), NameArg(args[1]), args.Length - 2))
                return MultipleValues.Values0();
        }
        catch (Exception) { }
        return MultipleValues.Primary(value);
    }

    /// <summary>How many dotnet:invoke calls reached the general path (read by tests).</summary>
    internal static long GeneralInvokeCalls;

    private static LispObject DotNetInvokeImpl(LispObject[] args)
    {
        GeneralInvokeCalls++;
        InteropStackCheck();
        if (args.Length < 2)
            throw new LispErrorException(new LispProgramError(
                "DOTNET:INVOKE: requires at least 2 arguments (object member-name &rest args)"));

        var target = InvocationReceiver(args[0]);
        if (target == null)
            throw new LispErrorException(new LispTypeError(
                args[0] is Nil
                    ? $"DOTNET:INVOKE: the receiver of {NameArg(args[1])} is NIL, which is how a .NET null arrives (a method that found nothing, such as Type.GetMethod, or a property that is not set)"
                    : "DOTNET:INVOKE: first argument must be a .NET object, string, character or number",
                args[0]));

        string memberName = NameArg(args[1]);
        var type = target.GetType();
        if (target is not Array) RejectNilForValueTypes(type, memberName, args.Skip(2).ToArray(), isStatic: false);
        var callArgs = LispArgsToDotNetGeneric(args.Skip(2).ToArray());

        // C# arrays don't expose get_Item/set_Item as named methods; route to
        // Array.GetValue / Array.SetValue instead.
        if (target is Array arr)
        {
            if (memberName == "get_Item")
            {
                var indices = callArgs.Select(Convert.ToInt32).ToArray();
                return DotNetToLisp(arr.GetValue(indices));
            }
            if (memberName == "set_Item")
            {
                var indices = callArgs.Take(callArgs.Length - 1).Select(Convert.ToInt32).ToArray();
                arr.SetValue(callArgs[callArgs.Length - 1], indices);
                return DotNetToLisp(callArgs[callArgs.Length - 1]);
            }
        }

        // Lisp NIL is ambiguous between .NET null and a value-type default (bool
        // false, etc.). The generic binder path below treats it as null, which is
        // wrong for value-type / Nullable<value> parameters: e.g.
        // (dotnet:invoke cb "set_IsChecked" nil) keeps IsChecked null instead of
        // false. When any arg is nil, first try parameter-type-aware marshalling
        // (LispToDotNet with the declared param type) so nil maps to the param's
        // natural default (bool/bool? -> false, ref/string/int? -> null).
        // Reference/string params still resolve to null, so this only changes the
        // previously-broken value-type case. A ratio or bignum goes the same way,
        // so an object parameter receives its boxed .NET value.
        if (args.Skip(2).Any(NeedsDeclaredTypeMarshal)
            && TryInvokeWithMarshalledArgs(type, memberName, target, args.Skip(2).ToArray(), false, out var pre))
            return DotNetToLisp(pre);

        // An instance method that only takes a delegate of another arity than the Lisp function
        // passed is not the one meant: an extension method of the right arity may be.
        if (InstanceDelegateArityMismatch(type, memberName, args.Skip(2).ToArray())
            && TryInvokeExtensionMethod(type, memberName, target, args.Skip(2).ToArray(), out var extByArity))
            return DotNetToLisp(extByArity);

        if (args.Skip(2).Any(IsRawSequenceArg)
            && TryInvokeSequenceAsEnumerable(type, memberName, target, false, args.Skip(2).ToArray(), out var viaSeq))
            return DotNetToLisp(viaSeq);

        // A property called with arguments is its value indexed (match.Groups[1]); no failed lookup first.
        if (args.Length > 2 && !(target is Array) && TryInvokePropertyIndexer(type, memberName, target, args, out var earlyIndexed))
            return earlyIndexed;

        // A call InvokeMember has already failed to find goes straight to the
        // fallbacks instead of throwing MissingMethodException again.
        InvokeKey? missKey = InvokeKeyFor(type, memberName, callArgs);
        if (missKey is { } seen && _invokeMemberMisses.ContainsKey(seen)
            && TryInvokeAfterMiss(type, memberName, target, args, callArgs, out var again))
            return again;

        try
        {
            // A COM object cast to a vtable interface (IConnectionPoint) may have no
            // IDispatch at all, so the cast interface goes first.
            if (type.IsCOMObject
                && (args[0] as LispDotNetBoxed)?.HintType is { IsInterface: true } comHint
                && (TryInvokeWithMarshalledArgs(comHint, memberName, target, args.Skip(2).ToArray(), false, out var viaIface)
                    || (args.Length == 2
                        && TryInvokeWithMarshalledArgs(comHint, "get_" + memberName, target, args.Skip(2).ToArray(), false, out viaIface))))
                return DotNetToLisp(viaIface);
            if (missKey is { } key && TryCachedInvoke(key, target, callArgs, false, out var cached))
                return DotNetToLisp(cached);
            object? result;
            try { result = type.InvokeMember(memberName, InstanceReadFlags, null, target, callArgs); }
            catch (InvalidOperationException ioe) when (IsOpenGenericInvoke(ioe, type, memberName, callArgs.Length, false))
            {
                throw new MissingMethodException($"Method '{type.FullName}.{memberName}' not found.", ioe);
            }
            return DotNetToLisp(result);
        }
        catch (MissingMethodException mme)
        {
            if (missKey is { } k) _invokeMemberMisses.TryAdd(k, 0);
            // The fallbacks look at interfaces too, and one of them can raise its own
            // "Method 'IFoo.M' not found."; the answer is the same, so it gets the same words.
            try
            {
                if (TryInvokeAfterMiss(type, memberName, target, args, callArgs, out var r))
                    return r;
            }
            catch (MissingMethodException) { }
            // A property called with arguments is the property's value indexed, as in C# (match.Groups[1]):
            // the indexer of the value takes the arguments.
            if (args.Length > 2 && TryInvokePropertyIndexer(type, memberName, target, args, out var viaProperty))
                return viaProperty;
            if (ArgumentRangeError(type, memberName, args.Skip(2).ToArray(), false) is { } rangeErr)
                throw rangeErr;
            throw MemberNotFoundError(type, memberName, args.Skip(2).ToArray(), false, mme);
        }
        catch (NotSupportedException)
        {
            if (TryInvokeWithMarshalledArgs(type, memberName, target, args.Skip(2).ToArray(), false, out var rs))
                return DotNetToLisp(rs);
            throw RefStructReturnError("INVOKE", type, memberName) ?? (Exception)new NotSupportedException();
        }
        catch (System.Reflection.TargetInvocationException tie)
        {
            throw DotNetInvokeError($"DOTNET:INVOKE {type.Name}.{memberName}", tie);
        }
        catch (System.Runtime.InteropServices.COMException ce) when (type.IsCOMObject)
        {
            // IDispatch reports an unknown name or a bad argument count directly,
            // not wrapped in TargetInvocationException.
            throw DotNetInvokeError($"DOTNET:INVOKE {type.Name}.{memberName}", ce, ce);
        }
    }

    // Keys (type, name, argument types) for which InvokeMember raised
    // MissingMethodException. A type's members do not change, so the answer does
    // not either.
    private static System.Collections.Concurrent.ConcurrentDictionary<InvokeKey, byte>? _lz__invokeMemberMisses;
    private static System.Collections.Concurrent.ConcurrentDictionary<InvokeKey, byte> _invokeMemberMisses => System.Threading.Volatile.Read(ref _lz__invokeMemberMisses) ?? System.Threading.Interlocked.CompareExchange(ref _lz__invokeMemberMisses, new(), null) ?? _lz__invokeMemberMisses!;

    /// <summary>The ways DOTNET:INVOKE tries a member once InvokeMember has not
    /// found it, in order. False when none applies.</summary>
    private static bool TryInvokeAfterMiss(Type type, string memberName, object target,
        LispObject[] args, object?[] callArgs, out LispObject result)
    {
        result = Nil.Instance;
        // No exact overload: retry allowing omitted C# optional parameters (#24).
        if (TryInvokeWithOptionalDefaults(type, memberName, target, args.Skip(2).ToArray(), false, out var r))
        { result = DotNetToLisp(r); return true; }
        // Or retry marshalling each arg to a candidate's declared param types
        // (e.g. Lisp list -> T[]), which the binder's runtime-type match misses.
        if (TryInvokeWithMarshalledArgs(type, memberName, target, args.Skip(2).ToArray(), false, out var r2))
        { result = DotNetToLisp(r2); return true; }
        // A member of an interface the type implements explicitly. Tried before
        // extension methods: it is the object's own member, where an extension
        // method is someone else's static function that happens to accept it.
        if (TryInvokeInterfaceMember(type, (args[0] as LispDotNetBoxed)?.HintType,
                                     memberName, target, callArgs, InstanceReadFlags, out var iface))
        { result = DotNetToLisp(iface); return true; }
        // The object's own generic method, which InvokeMember cannot instantiate.
        try
        {
            if (TryInvokeGenericInstanceInferred(type, memberName, target, args.Skip(2).ToArray(), out var generic))
            { result = DotNetToLisp(generic); return true; }
        }
        catch (System.Reflection.TargetInvocationException gtie)
        {
            throw DotNetInvokeError($"DOTNET:INVOKE {type.Name}.{memberName}", gtie);
        }
        // Last resort: an extension method (e.g. LINQ's Enumerable.Where);
        // a static method elsewhere whose first parameter accepts the receiver.
        try
        {
            if (TryInvokeExtensionMethod(type, memberName, target, args.Skip(2).ToArray(), out var ext))
            { result = DotNetToLisp(ext); return true; }
        }
        catch (System.Reflection.TargetInvocationException etie)
        {
            throw DotNetInvokeError($"DOTNET:INVOKE {type.Name}.{memberName} (extension)", etie);
        }
        return false;
    }

    // --- Extension-method fallback (dotcl/dotcl#45) ---
    // Cache of public static methods marked [Extension] by simple name, scanned
    // lazily across loaded assemblies on first lookup. Fallback-only, so normal
    // instance-method calls pay nothing.
    // Not readonly: null is the state it is in while Runtime's static initializer
    // runs (see ClearExtensionMethodCache), and a test puts it back in that state.
    private static System.Collections.Concurrent.ConcurrentDictionary<string, System.Reflection.MethodInfo[]>?
        _extensionMethodsByName = new();

    /// <summary>Drop the extension-method index. Called when an assembly loads: the
    /// index is keyed by name and each entry records what was loaded at the moment
    /// that name was first asked for, so a name probed before its assembly arrived
    /// would otherwise stay empty for the rest of the session -- which is the normal
    /// order for a nuget:require'd package.
    ///
    /// Safe to call before Runtime's static initializer has assigned the index: the
    /// AssemblyLoad handler can run INSIDE that initializer on the same thread
    /// (resolving the types it references loads assemblies such as
    /// Microsoft.Win32.Primitives and System.Reflection.Emit.Lightweight, and the
    /// handler itself is what first touches Runtime). The field is then still null,
    /// and there is nothing cached to clear.</summary>
    public static void ClearExtensionMethodCache()
    {
        var index = _extensionMethodsByName;
        if (index is not null) index.Clear();
    }

    private static System.Reflection.MethodInfo[] ExtensionMethodsNamed(string name)
        => (_extensionMethodsByName ??= new()).GetOrAdd(name, n =>
        {
            var list = new System.Collections.Generic.List<System.Reflection.MethodInfo>();
            var extAttr = typeof(System.Runtime.CompilerServices.ExtensionAttribute);
            foreach (var asm in AppDomain.CurrentDomain.GetAssemblies())
            {
                Type[] types;
                try { types = asm.GetTypes(); }
                catch { continue; } // ReflectionTypeLoadException etc.; skip assembly
                foreach (var t in types)
                {
                    // Extension methods live in static classes (sealed + abstract).
                    if (!t.IsClass || !t.IsSealed || !t.IsAbstract) continue;
                    if (!t.IsDefined(extAttr, false)) continue;
                    foreach (var m in t.GetMethods(System.Reflection.BindingFlags.Public | System.Reflection.BindingFlags.Static))
                        if (m.Name == n && m.IsDefined(extAttr, false))
                            list.Add(m);
                }
            }
            return list.ToArray();
        });

    /// <summary>The element type T if T2 is (or implements) IEnumerable&lt;T&gt;,
    /// or the array element type; else null. Used to infer a single generic type
    /// argument of a LINQ-style extension method from the receiver.</summary>
    private static Type? EnumerableElementType(Type t)
    {
        if (t.IsArray) return t.GetElementType();
        if (t.IsGenericType && t.GetGenericTypeDefinition() == typeof(System.Collections.Generic.IEnumerable<>))
            return t.GetGenericArguments()[0];
        foreach (var i in t.GetInterfaces())
            if (i.IsGenericType && i.GetGenericTypeDefinition() == typeof(System.Collections.Generic.IEnumerable<>))
                return i.GetGenericArguments()[0];
        return null;
    }

    /// <summary>Try to invoke METHODNAME as an extension method on TARGET (receiver).
    /// Handles non-generic extension methods and single-type-parameter generic ones
    /// whose type argument can be inferred from the receiver's IEnumerable&lt;T&gt;
    /// (covers Enumerable.Where etc.). Binding mismatches are skipped; an exception
    /// thrown by the resolved method propagates as TargetInvocationException.</summary>
    /// <summary>Type arguments for a generic extension method called on RECVTYPE, or null
    /// when it cannot be called at all. The type parameter the receiver parameter exposes
    /// (the TSource of <c>IEnumerable&lt;TSource&gt;</c>, or T itself for <c>this T x</c>) is
    /// inferred from the receiver; every other type parameter defaults to System.Object.
    /// A Lisp closure carries no return type, so TResult of Select&lt;TSource,TResult&gt; is not
    /// inferable: object keeps such methods callable, and values come back to Lisp
    /// unwrapped anyway. Callers who need a specific instantiation use
    /// dotnet:static-generic.</summary>
    /// <summary>True for a type parameter declared by a METHOD (the T of
    /// <c>Select&lt;T,R&gt;</c>), as opposed to one declared by a type. Spelled out rather
    /// than using Type.IsGenericMethodParameter, which netstandard2.0, the target the
    /// emit-free runtime builds against, does not have.</summary>
    private static bool IsMethodTypeParameter(Type t)
        => t.IsGenericParameter && t.DeclaringMethod != null;

    private static Type[]? InferExtensionTypeArgs(System.Reflection.MethodInfo m, Type recvType,
        LispObject[]? lispArgs = null)
        => InferTypeArgsFromCall(m, recvType, lispArgs ?? Array.Empty<LispObject>(),
                                 defaultOpenToObject: true);

    /// <summary>Type arguments inferred from the receiver, collections and lambdas.</summary>
    private static Type[]? InferTypeArgsFromCall(System.Reflection.MethodInfo m, Type? recvType,
        LispObject[] lispArgs, bool defaultOpenToObject)
    {
        var gps = m.GetGenericArguments();
        var typeArgs = new Type[gps.Length];
        var bound = new bool[gps.Length];
        var ps = m.GetParameters();
        int offset = 0;
        if (recvType != null)
        {
            offset = 1;
            var recvParam = ps[0].ParameterType;
            if (IsMethodTypeParameter(recvParam))
            {
                typeArgs[recvParam.GenericParameterPosition] = recvType;
                bound[recvParam.GenericParameterPosition] = true;
            }
            else if (recvParam.IsGenericType)
            {
                var ra = recvParam.GetGenericArguments();
                if (ra.Length != 1 || !IsMethodTypeParameter(ra[0])) return null;
                var elem = EnumerableElementType(recvType);
                if (elem == null) return null;
                typeArgs[ra[0].GenericParameterPosition] = elem;
                bound[ra[0].GenericParameterPosition] = true;
            }
        }

        // Collections first: they pin TFirst/TSecond for the lambdas after them.
        for (int i = 0; i < lispArgs.Length && offset + i < ps.Length; i++)
            if (lispArgs[i] is not LispFunction)
                InferTypeArgFromValue(ps[offset + i].ParameterType, lispArgs[i], typeArgs, bound,
                                      scalarTypes: false);

        // An explicit delegate pins what its own signature already says.
        for (int i = 0; i < lispArgs.Length && offset + i < ps.Length; i++)
            if (lispArgs[i] is LispFunction fn)
                InferTypeArgFromLambda(ps[offset + i].ParameterType, fn, typeArgs, bound);
            else if (lispArgs[i] is LispDotNetObject dno && dno.Value is Delegate d)
                UnifyTypeParams(ps[offset + i].ParameterType, d.GetType(), typeArgs, bound);

        var delegateResult = new bool[gps.Length];
        if (!defaultOpenToObject) MarkDelegateResultParams(ps, delegateResult, offset);
        for (int i = 0; i < typeArgs.Length; i++)
            if (!bound[i])
            {
                if (!defaultOpenToObject && !delegateResult[i]) return null;
                typeArgs[i] = typeof(object);
            }
        return typeArgs;
    }

    private static void MarkDelegateResultParams(System.Reflection.ParameterInfo[] ps,
        bool[] marked, int offset)
    {
        for (int i = offset; i < ps.Length; i++)
        {
            if (!typeof(Delegate).IsAssignableFrom(ps[i].ParameterType)) continue;
            var invoke = ps[i].ParameterType.GetMethod("Invoke");
            if (invoke != null) MarkTypeParameters(invoke.ReturnType, marked);
        }
    }

    private static void MarkTypeParameters(Type t, bool[] marked)
    {
        if (IsMethodTypeParameter(t)) { marked[t.GenericParameterPosition] = true; return; }
        if (t.IsByRef || t.IsArray) { MarkTypeParameters(t.GetElementType()!, marked); return; }
        if (!t.IsGenericType) return;
        foreach (var a in t.GetGenericArguments()) MarkTypeParameters(a, marked);
    }

    private static void InferTypeArgFromValue(Type declared, LispObject arg,
        Type[] typeArgs, bool[] bound, bool scalarTypes)
    {
        if (IsMethodTypeParameter(declared))
        {
            var natural = scalarTypes ? NaturalDotNetType(arg) : NaturalValueType(arg);
            if (natural != null) UnifyTypeParams(declared, natural, typeArgs, bound);
            return;
        }
        if (declared.IsGenericType
            && declared.GetGenericTypeDefinition() == typeof(System.Collections.Generic.IEnumerable<>))
        {
            var elem = SequenceElementType(arg);
            if (elem != null)
                UnifyTypeParams(declared.GetGenericArguments()[0], elem, typeArgs, bound);
            return;
        }
        var actual = scalarTypes ? NaturalDotNetType(arg) : NaturalValueType(arg);
        if (actual != null) UnifyTypeParams(declared, actual, typeArgs, bound);
    }

    private static Type? NaturalValueType(LispObject arg) => arg switch
    {
        LispDotNetObject d => d.Type,
        LispString => typeof(string),
        Fixnum fx when fx.Value >= int.MinValue && fx.Value <= int.MaxValue => typeof(int),
        LispVector vec when VectorStorageArray(vec) is { } storage => storage.GetType(),
        _ => null,
    };

    /// <summary>The element type a collection value names.</summary>
    private static Type? SequenceElementType(LispObject arg)
    {
        if (arg is LispDotNetObject dno && dno.Value != null)
            return EnumerableElementType(dno.Type);
        if (arg is LispString) return typeof(char);
        if (TryLispSequenceItems(arg, out var items) && items.Count > 0)
            return NaturalDotNetType(items[0]);
        return null;
    }

    private static Type? NaturalDotNetType(LispObject arg) => arg switch
    {
        LispDotNetObject d => d.Type,
        Fixnum fx => fx.Value >= int.MinValue && fx.Value <= int.MaxValue
            ? typeof(int) : typeof(long),
        DoubleFloat => typeof(double),
        SingleFloat => typeof(float),
        LispString => typeof(string),
        LispChar => typeof(char),
        T => typeof(bool),
        LispVector v when v.IsCharVector => typeof(string),
        _ => null,
    };

    /// <summary>Bind an open delegate result type from the first value the lambda returns.</summary>
    private static void InferTypeArgFromLambda(Type declared, LispFunction fn,
        Type[] typeArgs, bool[] bound)
    {
        if (!typeof(Delegate).IsAssignableFrom(declared)) return;
        var invoke = declared.GetMethod("Invoke");
        if (invoke == null) return;
        if (!ContainsUnboundTypeParameter(invoke.ReturnType, bound)) return;
        var ps = invoke.GetParameters();
        if (fn.Arity >= 0 && fn.Arity != ps.Length) return;
        var callArgs = new LispObject[ps.Length];
        for (int i = 0; i < ps.Length; i++)
            callArgs[i] = DotNetToLisp(
                DefaultDotNetValue(SubstituteTypeParameters(ps[i].ParameterType, typeArgs, bound)));
        LispObject result;
        try { result = fn.Invoke(callArgs); }
        catch (Exception) { return; }
        InferTypeArgFromValue(invoke.ReturnType, result, typeArgs, bound, scalarTypes: true);
    }

    private static bool ContainsUnboundTypeParameter(Type t, bool[] bound)
    {
        if (IsMethodTypeParameter(t)) return !bound[t.GenericParameterPosition];
        if (t.IsByRef || t.IsArray)
            return ContainsUnboundTypeParameter(t.GetElementType()!, bound);
        if (!t.IsGenericType) return false;
        foreach (var a in t.GetGenericArguments())
            if (ContainsUnboundTypeParameter(a, bound)) return true;
        return false;
    }

    private static Type SubstituteTypeParameters(Type t, Type[] typeArgs, bool[] bound)
    {
        if (IsMethodTypeParameter(t))
            return bound[t.GenericParameterPosition] ? typeArgs[t.GenericParameterPosition] : typeof(object);
        if (t.IsByRef) return SubstituteTypeParameters(t.GetElementType()!, typeArgs, bound).MakeByRefType();
        if (t.IsArray) return SubstituteTypeParameters(t.GetElementType()!, typeArgs, bound).MakeArrayType();
        if (!t.IsGenericType) return t;
        var ga = t.GetGenericArguments();
        var mapped = new Type[ga.Length];
        for (int i = 0; i < ga.Length; i++)
            mapped[i] = SubstituteTypeParameters(ga[i], typeArgs, bound);
        return t.GetGenericTypeDefinition().MakeGenericType(mapped);
    }

    private static object? DefaultDotNetValue(Type t)
    {
        if (t == typeof(string)) return "";
        if (t.IsValueType) return Activator.CreateInstance(t);
        if (t.IsArray) return Array.CreateInstance(t.GetElementType()!, 0);
        if (t.IsGenericType
            && t.GetGenericTypeDefinition() == typeof(System.Collections.Generic.IEnumerable<>))
            return Activator.CreateInstance(
                typeof(System.Collections.Generic.List<>).MakeGenericType(t.GetGenericArguments()[0]));
        return null;
    }

    /// <summary>Bind method type parameters appearing in DECLARED to the matching
    /// pieces of ACTUAL (e.g. declared Func&lt;TSource,TResult&gt; against actual
    /// Func&lt;int,string&gt; binds TSource=int, TResult=string). Already-bound
    /// parameters are left alone, so the receiver's inference wins.</summary>
    private static void UnifyTypeParams(Type declared, Type actual, Type[] typeArgs, bool[] bound)
    {
        if (declared.IsByRef) declared = declared.GetElementType()!;
        if (actual.IsByRef) actual = actual.GetElementType()!;
        if (IsMethodTypeParameter(declared))
        {
            int pos = declared.GenericParameterPosition;
            if (!bound[pos]) { typeArgs[pos] = actual; bound[pos] = true; }
            return;
        }
        if (declared.IsArray && actual.IsArray)
        {
            UnifyTypeParams(declared.GetElementType()!, actual.GetElementType()!, typeArgs, bound);
            return;
        }
        if (!declared.IsGenericType) return;
        if (declared.GetGenericTypeDefinition() == typeof(System.Collections.Generic.IEnumerable<>))
        {
            if (EnumerableElementType(actual) is { } elem)
                UnifyTypeParams(declared.GetGenericArguments()[0], elem, typeArgs, bound);
            return;
        }
        if (!actual.IsGenericType) return;
        if (declared.GetGenericTypeDefinition() != actual.GetGenericTypeDefinition()) return;
        var da = declared.GetGenericArguments();
        var aa = actual.GetGenericArguments();
        if (da.Length != aa.Length) return;
        for (int i = 0; i < da.Length; i++) UnifyTypeParams(da[i], aa[i], typeArgs, bound);
    }

    /// <summary>True when every Lisp function passed for a delegate parameter has an arity
    /// the delegate can call. Unknown arity (-1, e.g. a closure with &amp;rest) matches
    /// anything; non-delegate parameters are not considered.</summary>
    /// <summary>A value-type array (int[]) passed to a static method whose only overload for it
    /// is generic over IEnumerable&lt;T&gt;: String.Join(",", int[]) has Join(string, params
    /// object[]), which InvokeMember picks by taking the whole array as ONE object ("System.Int32[]"),
    /// and Join&lt;T&gt;(string, IEnumerable&lt;T&gt;), which it cannot instantiate. Calls the generic one.</summary>
    private static bool TryInvokeGenericEnumerableOverload(Type type, string name, object?[] callArgs, out object? result)
    {
        result = null;
        Type? elem = null;
        int arrayAt = -1;
        for (int i = 0; i < callArgs.Length; i++)
            if (callArgs[i] is Array a && a.GetType().GetElementType() is { IsValueType: true } et && a.Rank == 1)
            { elem = et; arrayAt = i; break; }
        if (elem == null) return false;
        // The method an earlier call with this type, name, argument count, array position and element type chose.
        var heldKey = (type, name, callArgs.Length, arrayAt, elem);
        if (TryHeldGenericEnumerable(heldKey, callArgs, out result)) return true;
        foreach (var m in type.GetMethods(System.Reflection.BindingFlags.Public | System.Reflection.BindingFlags.Static))
        {
            if (m.Name != name || !m.IsGenericMethodDefinition || m.GetGenericArguments().Length != 1) continue;
            var ps = m.GetParameters();
            if (ps.Length != callArgs.Length) continue;
            var pt = ps[arrayAt].ParameterType;
            if (!(pt.IsGenericType && pt.GetGenericTypeDefinition() == typeof(IEnumerable<>)
                  && pt.GetGenericArguments()[0].IsGenericParameter)) continue;
            System.Reflection.MethodInfo concrete;
            try { concrete = m.MakeGenericMethod(elem); } catch { continue; }
            var cps = concrete.GetParameters();
            var full = new object?[cps.Length];
            bool ok = true;
            for (int i = 0; i < cps.Length && ok; i++)
            {
                if (callArgs[i] == null) { full[i] = null; continue; }
                if (cps[i].ParameterType.IsInstanceOfType(callArgs[i])) full[i] = callArgs[i];
                else ok = false;
            }
            if (!ok) continue;
            _genericEnumerableCache[heldKey] = concrete;
            result = concrete.Invoke(null, full);
            return true;
        }
        return false;
    }

    private static System.Collections.Concurrent.ConcurrentDictionary<(Type, string, int, int, Type), System.Reflection.MethodInfo>? _lz__genericEnumerableCache;
    private static System.Collections.Concurrent.ConcurrentDictionary<(Type, string, int, int, Type), System.Reflection.MethodInfo> _genericEnumerableCache => System.Threading.Volatile.Read(ref _lz__genericEnumerableCache) ?? System.Threading.Interlocked.CompareExchange(ref _lz__genericEnumerableCache, new(), null) ?? _lz__genericEnumerableCache!;

    private static bool TryHeldGenericEnumerable((Type, string, int, int, Type) heldKey, object?[] callArgs, out object? result)
    {
        result = null;
        if (!_genericEnumerableCache.TryGetValue(heldKey, out var held)) return false;
        var hps = CachedParameters(held);
        var hfull = new object?[hps.Length];
        for (int i = 0; i < hps.Length; i++)
        {
            if (callArgs[i] == null) { hfull[i] = null; continue; }
            if (hps[i].ParameterType.IsInstanceOfType(callArgs[i])) hfull[i] = callArgs[i];
            else return false;
        }
        GenericEnumerableHits++;
        result = held.Invoke(null, hfull);
        return true;
    }

    /// <summary>(dotnet:static "System.Linq.Enumerable" "Count" int-array) and the like, ahead of the general static path:
    /// a value-type array whose generic-over-IEnumerable method an earlier call closed.</summary>
    private static bool TryGenericEnumerableFast(LispObject[] args, out LispObject result)
    {
        result = null!;
        int n = args.Length - 2;
        if (_genericEnumerableCache.IsEmpty || n < 1 || n > 4 || args[0].GetType() != typeof(LispString) || !(args[1] is LispString || args[1] is Symbol))
            return false;
        var callArgs = new object?[n];
        Type? elem = null; int arrayAt = -1;
        for (int i = 0; i < n; i++)
        {
            var a = args[i + 2];
            if (!IsPlainFastArg(a)) return false;
            var o = FastArgToDotNet(a);
            if (o is null) return false;
            callArgs[i] = o;
            if (arrayAt < 0 && o is Array arr && arr.Rank == 1 && arr.GetType().GetElementType() is { IsValueType: true } et)
            { elem = et; arrayAt = i; }
        }
        if (elem == null) return false;
        var type = ResolveDotNetType(NameArg(args[0]));
        if (!TryHeldGenericEnumerable((type, NameArg(args[1]), n, arrayAt, elem), callArgs, out var value)) return false;
        result = MultipleValues.Primary(DotNetToLisp(value));
        return true;
    }

    /// <summary>How many calls of a generic method over IEnumerable&lt;T&gt; with a value-type array (Enumerable.Count(int[]))
    /// took the closed method an earlier call had made (read by tests).</summary>
    internal static long GenericEnumerableHits;

    /// <summary>True when TYPE has public instance methods NAME taking this many arguments, and
    /// none of them has a delegate parameter whose arity matches the Lisp function passed for
    /// it. The iterator classes behind LINQ's Range / Select carry a Where(Func&lt;T,bool&gt;) of
    /// their own, which would take a two-argument Lisp lambda meant for the indexed
    /// Enumerable.Where(Func&lt;T,int,bool&gt;) and fail at call time.</summary>
    private static bool InstanceDelegateArityMismatch(Type type, string name, LispObject[] lispArgs)
    {
        if (!lispArgs.Any(a => a is LispFunction f && f.Arity >= 0)) return false;
        bool any = false;
        foreach (var m in type.GetMethods(System.Reflection.BindingFlags.Public | System.Reflection.BindingFlags.Instance))
        {
            if (m.Name != name) continue;
            var ps = m.GetParameters();
            if (ps.Length != lispArgs.Length) continue;
            any = true;
            bool fits = true;
            for (int i = 0; i < ps.Length && fits; i++)
            {
                if (lispArgs[i] is not LispFunction fn || fn.Arity < 0) continue;
                if (!typeof(Delegate).IsAssignableFrom(ps[i].ParameterType)) continue;
                var invoke = ps[i].ParameterType.GetMethod("Invoke");
                if (invoke != null && invoke.GetParameters().Length != fn.Arity) fits = false;
            }
            if (fits) return false;
        }
        return any;
    }

    private static bool DelegateArgArityFits(System.Reflection.ParameterInfo[] ps, LispObject[] lispArgs)
    {
        for (int i = 0; i < lispArgs.Length; i++)
        {
            if (lispArgs[i] is not LispFunction fn || fn.Arity < 0) continue;
            var pt = ps[i + 1].ParameterType;
            if (!typeof(Delegate).IsAssignableFrom(pt)) continue;
            var invoke = pt.GetMethod("Invoke");
            if (invoke != null && invoke.GetParameters().Length != fn.Arity) return false;
        }
        return true;
    }

    /// <summary>
    /// A member the runtime type implements explicitly, e.g. List&lt;T&gt;'s
    /// ICollection&lt;T&gt;.IsReadOnly or IFeatureCollection's indexer. An explicit
    /// implementation is private on the concrete type, so InvokeMember never sees
    /// it; reflection through the interface dispatches to it correctly.
    ///
    /// HINT is the type a dotnet:cast asked for: given one, only that interface is
    /// considered, which is how a caller picks between interfaces declaring the
    /// same name. Given none, every implemented interface declaring the name is a
    /// candidate, and candidates reaching different implementations are reported
    /// rather than guessed between -- List&lt;T&gt;.IsReadOnly comes from both
    /// ICollection&lt;T&gt; and IList, which are separate implementations free to
    /// disagree.
    /// </summary>
    private static bool TryInvokeInterfaceMember(Type type, Type? hint, string memberName,
        object? target, object?[] callArgs, System.Reflection.BindingFlags flags, out object? result)
    {
        result = null;
        if (target == null) return false;

        bool cast = hint != null && hint.IsInterface && hint.IsInstanceOfType(target);
        // A cast names one interface: that one answers if it declares the member. Only
        // when it does not do the interfaces it inherits come into play -- an inherited
        // member (IHeaderDictionary's Keys comes from IDictionary<,>) still has to be
        // reachable, but a member both declare (Item) must not read as ambiguous when
        // the caller already said which interface they meant. Without a hint,
        // GetInterfaces returns the whole set at once.
        var candidates = new List<Type>();
        foreach (var pool in cast
                     ? new[] { new[] { hint! }, hint!.GetInterfaces() }
                     : new[] { type.GetInterfaces() })
        {
            foreach (var iface in pool)
                if (iface.GetMember(memberName,
                        System.Reflection.MemberTypes.Method | System.Reflection.MemberTypes.Property,
                        System.Reflection.BindingFlags.Public
                        | System.Reflection.BindingFlags.Instance).Length > 0)
                    candidates.Add(iface);
            if (candidates.Count > 0) break;
        }
        if (candidates.Count == 0) return false;

        // An interface that re-declares a member of one it inherits hides it, as C# resolves
        // a call made through the derived interface: IHeaderDictionary.Item over
        // IDictionary<string, StringValues>.Item.
        if (candidates.Count > 1)
            candidates.RemoveAll(c => candidates.Any(d => d != c && c.IsAssignableFrom(d)));

        if (candidates.Count > 1)
        {
            var impls = new HashSet<System.Reflection.MethodInfo>();
            foreach (var iface in candidates)
            {
                var impl = InterfaceImplTarget(type, iface, memberName);
                if (impl != null) impls.Add(impl);
            }
            // A public method of that name that did not take the arguments is the answer: the arguments do
            // not fit it, and the caller is told which overloads there are, not that two interfaces disagree.
            if (impls.Count > 1 && type.GetMethods(System.Reflection.BindingFlags.Public | System.Reflection.BindingFlags.Instance)
                    .Any(m => m.Name == memberName && m.GetParameters().Length == callArgs.Length))
                return false;
            if (impls.Count > 1)
                throw new LispErrorException(new LispError(
                    $"DOTNET:INVOKE: {type.Name} implements {memberName} separately for "
                    + string.Join(" and ", candidates.Select(c => c.Name))
                    + "; name the one you mean with dotnet:cast"
                    // No public overload took these arguments either: say so, since a wrong
                    // argument (a value out of range, the wrong type) reads as this ambiguity.
                    + $" (no public {memberName} overload of {type.Name} accepts "
                    + $"({string.Join(", ", callArgs.Select(x => x == null ? "null" : x.GetType().Name))}) as given)"));
        }

        result = candidates[0].InvokeMember(memberName, flags, null, target, callArgs);
        return true;
    }

    /// <summary>The generic method definition for NAME on an interface TYPE implements,
    /// for when the concrete type does not expose it because the implementation is
    /// explicit. Same rule as TryInvokeInterfaceMember: a dotnet:cast hint narrows the
    /// search to one interface, and two interfaces reaching different implementations
    /// are reported rather than chosen between.</summary>
    private static System.Reflection.MethodInfo? FindInterfaceGenericMethod(
        Type type, Type? hint, object target, string name, int typeArgCount, int paramCount)
    {
        var pool = hint != null && hint.IsInterface && hint.IsInstanceOfType(target)
            ? new[] { hint }
            : type.GetInterfaces();
        var found = new List<(Type Iface, System.Reflection.MethodInfo Method)>();
        foreach (var iface in pool)
        {
            var m = iface.GetMethods(System.Reflection.BindingFlags.Public
                                     | System.Reflection.BindingFlags.Instance)
                .FirstOrDefault(x => x.Name == name
                                  && x.IsGenericMethodDefinition
                                  && x.GetGenericArguments().Length == typeArgCount
                                  && x.GetParameters().Length == paramCount);
            if (m != null) found.Add((iface, m));
        }
        if (found.Count == 0) return null;
        if (found.Count > 1)
        {
            var impls = new HashSet<System.Reflection.MethodInfo>();
            foreach (var (iface, m) in found)
            {
                try
                {
                    var map = type.GetInterfaceMap(iface);
                    for (int i = 0; i < map.InterfaceMethods.Length; i++)
                        if (map.InterfaceMethods[i] == m) { impls.Add(map.TargetMethods[i]); break; }
                }
                catch (ArgumentException) { }
            }
            if (impls.Count > 1)
                throw new LispErrorException(new LispError(
                    $"DOTNET:INVOKE-GENERIC: {type.Name} implements {name} separately for "
                    + string.Join(" and ", found.Select(f => f.Iface.Name))
                    + "; name the one you mean with dotnet:cast"));
        }
        return found[0].Method;
    }

    /// <summary>The method on TYPE that satisfies IFACE's MEMBERNAME, or null when
    /// the map does not name it. Used only to tell two candidate interfaces apart.</summary>
    private static System.Reflection.MethodInfo? InterfaceImplTarget(Type type, Type iface, string memberName)
    {
        var property = iface.GetProperty(memberName);
        var probe = property != null
            ? (property.GetGetMethod() ?? property.GetSetMethod())
            : iface.GetMethods().FirstOrDefault(m => m.Name == memberName);
        if (probe == null) return null;
        try
        {
            var map = type.GetInterfaceMap(iface);
            for (int i = 0; i < map.InterfaceMethods.Length; i++)
                if (map.InterfaceMethods[i] == probe) return map.TargetMethods[i];
        }
        catch (ArgumentException) { }   // not an interface this type implements directly
        return null;
    }

    /// <summary>The type named for Cast/OfType, whose receiver supplies no type argument.</summary>
    private static Type? ExplicitExtensionTypeArgument(System.Reflection.MethodInfo m, LispObject arg)
    {
        if (!m.IsGenericMethodDefinition || m.GetGenericArguments().Length != 1) return null;
        var recvParam = m.GetParameters()[0].ParameterType;
        if (recvParam.ContainsGenericParameters) return null;
        if (arg is LispDotNetObject dno && dno.Value is Type t) return t;
        string? name = arg switch
        {
            LispString s => s.Value,
            Symbol sym => sym.Name,
            _ => null,
        };
        if (name == null) return null;
        try { return ResolveDotNetType(name); }
        catch (Exception) { return null; }
    }

    /// <summary>The extension method an earlier call closed over (Select&lt;int,int&gt; for an int[] and one Lisp function),
    /// with the arguments it was called with: the delegate made from the function is reused, and the type
    /// arguments that were inferred (by calling the function once) are not inferred again.</summary>
    private sealed class ClosedExtension
    {
        internal System.Reflection.MethodInfo Concrete = null!;
        internal object?[] Template = null!;
        // The generic definition, when a type argument comes from what the function returns: each call
        // infers it again and takes the closed method only when it comes out the same.
        internal System.Reflection.MethodInfo? Infer;
    }

    /// <summary>True when M, an extension method taking the receiver and one function, has a type argument
    /// that only the function's result gives: TResult of Select, TKey of GroupBy.</summary>
    private static bool TypeArgFromResult(System.Reflection.MethodInfo m)
    {
        if (!m.IsGenericMethodDefinition) return false;
        var ps = m.GetParameters();
        if (ps.Length < 2 || ps[1].ParameterType.GetMethod("Invoke") is not { } invoke) return false;
        int count = m.GetGenericArguments().Length;
        var fromResult = new bool[count];
        var fromReceiver = new bool[count];
        MarkTypeParameters(invoke.ReturnType, fromResult);
        MarkTypeParameters(ps[0].ParameterType, fromReceiver);
        for (int i = 0; i < count; i++)
            if (fromResult[i] && !fromReceiver[i]) return true;
        return false;
    }

    /// <summary>False when a receiver of RECEIVER's type can never be passed as PARAMETER, an extension
    /// method's first parameter, whatever its type arguments.</summary>
    private static bool ReceiverMayFit(Type parameter, Type receiver)
    {
        if (parameter.IsGenericParameter) return true;
        if (!parameter.ContainsGenericParameters) return parameter.IsAssignableFrom(receiver);
        if (parameter.IsArray) return receiver.IsArray;
        if (!parameter.IsGenericType) return true;
        var definition = parameter.GetGenericTypeDefinition();
        for (var t = receiver; t != null; t = t.BaseType)
            if (t.IsGenericType && t.GetGenericTypeDefinition() == definition) return true;
        return receiver.GetInterfaces().Any(i => i.IsGenericType && i.GetGenericTypeDefinition() == definition);
    }

    /// <summary>True when a method the search tries before CHOSEN could be the one for a function returning
    /// something else, so the choice cannot be kept. One tried after it is reached only when CHOSEN no longer
    /// fits, which the next call finds out by itself.</summary>
    private static bool OtherMethodTakesTypeFromResult(Type recvType, string name,
        System.Reflection.MethodInfo chosen, LispObject[] lispArgs)
    {
        foreach (var m in ExtensionMethodsNamed(name))
        {
            if (m.MetadataToken == chosen.MetadataToken && m.Module == chosen.Module)
            {
                if (chosen.GetParameters().Length == 2) break;
                continue;   // chosen with optional arguments filled in: every exact one came first
            }
            var ps = m.GetParameters();
            if (ps.Length < 2 || !ps.Skip(2).All(p => p.IsOptional)) continue;
            if (TypeArgFromResult(m) && ReceiverMayFit(ps[0].ParameterType, recvType) && DelegateArgArityFits(ps, lispArgs))
                return true;
        }
        return false;
    }

    private static readonly System.Runtime.CompilerServices.ConditionalWeakTable<LispFunction,
        System.Collections.Concurrent.ConcurrentDictionary<(Type, string), ClosedExtension>> _closedExtensions = new();

    private static System.Collections.Concurrent.ConcurrentDictionary<(Type, string), ClosedExtension>? _lz__closedExtensionsNoArgs;
    private static System.Collections.Concurrent.ConcurrentDictionary<(Type, string), ClosedExtension> _closedExtensionsNoArgs => System.Threading.Volatile.Read(ref _lz__closedExtensionsNoArgs) ?? System.Threading.Interlocked.CompareExchange(ref _lz__closedExtensionsNoArgs, new(), null) ?? _lz__closedExtensionsNoArgs!;

    /// <summary>How many calls of an extension method took the closed method and delegate an earlier call with the same
    /// receiver type and Lisp function had made (read by tests).</summary>
    internal static long ClosedExtensionHits;

    /// <summary>(dotnet:invoke receiver "Select" function): the receiver type, the name and the function object the call
    /// was made with name the closed method and the delegate directly.</summary>
    private static bool TryClosedExtension(LispObject[] args, out LispObject result)
    {
        result = null!;
        if (!(args[1] is LispString || args[1] is Symbol)) return false;
        ClosedExtension? closed;
        object? target;
        if (args.Length == 2)
        {
            if (_closedExtensionsNoArgs.IsEmpty) return false;
            target = FastReceiver(args[0]);
            if (target is null || !_closedExtensionsNoArgs.TryGetValue((target.GetType(), NameArg(args[1])), out closed)) return false;
        }
        else
        {
            if (args[2] is not LispFunction fn) return false;
            if (!_closedExtensions.TryGetValue(fn, out var table)) return false;
            target = FastReceiver(args[0]);
            if (target is null) return false;
            if (!table.TryGetValue((target.GetType(), NameArg(args[1])), out closed)) return false;
            if (closed.Infer is { } open
                && !(InferExtensionTypeArgs(open, target.GetType(), new LispObject[] { fn }) is { } now
                     && SameTypes(now, closed.Concrete.GetGenericArguments())))
                return false;
        }
        var callArgs = (object?[])closed.Template.Clone();
        callArgs[0] = target;
        ClosedExtensionHits++;
        object? value;
        try { value = closed.Concrete.Invoke(null, DoNotWrapExceptions, null, callArgs, null); }
        catch (Exception e) when (!IsLispOriginatedException(e))
        {
            throw DotNetInvokeError($"DOTNET:INVOKE {target.GetType().Name}.{NameArg(args[1])}", e, e);
        }
        result = closed.Concrete.ReturnType == typeof(void)
            ? MultipleValues.Values0()
            : MultipleValues.Primary(DotNetToLisp(value));
        return true;
    }

    private static bool TryInvokeExtensionMethod(Type recvType, string methodName, object? target,
        LispObject[] lispArgs, out object? result, Type? onlyFrom = null)
    {
        // What the search chose comes back in locals: the call it makes may run a Lisp function that
        // makes an extension call of its own.
        bool ok = TryInvokeExtensionMethodSearch(recvType, methodName, target, lispArgs, out result, onlyFrom,
            out var chosen, out var chosenArgs);
        if (ok && onlyFrom == null && lispArgs.Length == 0 && chosen is { } concrete0 && chosenArgs is { } used0
            && !concrete0.ReturnType.IsByRef)
        {
            var template0 = (object?[])used0.Clone();
            template0[0] = null;
            _closedExtensionsNoArgs[(recvType, methodName)] = new ClosedExtension { Concrete = concrete0, Template = template0 };
        }
        if (ok && onlyFrom == null && lispArgs.Length == 1 && lispArgs[0] is LispFunction fn
            && chosen is { } concrete && chosenArgs is { } used && !concrete.ReturnType.IsByRef)
        {
            var open = concrete.IsGenericMethod ? concrete.GetGenericMethodDefinition() : concrete;
            if (!OtherMethodTakesTypeFromResult(recvType, methodName, open, lispArgs))
            {
                var template = (object?[])used.Clone();
                template[0] = null;
                _closedExtensions.GetOrCreateValue(fn)[(recvType, methodName)] = new ClosedExtension
                    { Concrete = concrete, Template = template, Infer = TypeArgFromResult(open) ? open : null };
            }
            else if (_closedExtensions.TryGetValue(fn, out var table))
                table.TryRemove((recvType, methodName), out _);
        }
        return ok;
    }

    private static bool TryInvokeExtensionMethodSearch(Type recvType, string methodName, object? target,
        LispObject[] lispArgs, out object? result, Type? onlyFrom,
        out System.Reflection.MethodInfo? chosen, out object?[]? chosenArgs)
    {
        result = null;
        chosen = null; chosenArgs = null;
        // Two passes over the candidates: an overload whose arity matches exactly
        // is taken before one that needs its optional parameters filled in, so
        // relaxing the arity test cannot change which overload an existing call
        // resolves to. Extension methods carry optional parameters all over the
        // BCL and ASP.NET Core -- HttpResponse.WriteAsync(text, CancellationToken
        // = default) is the shape -- and an exact-arity-only test reported those
        // as "method not found". Ordinary methods (TryInvokeWithOptionalDefaults)
        // and constructors already fill defaults.
        for (int pass = 0; pass < 2; pass++)
        foreach (var m in ExtensionMethodsNamed(methodName))
        {
            if (onlyFrom != null && m.DeclaringType != onlyFrom) continue;
            var ps = m.GetParameters();
            var effectiveArgs = lispArgs;
            Type[]? explicitTypeArgs = null;
            if (lispArgs.Length > 0 && ps.Length == lispArgs.Length
                && ExplicitExtensionTypeArgument(m, lispArgs[0]) is { } named)
            {
                explicitTypeArgs = new[] { named };
                effectiveArgs = lispArgs.Skip(1).ToArray();
            }
            if (pass == 0)
            {
                if (ps.Length != effectiveArgs.Length + 1) continue; // +1 for the receiver
            }
            else
            {
                if (ps.Length <= effectiveArgs.Length + 1) continue;
                bool tailOptional = true;
                for (int i = effectiveArgs.Length + 1; i < ps.Length; i++)
                    if (!ps[i].IsOptional) { tailOptional = false; break; }
                if (!tailOptional) continue;
            }
            var concrete = m;
            if (m.IsGenericMethodDefinition)
            {
                var typeArgs = explicitTypeArgs
                    ?? InferExtensionTypeArgs(m, recvType, effectiveArgs);
                if (typeArgs == null) continue;
                try { concrete = m.MakeGenericMethod(typeArgs); }
                catch { continue; }   // constraints (e.g. where T : struct) rule this one out
                ps = concrete.GetParameters();
            }
            if (!ps[0].ParameterType.IsAssignableFrom(recvType)) continue;
            // With a Lisp function for a delegate parameter, pick the overload whose
            // delegate arity matches. Enumerable.Select/Where each have a plain and an
            // indexed overload with identical arity, so without this the first one
            // reflection happens to return wins and a 1-argument Lisp lambda ends up
            // behind a Func<T,int,R>.
            if (!DelegateArgArityFits(ps, effectiveArgs)) continue;
            var callArgs = new object?[ps.Length];
            callArgs[0] = target;
            bool ok = true;
            LispErrorException.QuietDepth++;
            try
            {
                for (int i = 0; i < effectiveArgs.Length; i++)
                    callArgs[i + 1] = LispToDotNet(effectiveArgs[i], ps[i + 1].ParameterType);
            }
            catch { ok = false; }
            finally { LispErrorException.QuietDepth--; }
            if (!ok) continue;
            for (int i = effectiveArgs.Length + 1; i < ps.Length; i++)
                callArgs[i] = ps[i].HasDefaultValue ? ps[i].DefaultValue : Type.Missing;
            chosen = concrete; chosenArgs = callArgs;
            try { result = concrete.Invoke(null, callArgs); } // method's own throw -> TargetInvocationException
            catch (NotSupportedException)
            {
                // Reflection cannot call a method that returns a Span.
                throw RefStructReturnError("INVOKE", concrete.DeclaringType ?? recvType, methodName, concrete.ReturnType)
                      ?? (Exception)new NotSupportedException();
            }
            return true;
        }
        return false;
    }

    /// <summary>The error for a call reflection refused because the method returns a ref struct
    /// (Span, ReadOnlySpan): such a value cannot be boxed, so it cannot reach Lisp. Null when
    /// no method of that name returns one, so the caller keeps the original exception.</summary>
    private static LispErrorException? RefStructReturnError(string op, Type type, string name, Type? knownReturn = null)
    {
        foreach (var m in type.GetMethods())
        {
            if (m.Name != name) continue;
            var rt = knownReturn ?? m.ReturnType;
            if (!rt.IsValueType) continue;
            bool refLike = false;
            foreach (var ca in rt.CustomAttributes)
                if (ca.AttributeType.Name == "IsByRefLikeAttribute") { refLike = true; break; }
            if (!refLike) continue;
            string shown = rt.IsGenericType
                ? rt.Name.Substring(0, rt.Name.IndexOf('`')) + "<" + string.Join(",", rt.GetGenericArguments().Select(a => a.Name)) + ">"
                : rt.Name;
            return new LispErrorException(new LispError(
                $"DOTNET:{op} {type.Name}.{name} returns {shown}, a ref struct that cannot be held in a Lisp variable. " +
                "Pass the string or array to the method that takes the span instead."));
        }
        return null;
    }

    /// <summary>The CLR array a simple Lisp vector stores its elements in, or null
    /// when it has no storage a callee may use directly.</summary>
    private static Array? VectorStorageArray(LispObject arg)
    {
        if (arg is not LispVector v || v._dimensions != null || v._displacedTo != null) return null;
        if (v.HasFillPointer) return null;
        if (v._numData is { } num) return num.Length == v.Length ? num : null;
        if (v._bitData != null) return null;
        if (v._elements is { } elems && elems.Length == v.Length) return elems;
        return null;
    }

    private static bool IsGenericCacheArg(LispObject a)
        => a is Fixnum || a is DoubleFloat || a is SingleFloat || a is LispString || a is LispChar || a is T
           || (a is LispDotNetObject d && a is not LispDotNetBoxed && d.Value is not null);

    // (type, name, runtime argument types) -> the concrete generic method that dotnet:invoke / static
    // reached by inferring its type arguments. Filled only for calls whose arguments are all plain
    // (a number, string, character, T, wrapped .NET object), so the same key always means the same
    // inference. A call that reaches it has already failed every earlier route for those types.
    private static System.Collections.Concurrent.ConcurrentDictionary<InvokeKey, System.Reflection.MethodInfo>? _lz__genericInferredCache;
    private static System.Collections.Concurrent.ConcurrentDictionary<InvokeKey, System.Reflection.MethodInfo> _genericInferredCache => System.Threading.Volatile.Read(ref _lz__genericInferredCache) ?? System.Threading.Interlocked.CompareExchange(ref _lz__genericInferredCache, new(), null) ?? _lz__genericInferredCache!;

    // (type, name, type arguments, void, runtime argument types) -> the concrete method of a
    // dotnet:static-generic call.
    private static System.Collections.Concurrent.ConcurrentDictionary<InvokeKey, System.Reflection.MethodInfo>? _lz__staticGenericCache;
    private static System.Collections.Concurrent.ConcurrentDictionary<InvokeKey, System.Reflection.MethodInfo> _staticGenericCache => System.Threading.Volatile.Read(ref _lz__staticGenericCache) ?? System.Threading.Interlocked.CompareExchange(ref _lz__staticGenericCache, new(), null) ?? _lz__staticGenericCache!;

    private static Type[]? PlainArgTypes(LispObject[] lispArgs, int from, int extraLead = 0, Type[]? lead = null)
    {
        var types = new Type[lispArgs.Length - from + extraLead];
        for (int i = 0; i < extraLead; i++) types[i] = lead![i];
        for (int i = from; i < lispArgs.Length; i++)
        {
            if (!IsGenericCacheArg(lispArgs[i])) return null;
            var o = LispToDotNetGeneric(lispArgs[i]);
            if (o is null) return null;
            types[extraLead + i - from] = o.GetType();
        }
        return types;
    }

    /// <summary>True when another of METHODS differs from CHOSEN in a parameter that takes only some values
    /// of the argument's type (an enum, a narrow integer), so another value may mean another method and the
    /// choice cannot be kept by argument types.</summary>
    private static bool ValueCanPickAnother(IEnumerable<System.Reflection.MethodInfo> methods,
        System.Reflection.MethodInfo chosen, LispObject[] lispArgs)
    {
        var mine = chosen.GetParameters();
        foreach (var m in methods)
        {
            var ps = m.GetParameters();
            for (int i = 0; i < lispArgs.Length && i < ps.Length && i < mine.Length; i++)
            {
                var theirs = ps[i].ParameterType;
                var ours = mine[i].ParameterType;
                if (theirs == ours) continue;
                var sample = LispToDotNetGeneric(lispArgs[i]);
                bool integer = sample is int or long or short or byte or sbyte or ushort or uint or ulong;
                bool Restricted(Type parameter)
                {
                    var t = Nullable.GetUnderlyingType(parameter) ?? parameter;
                    if (t.IsEnum) return integer || sample is string;
                    return integer && (t == typeof(sbyte) || t == typeof(byte) || t == typeof(short) || t == typeof(ushort)
                        || t == typeof(uint) || t == typeof(ulong) || t == typeof(char));
                }
                if (Restricted(theirs) || Restricted(ours)) return true;
            }
        }
        return false;
    }

    private static void RememberInferredGeneric(Type type, string name, LispObject[] lispArgs,
        System.Reflection.MethodInfo method)
    {
        if (type.IsCOMObject || PlainArgTypes(lispArgs, 0) is not { } types) return;
        var open = method.GetGenericMethodDefinition();
        if (ValueCanPickAnother(type.GetMethods().Where(m => m.Name == name && m.IsStatic == method.IsStatic
                && m.IsGenericMethodDefinition && m.GetParameters().Length == lispArgs.Length
                && m.MetadataToken != open.MetadataToken), method, lispArgs)) return;
        _genericInferredCache[new InvokeKey(type, name, types)] = method;
    }

    private sealed record OptionalCall(System.Reflection.MethodInfo Method, Type[] ParamTypes, object?[] Defaults);

    // (type, name, runtime argument types of the supplied arguments) -> the overload that
    // TryInvokeWithOptionalDefaults filled in the omitted trailing arguments of, with the defaults.
    // Plain arguments only (see IsGenericCacheArg).
    private static System.Collections.Concurrent.ConcurrentDictionary<InvokeKey, OptionalCall>? _lz__optionalDefaultsCache;
    private static System.Collections.Concurrent.ConcurrentDictionary<InvokeKey, OptionalCall> _optionalDefaultsCache => System.Threading.Volatile.Read(ref _lz__optionalDefaultsCache) ?? System.Threading.Interlocked.CompareExchange(ref _lz__optionalDefaultsCache, new(), null) ?? _lz__optionalDefaultsCache!;

    private static bool TryOptionalDefaultsCached(OptionalCall oc, object? target, Type type, string name,
        bool isStatic, LispObject[] lispArgs, out LispObject result)
    {
        result = null!;
        int n = lispArgs.Length;
        var full = (object?[])oc.Defaults.Clone();
        LispErrorException.QuietDepth++;
        try
        {
            for (int i = 0; i < n; i++)
                full[i] = LispToDotNetParam(lispArgs[i], oc.ParamTypes[i]);
        }
        catch (LispErrorException) { return false; }
        finally { LispErrorException.QuietDepth--; }
        object? value;
        try { value = InvokeMethod(oc.Method, target, full); }
        catch (System.Reflection.TargetInvocationException tie)
        {
            throw DotNetInvokeError($"DOTNET:{(isStatic ? "STATIC" : "INVOKE")} {type.Name}.{name}", tie);
        }
        result = IsVoidReturningCall(type, name, n)
            ? MultipleValues.Values0()
            : MultipleValues.Primary(DotNetToLisp(value));
        return true;
    }

    private static bool TryInferredGenericCached(LispObject[] args, bool isStatic, out LispObject result)
    {
        result = null!;
        if (!(args[1] is LispString || args[1] is Symbol)) return false;
        object? target = null;
        Type type;
        if (isStatic)
        {
            if (!(args[0] is LispString || args[0] is Symbol)) return false;
            type = ResolveDotNetType(NameArg(args[0]));
        }
        else
        {
            target = InvocationReceiver(args[0]);
            if (target is null || target is Array) return false;
            type = target.GetType();
        }
        if (type.IsCOMObject) return false;
        string name = NameArg(args[1]);
        int n = args.Length - 2;
        var lispArgs = new LispObject[n];
        Array.Copy(args, 2, lispArgs, 0, n);
        if (PlainArgTypes(lispArgs, 0) is not { } types) return false;
        var key = new InvokeKey(type, name, types);
        if (_optionalDefaultsCache.TryGetValue(key, out var optional) && optional.Method.IsStatic == isStatic)
            return TryOptionalDefaultsCached(optional, target, type, name, isStatic, lispArgs, out result);
        if (!_genericInferredCache.TryGetValue(key, out var method)
            || method.IsStatic != isStatic)
            return false;
        var ps = method.GetParameters();
        if (ps.Length != n) return false;
        var callArgs = new object?[n];
        bool ok = true;
        LispErrorException.QuietDepth++;
        try
        {
            for (int i = 0; i < n && ok; i++)
            {
                callArgs[i] = LispToDotNet(lispArgs[i], ps[i].ParameterType);
                if (callArgs[i] != null && !ps[i].ParameterType.IsInstanceOfType(callArgs[i])) ok = false;
            }
        }
        catch { ok = false; }
        finally { LispErrorException.QuietDepth--; }
        if (!ok) return false;
        object? value;
        try { value = method.Invoke(target, DoNotWrapExceptions, null, callArgs, null); }
        catch (NotSupportedException) { return false; }
        catch (Exception e) when (!IsLispOriginatedException(e))
        {
            throw DotNetInvokeError($"DOTNET:{(isStatic ? "STATIC" : "INVOKE")} {type.Name}.{name}", e, e);
        }
        result = IsVoidReturningCall(type, name, n)
            ? MultipleValues.Values0()
            : MultipleValues.Primary(DotNetToLisp(value));
        return true;
    }

    private static void RememberStaticGeneric(Type type, string name, Type[] typeArgs, LispObject[] lispArgs,
        System.Reflection.MethodInfo method)
    {
        if (type.IsCOMObject || PlainArgTypes(lispArgs, 0, typeArgs.Length + 1, StaticGenericLead(typeArgs)) is not { } key) return;
        _staticGenericCache[new InvokeKey(type, name, key)] = method;
    }

    private static Type[] StaticGenericLead(Type[] typeArgs)
    {
        var lead = new Type[typeArgs.Length + 1];
        Array.Copy(typeArgs, lead, typeArgs.Length);
        lead[typeArgs.Length] = typeof(void);   // separates the type arguments from the argument types
        return lead;
    }

    private static bool TryStaticGenericCached(Type type, string name, List<LispObject> typeArgForms,
        LispObject[] lispArgs, out LispObject result)
    {
        result = null!;
        if (_staticGenericCache.IsEmpty || type.IsCOMObject) return false;
        Type[] typeArgs;
        try { typeArgs = typeArgForms.Select(ResolveElementTypeArg).ToArray(); }
        catch { return false; }
        if (PlainArgTypes(lispArgs, 0, typeArgs.Length + 1, StaticGenericLead(typeArgs)) is not { } key) return false;
        if (!_staticGenericCache.TryGetValue(new InvokeKey(type, name, key), out var method)) return false;
        var ps = method.GetParameters();
        var callArgs = new object?[ps.Length];
        LispErrorException.QuietDepth++;
        try
        {
            for (int i = 0; i < ps.Length; i++)
                callArgs[i] = i < lispArgs.Length
                    ? LispToDotNetParam(lispArgs[i], ps[i].ParameterType)
                    : (ps[i].HasDefaultValue ? ps[i].DefaultValue : Type.Missing);
        }
        catch (LispErrorException) { return false; }
        finally { LispErrorException.QuietDepth--; }
        try { result = DotNetToLisp(InvokeMethod(method, null, callArgs)); }
        catch (System.Reflection.TargetInvocationException tie)
        {
            throw DotNetInvokeError($"DOTNET:STATIC-GENERIC {type.FullName ?? type.Name}.{name}", tie);
        }
        return true;
    }

    /// <summary>Infer a generic method's type arguments from the call; invoke it only when one overload fits.</summary>
    private static bool TryInvokeGenericInferred(Type type, string name, object? target,
        LispObject[] lispArgs, bool isStatic, out object? result)
    {
        result = null;
        var flags = System.Reflection.BindingFlags.Public
            | (isStatic ? System.Reflection.BindingFlags.Static : System.Reflection.BindingFlags.Instance);
        var applicable = new List<(System.Reflection.MethodInfo Method, object?[] Args)>();
        foreach (var m in type.GetMethods(flags))
        {
            if (m.Name != name || !m.IsGenericMethodDefinition) continue;
            var ps = m.GetParameters();
            if (ps.Length != lispArgs.Length) continue;
            var typeArgs = InferTypeArgsFromCall(m, null, lispArgs, defaultOpenToObject: false);
            if (typeArgs == null) continue;
            System.Reflection.MethodInfo concrete;
            try { concrete = m.MakeGenericMethod(typeArgs); }
            catch { continue; }
            var cps = concrete.GetParameters();
            var callArgs = new object?[cps.Length];
            bool ok = true;
            LispErrorException.QuietDepth++;
            try
            {
                for (int i = 0; i < cps.Length && ok; i++)
                {
                    var cpt = cps[i].ParameterType;
                    callArgs[i] = lispArgs[i] is LispVector lv2
                                  && cpt.IsArray
                                  && VectorStorageArray(lv2) is { } own
                                  && cpt.GetElementType() == own.GetType().GetElementType()
                        ? own
                        : LispToDotNet(lispArgs[i], cpt);
                    if (callArgs[i] != null && !cpt.IsInstanceOfType(callArgs[i])) ok = false;
                }
            }
            catch { ok = false; }
            finally { LispErrorException.QuietDepth--; }
            if (!ok) continue;
            applicable.Add((concrete, callArgs));
        }
        if (applicable.Count != 1) return false;
        var (method, args) = applicable[0];
        RememberInferredGeneric(type, name, lispArgs, method);
        // A ref struct return cannot be boxed: let the caller report it like any
        // other such method instead of surfacing reflection's NotSupportedException.
        try { result = method.Invoke(target, args); }
        catch (NotSupportedException) { return false; }
        return true;
    }

    private static bool TryInvokeGenericStaticInferred(Type type, string name, LispObject[] lispArgs, out object? result)
        => TryInvokeGenericInferred(type, name, null, lispArgs, true, out result);

    private static bool TryInvokeGenericInstanceInferred(Type type, string name, object? target,
        LispObject[] lispArgs, out object? result)
        => TryInvokeGenericInferred(type, name, target, lispArgs, false, out result);

    private static readonly System.Collections.Concurrent.ConcurrentDictionary<string, string>
        _setterNames = new();

    /// <summary>The property setter of a (setf (dotnet:invoke obj "Prop" indexers...) value) whose
    /// arguments are plain (fixnum, float, string) and whose setter overload is already in the method
    /// cache. Anything else, a first call, a field, a value the setter does not take as it is (a
    /// string for a StringValues), returns false and takes the general path, which fills the cache.</summary>
    private static bool TrySetterFastPath(LispObject[] args)
    {
        if (args[0] is not LispDotNetObject dno || !(args[1] is LispString || args[1] is Symbol)) return false;
        int n = args.Length - 2;
        if (n > 4) return false;
        for (int i = 2; i < args.Length; i++)
            if (!IsPlainFastArg(args[i]))
                return false;
        var target = dno.Value;
        if (target is null || target is Array) return false;
        var type = target.GetType();
        if (type.IsCOMObject) return false;
        string setter = _setterNames.GetOrAdd(NameArg(args[1]), static m => "set_" + m);
        var callArgs = new object?[n];
        var scratch = (_fastArgTypes ??= new Type[]?[8])[n] ??= new Type[n];
        for (int i = 0; i < n; i++)
        {
            var o = FastArgToDotNet(args[i + 2]);
            if (o is null) return false;
            callArgs[i] = o;
            scratch[i] = o.GetType();
        }
        if (!_invokeMethodCache.TryGetValue(new InvokeKey(type, setter, scratch), out var method))
        {
            var owned = (Type[])scratch.Clone();
            method = ResolveCacheableMethod(type, setter, owned, false);
            _invokeMethodCache[new InvokeKey(type, setter, owned)] = method;
        }
        if (method is null || method.IsStatic) return false;
        try
        {
            method.Invoke(target, DoNotWrapExceptions, null, callArgs, null);
        }
        catch (Exception e) when (!IsLispOriginatedException(e))
        {
            throw DotNetInvokeError($"DOTNET:%SET-INVOKE {type.Name}.{NameArg(args[1])}", e, e);
        }
        return true;
    }

    /// <summary>(dotnet:%set-invoke object "Member" &rest indexer-args value)
    /// Last arg is the value; preceding args are indexer arguments.</summary>
    public static LispObject DotNetSetInvoke(LispObject[] args)
    {
        if (args.Length < 3)
            throw new LispErrorException(new LispProgramError(
                "DOTNET:%SET-INVOKE: requires at least 3 arguments (object member-name [indexers...] value)"));

        if (args[0] is not LispDotNetObject dno)
            throw new LispErrorException(new LispTypeError(
                "DOTNET:%SET-INVOKE: first argument must be a .NET object", args[0]));

        if (args.Length <= 6 && TrySetterFastPath(args)) return args[args.Length - 1];

        var target = dno.Value;
        string memberName = NameArg(args[1]);
        var type = target.GetType();
        if (target is not Array) RejectNilForValueTypes(type, memberName, args.Skip(2).ToArray(), isStatic: false, setter: true);
        var callArgs = LispArgsToDotNetGeneric(args.Skip(2).ToArray());

        try
        {
            type.InvokeMember(memberName, InstanceWriteFlags, null, target, callArgs);
            return args[args.Length - 1];
        }
        catch (MissingMethodException)
        {
            var hint = (args[0] as LispDotNetBoxed)?.HintType;
            // The setter's parameter types are what the value has to fit, and the
            // generic marshaller does not know them: an ASP.NET header indexer takes
            // StringValues where the caller wrote a string.
            if (TrySetPropertyWithMarshalledArgs(type, hint, memberName, target,
                                                 args.Skip(2).ToArray()))
                return args[args.Length - 1];
            // The write side of the same gap the read side closed: a member the type
            // implements explicitly for an interface is private on the type, so an
            // indexer like IHeaderDictionary's is unreachable by name. Same rule --
            // a dotnet:cast hint picks the interface, ambiguity is reported.
            if (TryInvokeInterfaceMember(type, hint, memberName, target, callArgs,
                                         InstanceWriteFlags, out _))
                return args[args.Length - 1];
            throw;
        }
        catch (System.Reflection.TargetInvocationException tie)
        {
            throw DotNetInvokeError($"DOTNET:%SET-INVOKE {type.Name}.{memberName}", tie);
        }
        catch (System.Runtime.InteropServices.COMException ce) when (type.IsCOMObject)
        {
            // IDispatch reports an unknown name or a bad argument count directly,
            // not wrapped in TargetInvocationException.
            throw DotNetInvokeError($"DOTNET:%SET-INVOKE {type.Name}.{memberName}", ce, ce);
        }
    }

    /// <summary>Assign a property by marshalling each argument to the setter's declared
    /// parameter type, for setters the generic path cannot satisfy -- an ASP.NET header
    /// indexer takes StringValues where the caller wrote a string. The type is searched
    /// first, then the interfaces it implements (a dotnet:cast hint narrows that to one
    /// interface and its bases), which is also how an explicitly implemented indexer is
    /// reached.</summary>
    private static bool TrySetPropertyWithMarshalledArgs(Type type, Type? hint, string memberName,
        object? target, LispObject[] lispArgs)
    {
        if (target == null || lispArgs.Length == 0) return false;

        var pool = new List<Type> { type };
        if (hint != null && hint.IsInterface && hint.IsInstanceOfType(target))
        {
            pool.Add(hint);
            pool.AddRange(hint.GetInterfaces());
        }
        else pool.AddRange(type.GetInterfaces());

        foreach (var declaring in pool)
        {
            foreach (var prop in declaring.GetProperties(System.Reflection.BindingFlags.Public
                                                         | System.Reflection.BindingFlags.Instance))
            {
                if (prop.Name != memberName) continue;
                var setter = prop.GetSetMethod();
                if (setter == null) continue;
                var ps = setter.GetParameters();          // index parameters, then the value
                if (ps.Length != lispArgs.Length) continue;
                var callArgs = new object?[ps.Length];
                bool ok = true;
                LispErrorException.QuietDepth++;
                try
                {
                    for (int i = 0; i < ps.Length; i++)
                        callArgs[i] = LispToDotNet(lispArgs[i], ps[i].ParameterType);
                }
                catch { ok = false; }
                finally { LispErrorException.QuietDepth--; }
                if (!ok) continue;                        // not this overload
                try { setter.Invoke(target, callArgs); }
                catch (System.Reflection.TargetInvocationException tie)
                {
                    throw DotNetInvokeError($"DOTNET:%SET-INVOKE {type.Name}.{memberName}", tie);
                }
                return true;
            }
        }
        return false;
    }

    /// <summary>
    /// DOTNET:NEW. The constructor body is Lisp and may end in a void interop call,
    /// which publishes zero values; the instance is one value, so say so. Without
    /// this, (dotnet:invoke (dotnet:new C) "get_N") returned no values at all.
    /// </summary>
    /// <summary>A constructor an earlier dotnet:new with the same type name string and argument types chose (the general
    /// path keeps it in _constructorCache): the entry holds the constructor, its parameter types, and for each argument
    /// whether the plain .NET value of the Lisp argument can be passed as it is.</summary>
    private sealed class FastCtor
    {
        internal string Name = null!;
        internal Type[] ArgTypes = null!;
        internal System.Reflection.ConstructorInfo Ctor = null!;
        internal Type[] ParamTypes = null!;
        internal bool[] Direct = null!;
        internal object?[] Defaults = null!;
        internal Type Type = null!;
    }

    private static readonly FastCtor?[] _fastCtors = new FastCtor?[1024];

    /// <summary>How many dotnet:new calls the table answered (read by tests).</summary>
    internal static long FastNewHits;

    private static bool TryFastNew(LispObject[] args, out LispObject result)
    {
        result = null!;
        int n = args.Length - 1;
        if (n > 6 || args[0].GetType() != typeof(LispString)) return false;
        for (int i = 1; i < args.Length; i++)
            if (!IsPlainFastArg(args[i])) return false;
        string name = System.Runtime.CompilerServices.Unsafe.As<LispString>(args[0]).Value;
        var callTypes = n == 0 ? Type.EmptyTypes : ((_fastArgTypes ??= new Type[]?[8])[n] ??= new Type[n]);
        var values = n == 0 ? Array.Empty<object?>() : new object?[n];
        for (int i = 0; i < n; i++)
        {
            var o = FastArgToDotNet(args[i + 1]);
            if (o is null) return false;
            values[i] = o;
            callTypes[i] = o.GetType();
        }
        int slot = FastCallSlot(name, name, true) & 1023;
        var e = _fastCtors[slot];
        if (e == null || !ReferenceEquals(e.Name, name) || e.ArgTypes.Length != n || !SameTypes(e.ArgTypes, callTypes))
        {
            var type = ResolveDotNetType(name);
            if (type.IsCOMObject) return false;
            if (!_constructorCache.TryGetValue(new InvokeKey(type, ".ctor", callTypes), out var ctor)) return false;
            var ps = CachedCtorParameters(ctor);
            e = new FastCtor { Name = name, ArgTypes = (Type[])callTypes.Clone(), Ctor = ctor, Type = type,
                               ParamTypes = new Type[ps.Length], Direct = new bool[ps.Length], Defaults = new object?[ps.Length] };
            for (int i = 0; i < ps.Length; i++)
            {
                e.ParamTypes[i] = ps[i].ParameterType;
                e.Direct[i] = i < n && ps[i].ParameterType.IsAssignableFrom(callTypes[i]);
                e.Defaults[i] = i < n ? null : (ps[i].HasDefaultValue ? ps[i].DefaultValue : Type.Missing);
            }
            _fastCtors[slot] = e;
        }
        else
            FastNewHits++;
        var callArgs = new object?[e.ParamTypes.Length];
        for (int i = 0; i < callArgs.Length; i++)
        {
            if (i < n)
            {
                // T is passed as LispToDotNetParam converts it, which is not the bool it has in the cache key
                if (e.Direct[i] && args[i + 1] is not T) callArgs[i] = values[i];
                else
                {
                    try { callArgs[i] = LispToDotNetParam(args[i + 1], e.ParamTypes[i]); }
                    catch (LispErrorException) { return false; }
                }
            }
            else callArgs[i] = e.Defaults[i];
        }
        object instance;
        try { instance = e.Ctor.Invoke(callArgs)!; }
        catch (System.Reflection.TargetInvocationException tie)
        {
            throw DotNetInvokeError($"DOTNET:NEW {e.Type.Name}", tie);
        }
        result = new LispDotNetObject(instance);
        return true;
    }

    private static bool SameTypes(Type[] a, Type[] b)
    {
        for (int i = 0; i < a.Length; i++)
            if (!ReferenceEquals(a[i], b[i])) return false;
        return true;
    }

    private static readonly System.Collections.Concurrent.ConcurrentDictionary<System.Reflection.ConstructorInfo, System.Reflection.ParameterInfo[]>
        _ctorParamsCache = new();

    private static System.Reflection.ParameterInfo[] CachedCtorParameters(System.Reflection.ConstructorInfo c)
        => _ctorParamsCache.GetOrAdd(c, static cc => cc.GetParameters());

    public static LispObject DotNetNew(LispObject[] args)
    {
        if (args.Length >= 1 && TryFastNew(args, out var fastNew))
            return MultipleValues.Primary(fastNew);
        return MultipleValues.Primary(DotNetNewImpl(args));
    }

    // (type, runtime argument types) -> the constructor dotnet:new chose. Only for plain arguments (see
    // IsGenericCacheArg), whose class decides the choice; NIL, lists, vectors and functions are
    // scored against the declared parameter types and never cached.
    private static System.Collections.Concurrent.ConcurrentDictionary<InvokeKey, System.Reflection.ConstructorInfo>? _lz__constructorCache;
    private static System.Collections.Concurrent.ConcurrentDictionary<InvokeKey, System.Reflection.ConstructorInfo> _constructorCache => System.Threading.Volatile.Read(ref _lz__constructorCache) ?? System.Threading.Interlocked.CompareExchange(ref _lz__constructorCache, new(), null) ?? _lz__constructorCache!;

    private static InvokeKey? PlainConstructorKey(Type type, LispObject[] lispArgs)
    {
        if (type.IsCOMObject) return null;
        var types = new Type[lispArgs.Length];
        for (int i = 0; i < lispArgs.Length; i++)
        {
            if (!IsGenericCacheArg(lispArgs[i])) return null;
            var o = LispToDotNetGeneric(lispArgs[i]);
            if (o is null) return null;
            types[i] = o.GetType();
        }
        return new InvokeKey(type, ".ctor", types);
    }

    private static bool TryCachedConstructor(Type type, LispObject[] args, out object instance)
    {
        instance = null!;
        if (_constructorCache.IsEmpty) return false;
        int n = args.Length - 1;
        if (n == 0)
        {
            if (!_constructorCache.TryGetValue(new InvokeKey(type, ".ctor", Type.EmptyTypes), out var plain))
                return false;
            try { instance = plain.Invoke(null)!; }
            catch (System.Reflection.TargetInvocationException tie)
            {
                throw DotNetInvokeError($"DOTNET:NEW {type.Name}", tie);
            }
            return true;
        }
        var lispArgs = new LispObject[n];
        Array.Copy(args, 1, lispArgs, 0, n);
        if (PlainConstructorKey(type, lispArgs) is not { } key
            || !_constructorCache.TryGetValue(key, out var ctor))
            return false;
        var ps = ctor.GetParameters();
        var callArgs = new object?[ps.Length];
        LispErrorException.QuietDepth++;
        try
        {
            for (int i = 0; i < ps.Length; i++)
                callArgs[i] = i < n
                    ? LispToDotNetParam(lispArgs[i], ps[i].ParameterType)
                    : (ps[i].HasDefaultValue ? ps[i].DefaultValue : Type.Missing);
        }
        catch (LispErrorException) { return false; }
        finally { LispErrorException.QuietDepth--; }
        try { instance = ctor.Invoke(callArgs)!; }
        catch (System.Reflection.TargetInvocationException tie)
        {
            throw DotNetInvokeError($"DOTNET:NEW {type.Name}", tie);
        }
        return true;
    }

    private static LispObject DotNetNewImpl(LispObject[] args)
    {
        if (args.Length < 1)
            throw new LispErrorException(new LispProgramError(
                "DOTNET:NEW: requires at least 1 argument (type-name &rest args)"));

        // Accept a resolved System.Type (e.g. from dotnet:make-generic-type) as the
        // first arg, in addition to a type-name string/symbol.
        Type type;
        if (args[0] is LispDotNetObject tdno && tdno.Value is Type resolvedType)
            type = resolvedType;
        else
        {
            string typeName = NameArg(args[0]);
            type = ResolveDotNetType(typeName);
        }

        // A ctor body's throw reaches us as TargetInvocationException (from
        // ConstructorInfo.Invoke and Activator.CreateInstance alike); unwrap it
        // like dotnet:invoke does so the condition carries the inner exception's
        // CLR type and message instead of the reflection wrapper's.
        object Construct(Func<object?> invoke)
        {
            try { return invoke()!; }
            catch (System.Reflection.TargetInvocationException tie)
            {
                throw DotNetInvokeError($"DOTNET:NEW {type.Name}", tie);
            }
        }

        // An empty Nullable<T> is boxed as null, which is NIL here.
        LispObject Wrap(object? instance)
            => instance is null ? Nil.Instance : new LispDotNetObject(instance);

        if (TryCachedConstructor(type, args, out var cachedInstance))
            return Wrap(cachedInstance);

        if (args.Length == 1)
        {
            // A true parameterless ctor (value types always have one).
            if (!type.IsValueType && type.GetConstructor(Type.EmptyTypes) is { } parameterless)
            {
                _constructorCache[new InvokeKey(type, ".ctor", Type.EmptyTypes)] = parameterless;
                return Wrap(Construct(() => parameterless.Invoke(null)));
            }
            if (type.IsValueType || type.GetConstructor(Type.EmptyTypes) != null)
                return Wrap(Construct(() => Activator.CreateInstance(type)));
            // Otherwise fall back to an all-optional ctor, supplying its defaults;
            // C#'s `new T()` does the same (e.g. FluentTheme(Uri? baseUri = null)).
            var optCtor = type.GetConstructors()
                .Where(c => c.GetParameters().Length > 0 && c.GetParameters().All(p => p.IsOptional))
                .OrderBy(c => c.GetParameters().Length)
                .FirstOrDefault();
            if (optCtor != null)
            {
                var ps = optCtor.GetParameters();
                var defaults = new object?[ps.Length];
                for (int i = 0; i < ps.Length; i++)
                    defaults[i] = ps[i].HasDefaultValue ? ps[i].DefaultValue : Type.Missing;
                return Wrap(Construct(() => optCtor.Invoke(defaults)));
            }
            // No usable ctor: let Activator throw its descriptive error.
            return Wrap(Construct(() => Activator.CreateInstance(type)));
        }

        var lispArgs = args.Skip(1).ToArray();
        if (!type.IsValueType) RejectNilForValueTypes(type, "", lispArgs, isStatic: false, constructor: true);
        // A ctor is a candidate when the supplied arg count fits between its
        // required and total param count, with any omitted trailing params all
        // optional (filled with their defaults below). This admits e.g.
        // SolidColorBrush(Color, double opacity = 1) for a single Color arg;
        // without it the only fixed-arity 1-param ctor is (uint), and the Color
        // gets Convert.ChangeType'd to uint -> "Object must implement IConvertible"
        // Mirrors TryInvokeWithOptionalDefaults for methods (#24).
        var ctors = type.GetConstructors().Where(c => {
            var ps = c.GetParameters();
            if (lispArgs.Length > ps.Length) return false;
            for (int i = lispArgs.Length; i < ps.Length; i++)
                if (!ps[i].IsOptional) return false;
            return !ps.Any(p => IsByRefLikeType(p.ParameterType) || p.ParameterType.IsPointer);
        }).ToArray();
        // Ones the arguments can convert to, when there are any: without this a
        // vector went to MemoryStream(int) as readily as to MemoryStream(byte[]).
        var plausible = ctors.Where(c => PlausibleOverload(c, lispArgs, outAware: false)).ToArray();
        if (plausible.Length > 0) ctors = plausible;

        if (ctors.Length == 0)
            throw new LispErrorException(new LispError(
                $"DOTNET:NEW: no constructor for {type.FullName} with {lispArgs.Length} arguments"));

        // Score constructors like methods for best type match. Prefer the closest
        // arity (fewest filled-in optionals) as a tie-breaker, so a fixed-arity
        // overload beats one that relies on default-filling at equal type score.
        var ctor = ctors.OrderByDescending(c => {
            int score = 0;
            var ps = c.GetParameters();
            for (int i = 0; i < ps.Length && i < lispArgs.Length; i++)
            {
                var pt = ps[i].ParameterType;
                if (lispArgs[i] is Fixnum) { if (pt == typeof(int) || pt == typeof(long)) score += 10; }
                else if (lispArgs[i] is DoubleFloat || lispArgs[i] is SingleFloat) { if (pt == typeof(double)) score += 10; }
                else if (StringValueOrNull(lispArgs[i]) != null) { if (pt == typeof(string)) score += 10; }
                else if (lispArgs[i] is LispVector && (pt.IsArray || pt == typeof(Array)))
                    score += VectorAsArray(lispArgs[i], pt, out _) != null ? 20 : 10;
                else if (lispArgs[i] is LispDotNetObject dno)
                {
                    // A wrapped .NET instance (value-type struct or reference type):
                    // prefer the overload whose parameter type the instance is
                    // assignable to (exact match wins over a base/interface match),
                    // e.g. SolidColorBrush(Color) for a Color rather than (uint),
                    // or Bitmap(Stream) for a MemoryStream rather than Bitmap(string).
                    var at = dno is LispDotNetBoxed bx ? bx.HintType : dno.Type;
                    if (pt == at) score += 20;
                    else if (pt.IsAssignableFrom(at)) score += 10;
                }
                else score += NumericParamPreference(lispArgs[i], pt);
            }
            return score;
        }).ThenBy(c => c.GetParameters().Length).First();

        var paramTypes = ctor.GetParameters();
        var convertedArgs = new object?[paramTypes.Length];
        for (int i = 0; i < lispArgs.Length; i++)
            convertedArgs[i] = LispToDotNetParam(lispArgs[i], paramTypes[i].ParameterType);
        for (int i = lispArgs.Length; i < paramTypes.Length; i++)
            convertedArgs[i] = paramTypes[i].HasDefaultValue ? paramTypes[i].DefaultValue : Type.Missing;

        var instance = Construct(() => ctor.Invoke(convertedArgs));
        if (PlainConstructorKey(type, lispArgs) is { } ctorKey)
            _constructorCache[ctorKey] = ctor;
        return Wrap(instance);
    }

#if DOTCL_EMIT
    /// <summary>
    /// The parsed C# form of one class-spec: the positional dotnet:%define-class
    /// args 0-11 (full-name .. ctor-specs, minus save-to-path) converted from
    /// their Lisp shapes into the object model DynamicClassBuilder consumes.
    /// Shared by %define-class (single type) and %save-library (one entry per
    /// type in an aggregated library) so both parse identically.
    /// </summary>
    private readonly record struct ParsedClassSpec(
        string FullName,
        Type? BaseType,
        List<(string, Type)>? Fields,
        List<System.Reflection.Emit.CustomAttributeBuilder>? Attributes,
        List<Emitter.DynamicClassBuilder.MethodSpec>? Methods,
        LispObject? CtorBody,
        List<(string, Type, bool)>? Properties,
        List<Type>? Interfaces,
        List<(string, Type)>? Events,
        List<Type>? CtorParamTypes,
        List<int>? BaseCtorArgIndices,
        List<Emitter.DynamicClassBuilder.CtorSpec>? CtorSpecs);

    /// <summary>
    /// Build one <see cref="System.Reflection.Emit.CustomAttributeBuilder"/> from a
    /// Lisp attribute spec <c>(type-name ctor-arg... :member value...)</c>.
    ///
    /// Arguments before the first keyword are the attribute constructor's positional
    /// arguments; from the first keyword on, the spec reads as keyword/value pairs
    /// naming a settable property or a public field. Most .NET attributes are shaped
    /// that way -- a parameterless constructor plus named properties -- so without the
    /// keyword half, <c>[Service(Name = "x")]</c> and <c>[Activity(MainLauncher = true)]</c>
    /// could not be expressed at all.
    ///
    /// A member name matches case-insensitively with dashes removed, so
    /// <c>:main-launcher</c>, <c>:mainlauncher</c> and <c>"MainLauncher"</c> all reach
    /// <c>MainLauncher</c>. An exact spelling wins over a loose match, which keeps two
    /// members differing only in case unambiguous.
    ///
    /// WHO names the caller's spec kind for error messages ("attr spec" for a type-level
    /// attribute, "method attr spec" for a method-level one).
    /// </summary>
    private static System.Reflection.Emit.CustomAttributeBuilder ParseAttributeSpec(
        LispObject specObj, string who)
    {
        if (specObj is not Cons spec)
            throw new LispErrorException(new LispTypeError(
                $"DOTNET:%DEFINE-CLASS: each {who} must be a (type-name ctor-args... :member value...) list",
                specObj));

        string tname = NameArg(spec.Car);
        var attrType = ResolveDotNetType(tname);

        // Split the rest into positional args and keyword/value pairs. The first
        // keyword ends the positional run: an attribute constructor argument is a
        // literal (string/number/enum/type), never a keyword.
        var ctorLispArgs = new List<LispObject>();
        var named = new List<(string Name, LispObject Value)>();
        var cur = spec.Cdr;
        while (cur is Cons c)
        {
            if (IsKeywordArg(c.Car))
            {
                if (c.Cdr is not Cons vc)
                    throw new LispErrorException(new LispError(
                        $"DOTNET:%DEFINE-CLASS: {who} for {tname}: {NameArg(c.Car)} has no value"));
                named.Add((NameArg(c.Car), vc.Car));
                cur = vc.Cdr;
                continue;
            }
            if (named.Count > 0)
                throw new LispErrorException(new LispError(
                    $"DOTNET:%DEFINE-CLASS: {who} for {tname}: positional argument after a named one"));
            ctorLispArgs.Add(c.Car);
            cur = c.Cdr;
        }

        var ctors = attrType.GetConstructors()
            .Where(ci => ci.GetParameters().Length == ctorLispArgs.Count).ToArray();
        if (ctors.Length == 0)
            throw new LispErrorException(new LispError(
                $"DOTNET:%DEFINE-CLASS: no constructor on {tname} with {ctorLispArgs.Count} arguments"));
        var ctor = ctors[0];
        var ctorParamTypes = ctor.GetParameters();
        var ctorArgs = new object?[ctorLispArgs.Count];
        for (int i = 0; i < ctorLispArgs.Count; i++)
            ctorArgs[i] = LispToDotNet(ctorLispArgs[i], ctorParamTypes[i].ParameterType);

        if (named.Count == 0)
            return new System.Reflection.Emit.CustomAttributeBuilder(ctor, ctorArgs);

        var props = new List<System.Reflection.PropertyInfo>();
        var propValues = new List<object?>();
        var fields = new List<System.Reflection.FieldInfo>();
        var fieldValues = new List<object?>();

        foreach (var (name, valueObj) in named)
        {
            var prop = FindAttributeMember(attrType.GetProperties(
                System.Reflection.BindingFlags.Public | System.Reflection.BindingFlags.Instance),
                p => p.Name, name);
            if (prop != null)
            {
                if (!prop.CanWrite)
                    throw new LispErrorException(new LispError(
                        $"DOTNET:%DEFINE-CLASS: {who} for {tname}: property {prop.Name} is read-only"));
                props.Add(prop);
                propValues.Add(LispToDotNet(valueObj, prop.PropertyType));
                continue;
            }

            var field = FindAttributeMember(attrType.GetFields(
                System.Reflection.BindingFlags.Public | System.Reflection.BindingFlags.Instance),
                f => f.Name, name);
            if (field != null)
            {
                if (field.IsInitOnly)
                    throw new LispErrorException(new LispError(
                        $"DOTNET:%DEFINE-CLASS: {who} for {tname}: field {field.Name} is readonly"));
                fields.Add(field);
                fieldValues.Add(LispToDotNet(valueObj, field.FieldType));
                continue;
            }

            throw new LispErrorException(new LispError(
                $"DOTNET:%DEFINE-CLASS: {who} for {tname}: no settable property or public field named {name}"));
        }

        return new System.Reflection.Emit.CustomAttributeBuilder(
            ctor, ctorArgs,
            props.ToArray(), propValues.ToArray(),
            fields.ToArray(), fieldValues.ToArray());
    }

    /// <summary>
    /// True when ARG is a keyword symbol, i.e. the start of the named half of an
    /// attribute spec. A string is deliberately NOT a keyword here: a string in the
    /// positional run is an attribute constructor argument.
    /// </summary>
    private static bool IsKeywordArg(LispObject arg)
        => arg is Symbol sym && sym.HomePackage == Startup.KeywordPkg;

    /// <summary>
    /// Find the member of CANDIDATES whose name matches SPELLING. An exact match wins;
    /// otherwise the comparison ignores case and dashes, so a Lisp keyword
    /// (<c>:main-launcher</c>, read as MAIN-LAUNCHER) reaches a PascalCase member.
    /// Answers null when nothing matches, and signals when the loose match is
    /// ambiguous rather than picking one of them.
    /// </summary>
    private static T? FindAttributeMember<T>(T[] candidates, Func<T, string> nameOf,
        string spelling) where T : class
    {
        foreach (var c in candidates)
            if (nameOf(c) == spelling) return c;

        static string Fold(string s) => s.Replace("-", "").ToUpperInvariant();
        var folded = Fold(spelling);
        T? found = null;
        foreach (var c in candidates)
        {
            if (Fold(nameOf(c)) != folded) continue;
            if (found != null)
                throw new LispErrorException(new LispError(
                    $"DOTNET:%DEFINE-CLASS: {spelling} is ambiguous: " +
                    $"matches both {nameOf(found)} and {nameOf(c)}"));
            found = c;
        }
        return found;
    }

    /// <summary>
    /// Parse dotnet:%define-class positional args 0-11 (any trailing save-to-path
    /// at index 12 is ignored here: the caller handles it) into a
    /// <see cref="ParsedClassSpec"/>. Behavior-preserving extraction of the old
    /// inline parsing so %save-library can reuse it per class.
    /// </summary>
    [ThreadStatic] private static HashSet<string>? _libraryTypeNames;

    /// <summary>A member type of a class spec. A name that is one of the classes
    /// of the library being saved stands for that class, which does not exist
    /// yet: the emitter binds it once the type is being built.</summary>
    private static Type ResolveClassSpecType(string name)
        => _libraryTypeNames != null && _libraryTypeNames.Contains(name)
            ? new Emitter.DynamicClassBuilder.LibraryTypeRef(name)
            : ResolveDotNetType(name);

    private static ParsedClassSpec ParseClassSpec(LispObject[] a)
    {
        string fullName = NameArg(a[0]);

        Type? baseType = null;
        if (a.Length >= 2 && a[1] != Nil.Instance)
        {
            string baseName = NameArg(a[1]);
            baseType = ResolveDotNetType(baseName);
        }

        List<(string, Type)>? fields = null;
        if (a.Length >= 3 && a[2] != Nil.Instance)
        {
            fields = new List<(string, Type)>();
            var cur = a[2];
            while (cur is Cons c)
            {
                if (c.Car is not Cons spec)
                    throw new LispErrorException(new LispTypeError(
                        "DOTNET:%DEFINE-CLASS: each field spec must be a (name type-name) list",
                        c.Car));
                var nameObj = spec.Car;
                var typeObj = spec.Cdr is Cons c2 ? c2.Car : Nil.Instance;

                string fname = NameArg(nameObj);
                string tname = NameArg(typeObj);
                fields.Add((fname, ResolveClassSpecType(tname)));
                cur = c.Cdr;
            }
        }

        List<System.Reflection.Emit.CustomAttributeBuilder>? attrs = null;
        if (a.Length >= 4 && a[3] != Nil.Instance)
        {
            attrs = new List<System.Reflection.Emit.CustomAttributeBuilder>();
            var cur = a[3];
            while (cur is Cons c)
            {
                attrs.Add(ParseAttributeSpec(c.Car, "attr spec"));
                cur = c.Cdr;
            }
        }

        List<Emitter.DynamicClassBuilder.MethodSpec>? methods = null;
        if (a.Length >= 5 && a[4] != Nil.Instance)
        {
            methods = new List<Emitter.DynamicClassBuilder.MethodSpec>();
            var cur = a[4];
            while (cur is Cons c)
            {
                if (c.Car is not Cons spec)
                    throw new LispErrorException(new LispTypeError(
                        "DOTNET:%DEFINE-CLASS: each method spec must be a (name return-type (param-types) lambda) list",
                        c.Car));
                // Spec shape: (name return-type (param-types) lambda
                //              [override-flag [attr-specs [static-flag]]])
                var nameObj = spec.Car;
                var rest = spec.Cdr;
                if (rest is not Cons r1)
                    throw new LispErrorException(new LispProgramError(
                        "DOTNET:%DEFINE-CLASS: method spec missing return type"));
                var retObj = r1.Car;
                var rest2 = r1.Cdr;
                if (rest2 is not Cons r2)
                    throw new LispErrorException(new LispProgramError(
                        "DOTNET:%DEFINE-CLASS: method spec missing param-types list"));
                var paramListObj = r2.Car;
                var rest3 = r2.Cdr;
                if (rest3 is not Cons r3)
                    throw new LispErrorException(new LispProgramError(
                        "DOTNET:%DEFINE-CLASS: method spec missing lambda"));
                var lambdaObj = r3.Car;

                string mname = NameArg(nameObj);
                string rname = NameArg(retObj);
                Type rtype = rname == "System.Void" ? typeof(void) : ResolveClassSpecType(rname);

                var paramTypes = new List<Type>();
                var pcur = paramListObj;
                while (pcur is Cons pc)
                {
                    var ptObj = pc.Car;
                    string ptname = NameArg(ptObj);
                    paramTypes.Add(ResolveClassSpecType(ptname));
                    pcur = pc.Cdr;
                }

                if (lambdaObj is not LispFunction && lambdaObj is not Symbol)
                    throw new LispErrorException(new LispTypeError(
                        "DOTNET:%DEFINE-CLASS: method body must be a function",
                        lambdaObj));

                // Optional 5th element: override flag. Nil/absent = false.
                bool isOverride = false;
                LispObject? attrSpecsObj = null;
                // Optional 7th element: static flag. When truthy the method is
                // emitted as `public static` (no self): a defun exported into a
                // library type. Mutually exclusive with override.
                bool isStatic = false;
                // Optional 8th element: parameter names, so the emitted signature
                // can be bound by name (see MethodSpec.ParamNames). Absent in specs
                // written before names were carried, hence null rather than empty.
                List<string>? paramNames = null;
                string? methodDoc = null;
                if (r3.Cdr is Cons r4)
                {
                    isOverride = r4.Car != Nil.Instance;
                    // Optional 6th element: list of (type-name ctor-args...)
                    // attribute specs, same shape as the class-level attrs list.
                    if (r4.Cdr is Cons r5)
                    {
                        attrSpecsObj = r5.Car;
                        if (r5.Cdr is Cons r6)
                        {
                            isStatic = r6.Car != Nil.Instance;
                            if (r6.Cdr is Cons r7 && r7.Car != Nil.Instance)
                            {
                                paramNames = new List<string>();
                                var ncur = r7.Car;
                                while (ncur is Cons nc)
                                {
                                    paramNames.Add(nc.Car switch
                                    {
                                        LispString ls2 => ls2.Value,
                                        Symbol sy => sy.Name,
                                        _ => nc.Car.ToString() ?? ""
                                    });
                                    ncur = nc.Cdr;
                                }
                            }
                            // Optional 9th element: documentation summary.
                            if (r6.Cdr is Cons rn && rn.Cdr is Cons r8 && r8.Car is LispString docStr)
                                methodDoc = docStr.Value;
                        }
                    }
                }

                List<System.Reflection.Emit.CustomAttributeBuilder>? methodAttrs = null;
                if (attrSpecsObj != null && attrSpecsObj != Nil.Instance)
                {
                    methodAttrs = new List<System.Reflection.Emit.CustomAttributeBuilder>();
                    var acur = attrSpecsObj;
                    while (acur is Cons ac)
                    {
                        methodAttrs.Add(ParseAttributeSpec(ac.Car, "method attr spec"));
                        acur = ac.Cdr;
                    }
                }

                methods.Add(new Emitter.DynamicClassBuilder.MethodSpec(
                    mname, rtype, paramTypes, lambdaObj, isOverride, methodAttrs, isStatic,
                    paramNames, methodDoc));
                cur = c.Cdr;
            }
        }

        LispObject? ctorBody = null;
        if (a.Length >= 6 && a[5] != Nil.Instance)
        {
            if (a[5] is not LispFunction)
                throw new LispErrorException(new LispTypeError(
                    "DOTNET:%DEFINE-CLASS: ctor-body must be a function",
                    a[5]));
            ctorBody = a[5];
        }

        List<(string, Type, bool)>? propertySpecs = null;
        if (a.Length >= 7 && a[6] != Nil.Instance)
        {
            propertySpecs = new List<(string, Type, bool)>();
            var cur = a[6];
            while (cur is Cons c)
            {
                if (c.Car is not Cons spec)
                    throw new LispErrorException(new LispTypeError(
                        "DOTNET:%DEFINE-CLASS: each property spec must be a (name type-name &optional notify) list",
                        c.Car));
                var nameObj = spec.Car;
                var rest = spec.Cdr;
                var typeObj = rest is Cons c2 ? c2.Car : Nil.Instance;
                var notifyObj = (rest is Cons c2a && c2a.Cdr is Cons c3)
                    ? c3.Car : Nil.Instance;

                string pname = NameArg(nameObj);
                string tname = NameArg(typeObj);
                bool notify = notifyObj != Nil.Instance;
                propertySpecs.Add((pname, ResolveClassSpecType(tname), notify));
                cur = c.Cdr;
            }
        }

        List<Type>? interfaceSpecs = null;
        if (a.Length >= 8 && a[7] != Nil.Instance)
        {
            interfaceSpecs = new List<Type>();
            var cur = a[7];
            while (cur is Cons c)
            {
                var entry = c.Car;
                string tname = NameArg(entry);
                interfaceSpecs.Add(ResolveDotNetType(tname));
                cur = c.Cdr;
            }
        }

        List<(string, Type)>? eventSpecs = null;
        if (a.Length >= 9 && a[8] != Nil.Instance)
        {
            eventSpecs = new List<(string, Type)>();
            var cur = a[8];
            while (cur is Cons c)
            {
                if (c.Car is not Cons spec)
                    throw new LispErrorException(new LispTypeError(
                        "DOTNET:%DEFINE-CLASS: each event spec must be a (name delegate-type-name) list",
                        c.Car));
                var nameObj = spec.Car;
                var typeObj = spec.Cdr is Cons c2 ? c2.Car : Nil.Instance;

                string ename = NameArg(nameObj);
                string tname = NameArg(typeObj);
                eventSpecs.Add((ename, ResolveClassSpecType(tname)));
                cur = c.Cdr;
            }
        }

        List<Type>? userCtorParamTypes = null;
        if (a.Length >= 10 && a[9] != Nil.Instance)
        {
            userCtorParamTypes = new List<Type>();
            var cur = a[9];
            while (cur is Cons c)
            {
                string tname = NameArg(c.Car);
                userCtorParamTypes.Add(ResolveDotNetType(tname));
                cur = c.Cdr;
            }
        }

        List<int>? baseCtorArgIndices = null;
        if (a.Length >= 11 && a[10] != Nil.Instance)
        {
            baseCtorArgIndices = new List<int>();
            var cur = a[10];
            while (cur is Cons c)
            {
                if (c.Car is not Fixnum fi)
                    throw new LispErrorException(new LispTypeError(
                        "DOTNET:%DEFINE-CLASS: base-ctor-arg-indices must be a list of integers",
                        c.Car));
                baseCtorArgIndices.Add((int)fi.Value);
                cur = c.Cdr;
            }
        }

        // arg 11: ctor-specs-list: list of (lambda param-types base-arg-indices) triples.
        // When non-nil, overrides the single-ctor path (args 5/9/10).
        List<Emitter.DynamicClassBuilder.CtorSpec>? ctorSpecs = null;
        if (a.Length >= 12 && a[11] != Nil.Instance)
        {
            ctorSpecs = new List<Emitter.DynamicClassBuilder.CtorSpec>();
            var cur = a[11];
            while (cur is Cons c)
            {
                if (c.Car is not Cons spec)
                    throw new LispErrorException(new LispTypeError(
                        "DOTNET:%DEFINE-CLASS: each ctor-spec must be a (lambda param-types base-arg-indices) list",
                        c.Car));
                var lambdaObj = spec.Car;
                var rest1 = spec.Cdr;
                var paramTypesObj = rest1 is Cons r1 ? r1.Car : Nil.Instance;
                var baseIndicesObj = (rest1 is Cons r1b && r1b.Cdr is Cons r2b) ? r2b.Car : Nil.Instance;

                if (lambdaObj is not LispFunction && lambdaObj is not Symbol && lambdaObj != Nil.Instance)
                    throw new LispErrorException(new LispTypeError(
                        "DOTNET:%DEFINE-CLASS: ctor-spec body must be a function or nil", lambdaObj));

                LispObject? ctorLambda = lambdaObj == Nil.Instance ? null : lambdaObj;

                var paramTypes = new List<Type>();
                var pcur = paramTypesObj;
                while (pcur is Cons pc)
                {
                    string ptname = NameArg(pc.Car);
                    paramTypes.Add(ResolveClassSpecType(ptname));
                    pcur = pc.Cdr;
                }

                var baseIndices = new List<int>();
                var bcur = baseIndicesObj;
                while (bcur is Cons bc)
                {
                    if (bc.Car is not Fixnum bfi)
                        throw new LispErrorException(new LispTypeError(
                            "DOTNET:%DEFINE-CLASS: ctor-spec base-arg-indices must be integers", bc.Car));
                    baseIndices.Add((int)bfi.Value);
                    bcur = bc.Cdr;
                }

                ctorSpecs.Add(new Emitter.DynamicClassBuilder.CtorSpec(
                    ctorLambda,
                    paramTypes.Count > 0 ? (IReadOnlyList<Type>)paramTypes : null,
                    baseIndices.Count > 0 ? (IReadOnlyList<int>)baseIndices : null));
                cur = c.Cdr;
            }
        }

        return new ParsedClassSpec(fullName, baseType, fields, attrs, methods,
            ctorBody, propertySpecs, interfaceSpecs, eventSpecs, userCtorParamTypes,
            baseCtorArgIndices, ctorSpecs);
    }
#endif

    /// <summary>(dotnet:%define-class "Full.Name" &optional "Base.Type" field-specs attr-specs method-specs ctor-body property-specs interface-specs event-specs)
    /// Emit a named public class. Shapes: (fields) (attrs),
    /// (methods) (ctor-body: 1-arg Lisp fn called after base.ctor),
    /// (property-specs: list of ("Name" "TypeName") for auto-properties).
    /// method-spec accepts optional 5th element override-flag; when truthy,
    /// the method is emitted as an override of a matching base virtual method.
    /// 8th arg interface-specs is a list of fully qualified interface
    /// type names; each declared, and any method in method-specs whose
    /// name+signature matches an interface method is emitted as the implicit
    /// implementation of that slot.
    /// 9th arg event-specs is a list of ("Name" "DelegateTypeName"); each
    /// emits a private delegate field + public add_/remove_ accessors +
    /// EventBuilder. If a declared interface carries a matching add_/remove_
    /// slot, the accessors are wired up as implicit implementations.
    /// property-specs accepts optional 3rd element (notify-flag); when
    /// truthy, the setter additionally calls OnPropertyChanged with a
    /// PropertyChangedEventArgs carrying the property name. Requires a
    /// matching PropertyChanged event to be declared via event-specs.
    /// Returns the full name as a LispString on success.</summary>
    /// <summary>The message of a class-spec rejection, without the C# plumbing.
    /// ArgumentException appends "(Parameter 'fields')": the name of a C#
    /// parameter of a method the Lisp caller never wrote and cannot see. The text
    /// before it already says what is wrong with the spec.</summary>
    private static string ClassSpecMessage(ArgumentException ae)
    {
        var msg = ae.Message;
        if (ae.ParamName != null)
        {
            int at = msg.IndexOf($" (Parameter '{ae.ParamName}')", StringComparison.Ordinal);
            if (at >= 0) msg = msg.Substring(0, at);
        }
        return msg;
    }

    public static LispObject DotNetDefineClass(LispObject[] args)
    {
#if !DOTCL_EMIT
        // Defining a brand-new .NET type at runtime is inherently emit-based
        // (AssemblyBuilder/TypeBuilder); unavailable on the emit-free runtime.
        throw new LispErrorException(new LispProgramError(
            "DOTNET:%DEFINE-CLASS: defining .NET classes requires the emitting runtime (not available on this build)"));
#else
        if (args.Length < 1 || args.Length > 13)
            throw new LispErrorException(new LispProgramError(
                "DOTNET:%DEFINE-CLASS: requires 1-13 arguments (full-name &optional base-type-name field-specs attr-specs method-specs ctor-body property-specs interface-specs event-specs ctor-param-types base-ctor-arg-indices ctor-specs-list save-to-path)"));

        _libraryTypeNames = null;
        var s = ParseClassSpec(args);
        string fullName = s.FullName;

        // arg 12: save-to-path. Non-nil emits a saved, C#-referenceable facade
        // .dll (the dotcl->C# library path) instead of an in-process Run type.
        string? saveToPath = null;
        if (args.Length >= 13 && args[12] != Nil.Instance)
        {
            saveToPath = NameArg(args[12]);
        }

        try
        {
            var type = Emitter.DynamicClassBuilder.DefineMinimalClass(
                fullName, s.BaseType, s.Fields, s.Attributes, s.Methods, s.CtorBody,
                s.Properties, s.Interfaces, s.Events, s.CtorParamTypes,
                s.BaseCtorArgIndices, s.CtorSpecs, saveToPath);
            if (saveToPath != null)
                // Saved facade type: it lives in a persisted (unloadable) assembly
                // and is never instantiated in this process, so skip the CLOS/name
                // registration (which would map a Lisp name to an unusable type).
                // Return the full name as written into the .dll.
                return new LispString(type.FullName ?? fullName);
            // Register as CLOS class so class-of/type-of/find-class work for instances.
            EnsureDotNetTypeClass(type);
            // Register by uppercase name for resolution from Lisp symbols (e.g. Animal -> ANIMAL).
            _dotNetDynTypeByUpperName[type.Name] = type;
            if (type.FullName != null && type.FullName != type.Name)
                _dotNetDynTypeByUpperName[type.FullName] = type;
            return new LispString(type.FullName ?? fullName);
        }
        catch (ArgumentException ae)
        {
            throw new LispErrorException(new LispProgramError(
                $"DOTNET:%DEFINE-CLASS: {ClassSpecMessage(ae)}"));
        }
#endif
    }

    /// <summary>(dotnet:%register-class-handlers "Full.Name" &amp;optional ...)
    /// Takes the same positional arguments as dotnet:%define-class (a trailing
    /// save-to-path is ignored) but defines no type: it only installs the Lisp
    /// bodies under the dispatch keys the type's methods and constructors call
    /// with. This is how a saved facade assembly, emitted in another process and
    /// loaded here, reaches its Lisp bodies. It needs no emit, so it works on the
    /// emit-free runtime. Only the method specs (name, param types, body), the
    /// single ctor body and the ctor specs are read; the other slots may be
    /// anything %define-class accepts and are not resolved. Returns the full name.</summary>
    public static LispObject DotNetRegisterClassHandlers(LispObject[] a)
    {
        if (a.Length < 1 || a.Length > 13)
            throw new LispErrorException(new LispProgramError(
                "DOTNET:%REGISTER-CLASS-HANDLERS: requires 1-13 arguments (the dotnet:%define-class arguments)"));
        string fullName = NameArg(a[0]);
        var handlers = new List<(string, LispObject)>();

        List<Type> ParamTypes(LispObject list)
        {
            var types = new List<Type>();
            var cur = list;
            while (cur is Cons c)
            {
                types.Add(ResolveDotNetType(NameArg(c.Car)));
                cur = c.Cdr;
            }
            return types;
        }

        // arg 4: method specs (name return-type (param-types) lambda ...).
        if (a.Length >= 5)
        {
            var cur = a[4];
            while (cur is Cons c)
            {
                if (c.Car is not Cons spec || spec.Cdr is not Cons r1
                    || r1.Cdr is not Cons r2 || r2.Cdr is not Cons r3)
                    throw new LispErrorException(new LispTypeError(
                        "DOTNET:%REGISTER-CLASS-HANDLERS: each method spec must be a (name return-type (param-types) lambda) list",
                        c.Car));
                if (r3.Car is not LispFunction)
                    throw new LispErrorException(new LispTypeError(
                        "DOTNET:%REGISTER-CLASS-HANDLERS: method body must be a function", r3.Car));
                handlers.Add((Emitter.DynamicClassBuilder.MethodDispatchKey(
                    NameArg(spec.Car), ParamTypes(r2.Car)), r3.Car));
                cur = c.Cdr;
            }
        }

        // arg 5: single ctor body. The single-ctor path dispatches under the bare
        // ctor key whatever its parameter types are.
        if (a.Length >= 6 && a[5] != Nil.Instance)
        {
            if (a[5] is not LispFunction)
                throw new LispErrorException(new LispTypeError(
                    "DOTNET:%REGISTER-CLASS-HANDLERS: ctor-body must be a function", a[5]));
            handlers.Add((Emitter.DynamicClassBuilder.CtorKey, a[5]));
        }

        // arg 11: ctor specs (lambda param-types base-arg-indices); a NIL lambda
        // is a ctor that only forwards to base and dispatches nothing.
        if (a.Length >= 12)
        {
            var cur = a[11];
            while (cur is Cons c)
            {
                if (c.Car is not Cons spec)
                    throw new LispErrorException(new LispTypeError(
                        "DOTNET:%REGISTER-CLASS-HANDLERS: each ctor-spec must be a (lambda param-types base-arg-indices) list",
                        c.Car));
                if (spec.Car != Nil.Instance)
                {
                    if (spec.Car is not LispFunction)
                        throw new LispErrorException(new LispTypeError(
                            "DOTNET:%REGISTER-CLASS-HANDLERS: ctor-spec body must be a function or nil", spec.Car));
                    var types = spec.Cdr is Cons r1 ? ParamTypes(r1.Car) : new List<Type>();
                    handlers.Add((Emitter.DynamicClassBuilder.MethodDispatchKey(
                        Emitter.DynamicClassBuilder.CtorKey, types), spec.Car));
                }
                cur = c.Cdr;
            }
        }

        Emitter.DynamicClassBuilder.RegisterHandlers(fullName, handlers);
        return new LispString(fullName);
    }

    /// <summary>(dotnet:%save-library save-path assembly-name version member-spec-list)
    /// Emit a saved, C#-referenceable library .dll aggregating MANY types into
    /// one assembly (the aggregation unit a single %define-class cannot express).
    /// SAVE-PATH is where the .dll is written; ASSEMBLY-NAME is the library's
    /// simple name (what a C# consumer references); VERSION is a version string
    /// ("1.2.3.0") or nil. MEMBER-SPEC-LIST is a list of tagged specs, each
    /// (KIND DOC . rest) where KIND is a keyword and DOC is a type-level
    /// &lt;summary&gt; string (or nil) written to a sidecar &lt;name&gt;.xml. KIND is one of:
    ///   (:class full-name base fields attrs methods ctor-body properties
    ///           interfaces events ctor-param-types base-ctor-arg-indices ctor-specs);
    ///     the positional slots dotnet:%define-class takes (save-to-path omitted).
    ///       A method-spec may carry a 7th static-flag element (defun -> static).
    ///   (:enum full-name underlying-type-name (member-name value)...): a public
    ///       enum; underlying defaults to System.Int32 when nil.
    ///   (:constants full-name (member-name type-name value)...): a static holder
    ///       of public const fields.
    ///   (:struct full-name (field-name type-name)...): a public value type of
    ///       public fields.
    ///   (:interface full-name (method-name return-type-name (param-type-name...))...);
    ///       a public interface of abstract method signatures.
    ///   (:delegate full-name return-type-name (param-type-name...)): a public
    ///       delegate (callback) type of the given signature.
    ///   (:bake (defun name ...)...): functions compiled into the library. A
    ///       static method-spec whose body is NAME (a symbol, not a function)
    ///       calls it, and the library then needs no Lisp at run time.
    /// Unlike class facades, enums / const holders / structs / interfaces /
    /// delegates are pure metadata: standalone, needing no runtime/Lisp. Returns
    /// the save-path on success. The saved CLASS types are facades dispatching to
    /// Lisp bodies, so consuming their methods at runtime needs DotCL.Runtime +
    /// the Lisp loaded.</summary>
    public static LispObject DotNetSaveLibrary(LispObject[] args)
    {
#if !DOTCL_EMIT || !NET9_0_OR_GREATER
        // Saving a persisted, C#-referenceable assembly uses PersistedAssemblyBuilder,
        // which is .NET 9+ only; net8.0 / netstandard2.0 have no emit path here.
        throw new LispErrorException(new LispProgramError(
            "DOTNET:%SAVE-LIBRARY: emitting a .NET library requires the emitting runtime on .NET 9+ (not available on this build)"));
#else
        if (args.Length != 4)
            throw new LispErrorException(new LispProgramError(
                "DOTNET:%SAVE-LIBRARY: requires 4 arguments (save-path assembly-name version member-spec-list)"));

        static string Str(LispObject o) => NameArg(o);

        string savePath = Str(args[0]);
        string asmName = Str(args[1]);
        Version? version = null;
        if (args[2] != Nil.Instance)
        {
            string vstr = Str(args[2]);
            if (!Version.TryParse(vstr, out version))
                throw new LispErrorException(new LispError(
                    $"DOTNET:%SAVE-LIBRARY: invalid version string {vstr}"));
        }

        // Parse EVERY member BEFORE opening the library so a malformed spec fails
        // without leaving a half-written .dll on disk. Each member is (KIND . rest)
        // dispatched on the keyword tag.
        var classes = new List<ParsedClassSpec>();
        var enums = new List<(string FullName, Type Underlying, List<(string, object)> Members)>();
        var constHolders = new List<(string FullName, List<(string, Type, object)> Members)>();
        var structs = new List<(string FullName, List<(string, Type)> Fields)>();
        var interfaces = new List<(string FullName, List<(string, Type, List<Type>)> Methods)>();
        var delegates = new List<(string FullName, Type ReturnType, List<Type> ParamTypes)>();
        // (docCommentId, summary) for the sidecar XML doc. Each tagged member is
        // (KIND DOC . rest): DOC is a type-level <summary> string, or nil.
        var docs = new List<(string Id, string Summary)>();
        // (defun ...) forms compiled into the library itself (dotnet:library
        // functions named by a symbol).
        var bakeForms = new List<LispObject>();
        var conditionMaps = new List<(string Condition, string Class)>();

        var libraryTypeNames = new HashSet<string>(StringComparer.Ordinal);
        for (var pre = args[3]; pre is Cons pc0; pre = pc0.Cdr)
            if (pc0.Car is Cons ps && ps.Car is Symbol { Name: "CLASS" or "DELEGATE" }
                && ps.Cdr is Cons ps1 && ps1.Cdr is Cons ps2 && ps2.Car is LispString pname)
                libraryTypeNames.Add(pname.Value);
        _libraryTypeNames = libraryTypeNames;

        var cur = args[3];
        while (cur is Cons c)
        {
            if (c.Car is not Cons spec || spec.Car is not Symbol tagSym)
                throw new LispErrorException(new LispTypeError(
                    "DOTNET:%SAVE-LIBRARY: each member-spec must be a (KIND DOC . rest) list with a keyword KIND",
                    c.Car));
            // Element after the tag is the type-level doc summary (string or nil);
            // the kind-specific data follows.
            string? doc = (spec.Cdr is Cons dc && dc.Car is LispString ds) ? ds.Value : null;
            var rest = spec.Cdr is Cons rc ? rc.Cdr : Nil.Instance;
            string? memberFull = null;
            switch (tagSym.Name)
            {
                case "CLASS":
                {
                    var slots = new List<LispObject>();
                    var scur = rest;
                    while (scur is Cons sc) { slots.Add(sc.Car); scur = sc.Cdr; }
                    if (slots.Count < 1)
                        throw new LispErrorException(new LispProgramError(
                            "DOTNET:%SAVE-LIBRARY: a :class member needs at least a full-name"));
                    var parsed = ParseClassSpec(slots.ToArray());
                    classes.Add(parsed);
                    foreach (var dm in parsed.Methods ?? new())
                        if (dm.Doc != null)
                            docs.Add(("M:" + parsed.FullName + "." + dm.Name
                                      + (dm.ParamTypes.Count == 0 ? "" :
                                         "(" + string.Join(",", dm.ParamTypes.Select(DocParamTypeName)) + ")"),
                                      dm.Doc));
                    memberFull = parsed.FullName;
                    break;
                }
                case "MEMBERDOCS":
                {
                    // (:memberdocs nil full-name (kind name doc)...): documented
                    // fields ("F") and properties ("P") of a type.
                    string mdFull = Str(rest is Cons md0 ? md0.Car : Nil.Instance);
                    for (var dcur = rest is Cons md1 ? md1.Cdr : Nil.Instance; dcur is Cons dc2; dcur = dc2.Cdr)
                    {
                        if (dc2.Car is Cons { Car: LispString dk, Cdr: Cons { Car: LispString dn, Cdr: Cons { Car: LispString dd } } })
                            docs.Add(($"{dk.Value}:{mdFull}.{dn.Value}", dd.Value));
                    }
                    break;
                }
                case "CONDITIONMAP":
                {
                    // (:conditionmap nil class-full-name "CONDITION-NAME")
                    string cmClass = Str(rest is Cons cm0 ? cm0.Car : Nil.Instance);
                    string cmName = Str(rest is Cons cm1 && cm1.Cdr is Cons cm2 ? cm2.Car : Nil.Instance);
                    conditionMaps.Add((cmName, cmClass));
                    break;
                }
                case "BAKE":
                {
                    for (var bcur = rest; bcur is Cons bc; bcur = bc.Cdr)
                        bakeForms.Add(bc.Car);
                    break;
                }
                case "ENUM":
                {
                    string efull = Str(rest is Cons er0 ? er0.Car : Nil.Instance);
                    var underlyingObj = (rest is Cons er0b && er0b.Cdr is Cons er1) ? er1.Car : Nil.Instance;
                    Type underlying = underlyingObj == Nil.Instance
                        ? typeof(int) : ResolveDotNetType(Str(underlyingObj));
                    var members = new List<(string, object)>();
                    var mcur = (rest is Cons er0c && er0c.Cdr is Cons er1b) ? er1b.Cdr : Nil.Instance;
                    while (mcur is Cons mc)
                    {
                        if (mc.Car is not Cons mspec)
                            throw new LispErrorException(new LispTypeError(
                                "DOTNET:%SAVE-LIBRARY: each enum member must be a (name value) list", mc.Car));
                        string mname = Str(mspec.Car);
                        var mvalObj = mspec.Cdr is Cons mc2 ? mc2.Car : Nil.Instance;
                        var mval = LispToDotNet(mvalObj, underlying)
                            ?? throw new LispErrorException(new LispError(
                                $"DOTNET:%SAVE-LIBRARY: enum member {efull}.{mname} has no value"));
                        members.Add((mname, mval));
                        mcur = mc.Cdr;
                    }
                    enums.Add((efull, underlying, members));
                    memberFull = efull;
                    break;
                }
                case "CONSTANTS":
                {
                    string cfull = Str(rest is Cons cr0 ? cr0.Car : Nil.Instance);
                    var members = new List<(string, Type, object)>();
                    var mcur = rest is Cons cr0b ? cr0b.Cdr : Nil.Instance;
                    while (mcur is Cons mc)
                    {
                        if (mc.Car is not Cons mspec)
                            throw new LispErrorException(new LispTypeError(
                                "DOTNET:%SAVE-LIBRARY: each constant must be a (name type value) list", mc.Car));
                        string mname = Str(mspec.Car);
                        var mrest = mspec.Cdr;
                        var mtypeObj = mrest is Cons mr1 ? mr1.Car : Nil.Instance;
                        var mvalObj = (mrest is Cons mr1b && mr1b.Cdr is Cons mr2) ? mr2.Car : Nil.Instance;
                        Type mtype = ResolveDotNetType(Str(mtypeObj));
                        var mval = LispToDotNet(mvalObj, mtype)
                            ?? throw new LispErrorException(new LispError(
                                $"DOTNET:%SAVE-LIBRARY: constant {cfull}.{mname} has no value"));
                        members.Add((mname, mtype, mval));
                        mcur = mc.Cdr;
                    }
                    constHolders.Add((cfull, members));
                    memberFull = cfull;
                    break;
                }
                case "STRUCT":
                {
                    string sfull = Str(rest is Cons sr0 ? sr0.Car : Nil.Instance);
                    var sfields = new List<(string, Type)>();
                    var fcur = rest is Cons sr0b ? sr0b.Cdr : Nil.Instance;
                    while (fcur is Cons fc)
                    {
                        if (fc.Car is not Cons fspec)
                            throw new LispErrorException(new LispTypeError(
                                "DOTNET:%SAVE-LIBRARY: each struct field must be a (name type) list", fc.Car));
                        string fname = Str(fspec.Car);
                        var ftypeObj = fspec.Cdr is Cons fc2 ? fc2.Car : Nil.Instance;
                        sfields.Add((fname, ResolveDotNetType(Str(ftypeObj))));
                        fcur = fc.Cdr;
                    }
                    structs.Add((sfull, sfields));
                    memberFull = sfull;
                    break;
                }
                case "INTERFACE":
                {
                    string ifull = Str(rest is Cons ir0 ? ir0.Car : Nil.Instance);
                    var methods = new List<(string, Type, List<Type>)>();
                    var mcur = rest is Cons ir0b ? ir0b.Cdr : Nil.Instance;
                    while (mcur is Cons mc)
                    {
                        if (mc.Car is not Cons mspec)
                            throw new LispErrorException(new LispTypeError(
                                "DOTNET:%SAVE-LIBRARY: each interface method must be a (name return-type (param-types)) list", mc.Car));
                        string mname = Str(mspec.Car);
                        var mrest = mspec.Cdr;
                        var retObj = mrest is Cons ir1 ? ir1.Car : Nil.Instance;
                        string rname = Str(retObj);
                        Type rtype = rname == "System.Void" ? typeof(void) : ResolveDotNetType(rname);
                        var paramListObj = (mrest is Cons ir1b && ir1b.Cdr is Cons ir2) ? ir2.Car : Nil.Instance;
                        var ptypes = new List<Type>();
                        var pcur = paramListObj;
                        while (pcur is Cons pc) { ptypes.Add(ResolveDotNetType(Str(pc.Car))); pcur = pc.Cdr; }
                        methods.Add((mname, rtype, ptypes));
                        mcur = mc.Cdr;
                    }
                    interfaces.Add((ifull, methods));
                    memberFull = ifull;
                    break;
                }
                case "DELEGATE":
                {
                    string dfull = Str(rest is Cons dr0 ? dr0.Car : Nil.Instance);
                    var retObj = (rest is Cons dr0b && dr0b.Cdr is Cons dr1) ? dr1.Car : Nil.Instance;
                    string drname = Str(retObj);
                    Type drtype = drname == "System.Void" ? typeof(void) : ResolveDotNetType(drname);
                    var paramListObj = (rest is Cons dr0c && dr0c.Cdr is Cons dr1b && dr1b.Cdr is Cons dr2)
                        ? dr2.Car : Nil.Instance;
                    var dptypes = new List<Type>();
                    var pcur = paramListObj;
                    while (pcur is Cons pc) { dptypes.Add(ResolveDotNetType(Str(pc.Car))); pcur = pc.Cdr; }
                    delegates.Add((dfull, drtype, dptypes));
                    memberFull = dfull;
                    break;
                }
                default:
                    throw new LispErrorException(new LispError(
                        $"DOTNET:%SAVE-LIBRARY: unknown member kind :{tagSym.Name} (expected :class/:enum/:constants/:struct/:interface/:delegate)"));
            }
            if (doc != null && memberFull != null)
                docs.Add(("T:" + memberFull, doc));
            cur = c.Cdr;
        }

        _libraryTypeNames = null;

        if (classes.Count == 0 && enums.Count == 0 && constHolders.Count == 0
            && structs.Count == 0 && interfaces.Count == 0 && delegates.Count == 0)
            throw new LispErrorException(new LispProgramError(
                "DOTNET:%SAVE-LIBRARY: nothing to emit (member-spec-list is empty)"));

        CheckLibraryDelegates(classes, delegates);

        bool abi = false;
        try
        {
            Emitter.DynamicClassBuilder.LibraryBuilder lib;
            var bakedStatics = classes.SelectMany(k =>
                    (k.Methods ?? new()).Where(m => m.LispBody is Symbol)
                        .Select(m => ($"{k.FullName}.{m.Name}", (Symbol)m.LispBody))
                    .Concat((k.CtorSpecs ?? new()).Where(cs => cs.Body is Symbol)
                        .Select(cs => ($"{k.FullName} constructor", (Symbol)cs.Body!))))
                .ToList();
            if (bakeForms.Count > 0 || bakedStatics.Count > 0)
            {
                Emitter.LibraryAbiIL.Begin();
                abi = true;
                lib = Emitter.DynamicClassBuilder.BeginBakedLibrary(savePath, asmName, version,
                    out var fasl);
                BakeLibraryForms(lib, fasl, bakeForms, bakedStatics, asmName);
            }
            else
                lib = Emitter.DynamicClassBuilder.BeginLibrary(savePath, asmName, version);
            // Interfaces first so a :class implementing one can resolve it in-module.
            foreach (var it in interfaces)
                lib.AddInterface(it.FullName, it.Methods.Select(m =>
                    (m.Item1, m.Item2, (IReadOnlyList<Type>)m.Item3)).ToList());
            foreach (var dg in delegates)
                lib.AddDelegate(dg.FullName, dg.ReturnType, dg.ParamTypes);
            foreach (var s in classes)
                lib.AddClass(s.FullName, s.BaseType, s.Fields, s.Attributes, s.Methods,
                    s.CtorBody, s.Properties, s.Interfaces, s.Events, s.CtorParamTypes,
                    s.BaseCtorArgIndices, s.CtorSpecs);
            foreach (var e in enums)
                lib.AddEnum(e.FullName, e.Underlying, e.Members);
            foreach (var ch in constHolders)
                lib.AddConstants(ch.FullName, ch.Members);
            foreach (var st in structs)
                lib.AddStruct(st.FullName, st.Fields);
            foreach (var d in docs)
                lib.AddDoc(d.Id, d.Summary);
            foreach (var cm in conditionMaps)
                lib.AddConditionMap(cm.Condition, cm.Class);
            lib.Save();
            return new LispString(savePath);
        }
        catch (ArgumentException ae)
        {
            throw new LispErrorException(new LispProgramError(
                $"DOTNET:%SAVE-LIBRARY: {ClassSpecMessage(ae)}"));
        }
        catch (PlatformNotSupportedException pnse)
        {
            throw new LispErrorException(new LispError(
                $"DOTNET:%SAVE-LIBRARY: {pnse.Message}"));
        }
        finally
        {
            if (abi) Emitter.LibraryAbiIL.End();
        }
#endif
    }

#if DOTCL_EMIT && NET9_0_OR_GREATER
    /// <summary>
    /// A delegate crosses to Lisp as a function and back as a delegate, so its
    /// signature has to be one the marshalling can carry. The delegate types a
    /// compiled-in method takes or returns, and the types of the events of a
    /// class, are checked here, so the library build fails instead of the call.
    /// </summary>
    private static string DocParamTypeName(Type t)
    {
        var text = new System.Text.StringBuilder();
        AppendDocTypeName(text, t, true);
        return text.ToString();
    }

    private static void CheckLibraryDelegates(List<ParsedClassSpec> classes,
        List<(string FullName, Type ReturnType, List<Type> ParamTypes)> libraryDelegates)
    {
        static string? SignatureProblem(Type ret, IReadOnlyList<Type> ps)
        {
            static string? Bad(Type t, string what)
            {
                if (t.IsByRef) return $"{what} is passed by reference (ref, out or in)";
                if (t.IsPointer) return $"{what} is a pointer";
                if (t.IsByRefLike) return $"{what} is a ref struct ({t.Name})";
                return null;
            }
            for (int i = 0; i < ps.Count; i++)
                if (Bad(ps[i], $"parameter {i + 1}") is string r) return r;
            return Bad(ret, "the return value");
        }

        string? DelegateProblem(Type t, bool isReturn)
        {
            if (t is Emitter.DynamicClassBuilder.LibraryTypeRef lr)
            {
                foreach (var d in libraryDelegates)
                    if (d.FullName == lr.LibraryName) return SignatureProblem(d.ReturnType, d.ParamTypes);
                return null;
            }
            if (!typeof(Delegate).IsAssignableFrom(t)) return null;
            if (t == typeof(Delegate) || t == typeof(MulticastDelegate))
                return isReturn ? "a Lisp function cannot become a plain System.Delegate; name a delegate type such as System.Func`2[System.Int32,System.Int32]" : null;
            if (t.IsGenericTypeDefinition)
                return "it is an open generic type; give its type arguments, for example System.Func`2[System.Int32,System.Int32]";
            var inv = t.GetMethod("Invoke");
            if (inv == null) return "it has no Invoke method";
            return SignatureProblem(inv.ReturnType, inv.GetParameters().Select(p => p.ParameterType).ToArray());
        }

        var problems = new List<string>();
        void Check(string owner, string what, Type t, bool isReturn)
        {
            if (DelegateProblem(t, isReturn) is string reason)
                problems.Add($"{owner}: {what} has delegate type {(t is Emitter.DynamicClassBuilder.LibraryTypeRef ? t.FullName : t.ToString())}, which cannot be marshalled to Lisp: {reason}");
        }
        foreach (var k in classes)
        {
            foreach (var m in k.Methods ?? new())
            {
                if (m.LispBody is not Symbol) continue;
                for (int i = 0; i < m.ParamTypes.Count; i++)
                    Check($"{k.FullName}.{m.Name}", $"parameter {i + 1}", m.ParamTypes[i], false);
                Check($"{k.FullName}.{m.Name}", "the return value", m.ReturnType, true);
            }
            foreach (var (name, dt) in k.Events ?? new())
                Check($"{k.FullName} event {name}", "the event", dt, false);
        }
        if (problems.Count > 0)
            throw new LispErrorException(new LispProgramError(
                "DOTNET:%SAVE-LIBRARY: " + string.Join("; ", problems)));
    }

    /// <summary>
    /// Compile the (defun NAME ...) FORMS of a dotnet:library into its fasl.
    /// A body may call the library's own functions and the functions DotCL.Runtime
    /// itself provides, since a consumer has those and nothing else: no core, no
    /// Lisp source. A call to anything else is an error here rather than an
    /// undefined function in the consumer.
    /// </summary>
    private static void BakeLibraryForms(Emitter.DynamicClassBuilder.LibraryBuilder lib,
        Emitter.FaslAssembler fasl, List<LispObject> forms,
        List<(string Owner, Symbol Name)> statics, string asmName)
    {
        const string who = "DOTNET:LIBRARY";
        var defined = new HashSet<Symbol>();
        foreach (var f in forms)
        {
            if (f is not Cons fc || fc.Car is not Symbol op || op.Name != "DEFUN"
                || fc.Cdr is not Cons nc || nc.Car is not Symbol name
                || name.HomePackage == null)
                throw new LispErrorException(new LispProgramError(
                    $"{who}: only (defun <interned symbol> ...) can be compiled into a library, not {f}"));
            if (!defined.Add(name))
                throw new LispErrorException(new LispProgramError(
                    $"{who}: {name.HomePackage.Name}::{name.Name} is defined twice"));
        }
        var deniedUses = new List<string>();
        foreach (var f in forms)
            if (CoreShake.DeniedUse(((Cons)((Cons)f).Cdr).Cdr) is Symbol d)
                deniedUses.Add($"{((Cons)((Cons)f).Cdr).Car} uses {d.Name}: {CoreShake.DeniedReason(d, false)}");
        if (deniedUses.Count > 0)
            throw new LispErrorException(new LispProgramError(
                $"{who}: cannot compile into the library: " + string.Join("; ", deniedUses)));
        foreach (var (owner, fn) in statics)
            if (!defined.Contains(fn))
                throw new LispErrorException(new LispProgramError(
                    $"{who}: {owner} names {fn}, which the library does not define"));

        var packages = new List<Package>();
        void NotePackage(Package? p)
        {
            if (p == null || packages.Contains(p)) return;
            packages.Add(p);
        }
        foreach (var sym in defined) NotePackage(sym.HomePackage);

        // Core functions the bodies reach are compiled in too, each under a
        // name in a package of this library's own, so the core's definition
        // (when a core is loaded) is neither needed nor touched.
        LispObject sourceFiles;
        try { sourceFiles = DynamicBindings.Get(Startup.SymInPkg("*LIBRARY-SOURCE-FILES*", "DOTNET")); }
        catch (LispErrorException) { sourceFiles = Nil.Instance; }
        var shake = new CoreShake(asmName, defined, sourceFiles);

        var problems = new List<string>();
        var sinkSym = Startup.Sym("*XREF-SINK*");
        var sink = new LispFunction(a =>
        {
            var caller = a[0];
            for (var e = a[1]; e is Cons ec; e = ec.Cdr)
            {
                var callee = ec.Car;
                Symbol? cs = callee as Symbol;
                bool setf = false;
                if (cs == null && callee is Cons sc && sc.Cdr is Cons sc2 && sc2.Car is Symbol ss)
                { cs = ss; setf = true; }
                if (cs == null) continue;
                if (!setf && defined.Contains(cs)) continue;
                if (setf && (shake.IsPrivate(cs) || shake.IsBakedSetf(cs))) continue;
                var fn = setf ? cs.SetfFunction as LispFunction : cs._callee;
                string? denied = CoreShake.DeniedReason(cs, setf);
                if (denied == null && fn != null && fn is not GenericFunction
                    && IsRuntimeProvidedFunction(fn)) continue;
                var hp = cs.HomePackage?.Name ?? "";
                bool user = hp.Length > 0 && hp != "COMMON-LISP"
                    && !hp.StartsWith("DOTCL", StringComparison.Ordinal)
                    && !hp.StartsWith("DOTNET", StringComparison.Ordinal);
                string where = denied
                    ?? shake.DeclinedReason(callee)
                    ?? (fn is GenericFunction ? CoreShake.GenericFunctionReason : null)
                    ?? (user
                        ? shake.OutsideSourcesReason(callee)
                        : fn == null ? "it is not defined"
                        : "it is implemented in the Lisp core, which a consumer of the library does not load");
                problems.Add($"{shake.PathTo(caller)} calls {callee}: {where}");
            }
            return Nil.Instance;
        }, "%LIBRARY-XREF-SINK", 2);

        var compileFileModeSym = Startup.Sym("*COMPILE-FILE-MODE*");
        var renameSym = Startup.Sym("*CALL-RENAME-HOOK*");
        DynamicBindings.Push(compileFileModeSym, T.Instance);
        DynamicBindings.Push(sinkSym, sink);
        DynamicBindings.Push(renameSym, new LispFunction(a => shake.Rename(a[0]),
            "%LIBRARY-CALL-RENAME", 1));
        try
        {
            void Compile(LispObject f)
            {
                var instrs = CompileTopLevel(f);
                if (problems.Count > 0) return;
                fasl.AddTopLevelForm(instrs);
                fasl.FlushInitForms();
            }
            foreach (var f in forms) Compile(f);
            while (shake.Next() is LispObject coreDefun) Compile(coreDefun);
        }
        finally
        {
            DynamicBindings.Pop(renameSym);
            DynamicBindings.Pop(sinkSym);
            DynamicBindings.Pop(compileFileModeSym);
        }
        if (problems.Count > 0)
            throw new LispErrorException(new LispProgramError(
                $"{who}: cannot compile into the library: " + string.Join("; ", problems.Distinct())));

        foreach (var p in shake.ReferencedPackages) NotePackage(p);
        // A package is made before the packages that use it.
        var ordered = new List<Package>();
        var placing = new HashSet<Package>();
        void Place(Package p)
        {
            if (ordered.Contains(p) || !placing.Add(p)) return;
            foreach (var u in p.UseList)
                if (packages.Contains(u)) Place(u);
            ordered.Add(p);
        }
        foreach (var pkg in packages) Place(pkg);
        foreach (var pkg in ordered)
            lib.AddBakedPackage(pkg.Name, pkg.UseList.Select(u => u.Name).ToArray());
        DynamicBindings.Set(Startup.SymInPkg("*LIBRARY-CORE-FUNCTIONS*", "DOTNET"),
            Runtime.List(shake.Baked.ToArray()));
        DynamicBindings.Set(Startup.SymInPkg("*LIBRARY-SOURCE-FUNCTIONS*", "DOTNET"),
            Runtime.List(shake.BakedFromSources.ToArray()));
    }

    /// <summary>
    /// The core functions a dotnet:library body reaches, found by following
    /// the calls (and #' references) of each body as it is compiled. A core
    /// function written in Lisp in the core's cil-stdlib.lisp is recompiled
    /// from that source under a private name; one that cannot work without the
    /// rest of the core is left alone, and the library build then fails naming
    /// the reason and the chain of calls that reached it.
    /// </summary>
    private sealed class CoreShake
    {
        private static Dictionary<string, LispObject>? _sourceIndex;
        private static string? _sourceIndexError;

        private readonly HashSet<Symbol> _libraryDefined;
        private readonly string _privatePackageName;
        private Package? _privatePackage;
        private readonly Dictionary<string, LispObject> _renamed = new();
        private readonly Dictionary<Symbol, LispObject> _originalOf = new();
        private readonly Dictionary<string, string> _declined = new();
        private readonly Dictionary<string, LispObject> _parentOf = new();
        private readonly Queue<LispObject> _pending = new();
        private readonly HashSet<Package> _referenced = new();
        internal readonly List<LispObject> Baked = new();

        // The source files whose functions are compiled in when a body reaches
        // them (dotcl:build-library: its files, or an ASDF system and the
        // systems it depends on). Empty: only the library's own (:defun ...)s.
        private readonly HashSet<string> _sourceFiles = new(StringComparer.Ordinal);
        private readonly HashSet<Symbol> _bakedSetf = new();
        private readonly Dictionary<string, List<(int Line, LispObject Form)>> _fileForms = new();
        internal readonly List<LispObject> BakedFromSources = new();

        internal CoreShake(string asmName, HashSet<Symbol> libraryDefined, LispObject sourceFiles)
        {
            _libraryDefined = libraryDefined;
            _privatePackageName = asmName + "/CORE";
            for (var x = sourceFiles; x is Cons c; x = c.Cdr)
                if (c.Car is LispString ls) _sourceFiles.Add(NormalizeFile(ls.Value));
        }

        internal bool IsBakedSetf(Symbol s) => _bakedSetf.Contains(s);

        private static string NormalizeFile(string path)
        {
            var full = System.IO.Path.GetFullPath(path).Replace("\\", "/");
            // macOS: /var and /tmp are links into /private.
            if (full.StartsWith("/private/", StringComparison.Ordinal)) full = full.Substring(8);
            return OperatingSystem.IsWindows() ? full.ToUpperInvariant() : full;
        }

        /// <summary>Where NAME was last defined as a function, from the
        /// definition records LOAD and COMPILE-FILE keep.</summary>
        private static (string File, int Line)? FunctionDefinition(LispObject name)
        {
            for (var x = DefinitionSources(new[] { name }); x is Cons c; x = c.Cdr)
            {
                string? file = null; int line = 0; bool fn = false;
                for (var p = c.Car; p is Cons pc && pc.Cdr is Cons pv; p = pv.Cdr)
                {
                    var k = ((Symbol)pc.Car).Name;
                    if (k == "KIND") fn = pv.Car is Symbol { Name: "FUNCTION" };
                    else if (k == "FILE" && pv.Car is LispString f) file = f.Value;
                    else if (k == "LINE" && pv.Car is Fixnum n) line = (int)n.Value;
                }
                if (fn && file != null) return (file, line);
            }
            return null;
        }

        internal string OutsideSourcesReason(LispObject callee)
        {
            if (_sourceFiles.Count > 0 && FunctionDefinition(callee) is { } def)
                return $"it is defined in {def.File}, which is not one of the sources the library is built from";
            return _sourceFiles.Count > 0
                ? "it is not defined in the sources the library is built from (nor in the library with (:defun ...))"
                : "it is not part of the library (define it there with (:defun ...))";
        }

        /// <summary>The top-level forms of FILE with the line each starts on,
        /// read the way LOAD reads them: IN-PACKAGE forms change the package
        /// the following forms are read in.</summary>
        private List<(int Line, LispObject Form)> FileForms(string file)
        {
            if (_fileForms.TryGetValue(file, out var hit)) return hit;
            var forms = new List<(int, LispObject)>();
            var source = System.IO.File.ReadAllText(file);
            var tracking = new PositionTrackingReader(new System.IO.StringReader(source));
            var reader = new Reader(tracking) { LineSource = source };
            var stream = new LispStringInputStream(tracking, 0, source, source.Length);
            reader.LispStreamRef = stream;
            stream.CachedReader = reader;
            reader.AdoptStreamShareTables(stream);
            var pkgSym = Startup.Sym("*PACKAGE*");
            DynamicBindings.Push(pkgSym, Package.FindPackage("COMMON-LISP-USER")!);
            try
            {
                while (reader.TryRead(out var form))
                {
                    forms.Add((reader.LastFormLine, form));
                    if (form is Cons { Car: Symbol { Name: "IN-PACKAGE" } ip, Cdr: Cons { Car: var designator } }
                        && ip.HomePackage?.Name == "COMMON-LISP"
                        && Package.FindPackage(designator switch
                        {
                            LispString s => s.Value,
                            Symbol s => s.Name,
                            _ => "",
                        }) is Package p)
                        DynamicBindings.Set(pkgSym, p);
                }
            }
            finally
            {
                DynamicBindings.Pop(pkgSym);
            }
            _fileForms[file] = forms;
            return forms;
        }

        /// <summary>The (defun NAME ...) the top-level FORM is, holds or
        /// expands into.</summary>
        private static LispObject? FindDefun(LispObject form, LispObject name, int depth = 0)
        {
            if (depth > 32 || form is not Cons { Car: Symbol op } c) return null;
            bool cl = op.HomePackage?.Name == "COMMON-LISP";
            if (cl && op.Name == "DEFUN")
                return c.Cdr is Cons { Car: var n } && Equal(n, name) is not Nil ? form : null;
            if (cl && op.Name is "PROGN" or "LOCALLY" or "EVAL-WHEN")
            {
                for (var x = op.Name == "EVAL-WHEN" && c.Cdr is Cons ec ? ec.Cdr : c.Cdr; x is Cons xc; x = xc.Cdr)
                    if (FindDefun(xc.Car, name, depth + 1) is { } d) return d;
                return null;
            }
            // A defining macro expands to (EVAL-WHEN ... (EVAL 'FORM)).
            if (cl && op.Name == "EVAL"
                && c.Cdr is Cons { Car: Cons { Car: Symbol { Name: "QUOTE" }, Cdr: Cons { Car: var quoted } } })
                return FindDefun(quoted, name, depth + 1);
            if (cl && op.Name == "MACROLET" && c.Cdr is Cons { Car: var bindings } mc)
            {
                // A defun made by a local macro is compiled inside the same
                // MACROLET, since its body may use the local macros too.
                for (var x = mc.Cdr; x is Cons xc; x = xc.Cdr)
                    if (ExpandWithLocalMacros(bindings, xc.Car) is { } e
                        && FindDefun(e, name, depth + 1) is { } d)
                        return Runtime.List(op, bindings, d);
                return null;
            }
            if (cl || Runtime.MacroFunction(op) is not LispFunction) return null;
            LispObject expanded;
            try { expanded = MultipleValues.Primary(Runtime.Funcall(Startup.Sym("MACROEXPAND-1"), form)); }
            catch (Exception) { return null; }
            return ReferenceEquals(expanded, form) ? null : FindDefun(expanded, name, depth + 1);
        }

        /// <summary>FORM macroexpanded where the local macros BINDINGS are defined.</summary>
        private static LispObject? ExpandWithLocalMacros(LispObject bindings, LispObject form)
        {
            var env = Startup.Sym("&ENVIRONMENT");
            var e = new Symbol("ENV");
            var here = new Symbol("EXPAND-HERE");
            var macrolet = Startup.Sym("MACROLET");
            // (macrolet BINDINGS (macrolet ((here (&environment e) (list 'quote (macroexpand 'FORM e)))) (here)))
            var expander = Runtime.List(here, Runtime.List(env, e),
                Runtime.List(Startup.Sym("LIST"), Runtime.List(Startup.Sym("QUOTE"), Startup.Sym("QUOTE")),
                    Runtime.List(Startup.Sym("MACROEXPAND"), Runtime.List(Startup.Sym("QUOTE"), form), e)));
            var probe = Runtime.List(macrolet, bindings,
                Runtime.List(macrolet, Runtime.List(expander), Runtime.List(here)));
            try { return MultipleValues.Primary(Runtime.Eval(probe)); }
            catch (Exception) { return null; }
        }

        /// <summary>A function defined in the library's source files: compile
        /// its defun into the library under its own name. Returns why it
        /// cannot be, or null.</summary>
        private string? TakeFromSources(LispObject name, Symbol sym, bool setf, string key)
        {
            if (FunctionDefinition(name) is not { } def || !_sourceFiles.Contains(NormalizeFile(def.File)))
                return null;
            LispObject? defun = null;
            string? reason = null;
            try
            {
                // A definition nested in a top level form (a MACROLET body, say)
                // is recorded at its own line, inside the form that starts earlier.
                foreach (var (line, form) in FileForms(def.File))
                    if (line <= def.Line && FindDefun(form, name) is { } d) { defun = d; break; }
            }
            catch (Exception e) when (e is LispErrorException or System.IO.IOException)
            {
                reason = $"reading its source {def.File} failed: {e.Message}";
            }
            var caller = DynamicBindings.Get(Startup.Sym("*XREF-CALLER*"));
            if (caller is Symbol cs0 && _originalOf.TryGetValue(cs0, out var corig)) caller = corig;
            if (caller is not Nil && !_parentOf.ContainsKey(key)) _parentOf[key] = caller;
            if (reason == null && defun == null)
                reason = $"its definition at {def.File}:{def.Line} is not a top-level defun";
            var inner = defun;
            while (inner is Cons { Car: Symbol { Name: "MACROLET" }, Cdr: Cons { Cdr: Cons { Car: var wrapped } } })
                inner = wrapped;
            var body = inner is Cons dc && dc.Cdr is Cons dn ? dn.Cdr : Nil.Instance;
            if (reason == null && DeniedUse(body) is Symbol denied)
                reason = $"it uses {denied.Name}, which needs the compiler and the package state of the core at run time";
            if (reason == null && FirstSpecial(body) is Symbol special)
                reason = $"it reads the special variable {special}, whose global state a library does not carry";
            if (reason != null)
            {
                _declined[key] = reason;
                return reason;
            }
            if (setf) _bakedSetf.Add(sym); else _libraryDefined.Add(sym);
            BakedFromSources.Add(name);
            NoteReferencedPackages(defun!);
            _pending.Enqueue(defun!);
            return null;
        }

        internal IEnumerable<Package> ReferencedPackages => _referenced;

        internal bool IsPrivate(Symbol s) => _privatePackage != null && s.HomePackage == _privatePackage;

        private static string Key(LispObject name) => name switch
        {
            Symbol s => (s.HomePackage?.Name ?? "#") + "::" + s.Name,
            Cons { Cdr: Cons { Car: Symbol s } } => "(SETF " + (s.HomePackage?.Name ?? "#") + "::" + s.Name + ")",
            _ => name.ToString() ?? "",
        };

        internal const string GenericFunctionReason =
            "it is a generic function, whose methods and dispatch live in the core";

        internal string? DeclinedReason(LispObject callee) =>
            _declined.TryGetValue(Key(callee), out var r) ? r : null;

        private static readonly HashSet<string> Denied = new()
        {
            "EVAL", "COMPILE", "COMPILE-FILE", "LOAD", "INTERN", "REQUIRE",
            "MACROEXPAND", "MACROEXPAND-1",
        };

        internal static string? DeniedReason(Symbol s, bool setf)
        {
            if (setf || s.HomePackage?.Name != "COMMON-LISP" || !Denied.Contains(s.Name)) return null;
            return "it needs the compiler and the package state of the core at run time";
        }

        /// <summary>The chain of calls from a library function to NAME.</summary>
        internal string PathTo(LispObject name)
        {
            if (name is Symbol s && _originalOf.TryGetValue(s, out var orig)) name = orig;
            var chain = new List<string> { name.ToString() ?? "" };
            var seen = new HashSet<string> { Key(name) };
            while (_parentOf.TryGetValue(Key(name), out var parent) && seen.Add(Key(parent)))
            {
                chain.Add(parent.ToString() ?? "");
                name = parent;
            }
            chain.Reverse();
            return string.Join(" -> ", chain);
        }

        internal LispObject Rename(LispObject name)
        {
            var key = Key(name);
            if (_renamed.TryGetValue(key, out var hit)) return hit;
            if (_declined.ContainsKey(key)) return Nil.Instance;
            Symbol? sym = name as Symbol;
            bool setf = false;
            if (sym == null && name is Cons { Car: Symbol { Name: "SETF" }, Cdr: Cons { Car: Symbol ss } })
            { sym = ss; setf = true; }
            if (sym == null || sym.HomePackage == null) return Nil.Instance;
            if (!setf && _libraryDefined.Contains(sym)) return Nil.Instance;
            if (IsPrivate(sym) || (setf && _bakedSetf.Contains(sym))) return Nil.Instance;
            var fn = setf ? sym.SetfFunction as LispFunction : sym._callee;
            if (fn == null || fn is GenericFunction || IsRuntimeProvidedFunction(fn)) return Nil.Instance;
            if (DeniedReason(sym, setf) != null) return Nil.Instance;
            var hp = sym.HomePackage.Name;
            if (hp != "COMMON-LISP" && !hp.StartsWith("DOTCL", StringComparison.Ordinal))
            {
                if (_sourceFiles.Count > 0) TakeFromSources(name, sym, setf, key);
                return Nil.Instance;
            }

            string? reason = null;
            LispObject? source = null;
            if (SourceIndex() is not { } index)
                reason = "it is implemented in the Lisp core, and the core's source to compile it from cannot be used: " + _sourceIndexError;
            else if (!index.TryGetValue(key, out source))
                reason = "it is implemented in the Lisp core outside the functions a library can take a copy of (cil-stdlib.lisp)";
            else if (DeniedUse(((Cons)((Cons)source).Cdr).Cdr) is Symbol denied)
                reason = $"it uses {denied.Name}, which needs the compiler and the package state of the core at run time";
            else if (FirstSpecial(((Cons)((Cons)source).Cdr).Cdr) is Symbol special)
                reason = $"it reads the special variable {special}, whose global state a library does not carry";

            var caller = DynamicBindings.Get(Startup.Sym("*XREF-CALLER*"));
            if (caller is Symbol cs0 && _originalOf.TryGetValue(cs0, out var corig)) caller = corig;
            if (caller is not Nil && !_parentOf.ContainsKey(key)) _parentOf[key] = caller;

            if (reason != null)
            {
                _declined[key] = reason;
                return Nil.Instance;
            }

            var privName = setf ? "(SETF " + hp + ":" + sym.Name + ")" : hp + ":" + sym.Name;
            if (_privatePackage == null)
            {
                _privatePackage = Package.FindPackage(_privatePackageName) ?? new Package(_privatePackageName);
                _referenced.Add(_privatePackage);
            }
            var (priv, _) = _privatePackage.Intern(privName);
            _originalOf[priv] = name;
            if (!setf) _libraryDefined.Add(priv);
            LispObject privFn = setf ? Runtime.List(((Cons)name).Car, priv) : priv;
            _renamed[key] = privFn;
            Baked.Add(name);
            NoteReferencedPackages(source!);
            // (defun NAME lambda-list . body) under the private name.
            var rest = ((Cons)((Cons)source!).Cdr).Cdr;
            _pending.Enqueue(new Cons(((Cons)source).Car, new Cons(privFn, rest)));
            return privFn;
        }

        internal LispObject? Next() => _pending.Count > 0 ? WithoutDocstring(_pending.Dequeue()) : null;

        /// <summary>FORM, a (DEFUN name lambda-list ...), without its docstring. A
        /// defun with a docstring is compiled to a call of #'(SETF DOCUMENTATION)
        /// after the definition, and that is a function of the core: a library
        /// takes the body of a core function and runs with DotCL.Runtime alone, so
        /// the copy cannot have it. A copy has no use for the text either.</summary>
        private static LispObject WithoutDocstring(LispObject form)
        {
            if (form is Cons { Car: Symbol { Name: "DEFUN" }, Cdr: Cons { Cdr: Cons { Cdr: Cons rest } head } } defun
                && rest is { Car: LispString, Cdr: Cons more })
            {
                // (defun name lambda-list DOC . body) -> (defun name lambda-list . body)
                var nameCell = (Cons)defun.Cdr;
                var lambdaCell = (Cons)nameCell.Cdr;
                return new Cons(defun.Car, new Cons(nameCell.Car, new Cons(lambdaCell.Car, more)));
            }
            return form;
        }

        private void NoteReferencedPackages(LispObject form)
        {
            var seen = new HashSet<LispObject>(ReferenceEqualityComparer.Instance);
            void Walk(LispObject x)
            {
                while (x is Cons c && seen.Add(c)) { Walk(c.Car); x = c.Cdr; }
                if (x is Symbol s && s.HomePackage is Package p
                    && p.Name is not ("KEYWORD" or "COMMON-LISP"))
                    _referenced.Add(p);
            }
            Walk(form);
        }

        /// <summary>A denied CL function FORM calls or takes as #'.</summary>
        internal static Symbol? DeniedUse(LispObject form)
        {
            var seen = new HashSet<LispObject>(ReferenceEqualityComparer.Instance);
            Symbol? found = null;
            void Walk(LispObject x)
            {
                if (x is Cons { Car: Symbol op } oc && DeniedReason(op, false) != null)
                { found = op; return; }
                // Binding lists name variables and local functions, not calls.
                if (x is Cons { Car: Symbol bop, Cdr: Cons { Car: var bindings } after }
                    && bop.HomePackage?.Name == "COMMON-LISP"
                    && bop.Name is "LET" or "LET*" or "FLET" or "LABELS" or "MACROLET")
                {
                    bool fns = bop.Name is not ("LET" or "LET*");
                    for (var b = bindings; found == null && b is Cons bc; b = bc.Cdr)
                        if (bc.Car is Cons binding && binding.Cdr is Cons init)
                            Walk(fns ? init.Cdr : init);
                    x = after.Cdr;
                }
                if (x is Cons { Car: Symbol { Name: "FUNCTION" } fop, Cdr: Cons { Car: Symbol fs } }
                    && fop.HomePackage?.Name == "COMMON-LISP" && DeniedReason(fs, false) != null)
                { found = fs; return; }
                while (found == null && x is Cons c && seen.Add(c)) { Walk(c.Car); x = c.Cdr; }
            }
            Walk(form);
            return found;
        }

        private static Symbol? FirstSpecial(LispObject form)
        {
            var seen = new HashSet<LispObject>(ReferenceEqualityComparer.Instance);
            Symbol? found = null;
            void Walk(LispObject x)
            {
                if (x is Cons { Car: Symbol { Name: "QUOTE" or "FUNCTION" } q }
                    && q.HomePackage?.Name == "COMMON-LISP")
                    return;
                // An operator's name is not a variable reference.
                if (x is Cons head && head.Car is Symbol) x = head.Cdr;
                while (found == null && x is Cons c && seen.Add(c)) { Walk(c.Car); x = c.Cdr; }
                if (found == null && x is Symbol s && s.IsSpecial && !s.IsConstant
                    && s.HomePackage?.Name != "KEYWORD")
                    found = s;
            }
            Walk(form);
            return found;
        }

        // The core was compiled with unqualified calls bound at the call site
        // to whichever package defines the name. Reading its source back
        // interns such a name afresh in DOTCL.CIL-COMPILER, without a function;
        // point it at the DOTCL-INTERNAL / DOTCL function the core calls.
        private static LispObject Bridge(LispObject x, Package src)
        {
            if (x is Cons c)
            {
                var car = Bridge(c.Car, src);
                var cdr = Bridge(c.Cdr, src);
                return ReferenceEquals(car, c.Car) && ReferenceEquals(cdr, c.Cdr) ? c : new Cons(car, cdr);
            }
            if (x is Symbol s && s.HomePackage == src && !s.IsFBound)
                foreach (var name in new[] { "DOTCL-INTERNAL", "DOTCL" })
                    if (Package.FindPackage(name) is Package p
                        && p.FindSymbol(s.Name) is var (t, st) && st != SymbolStatus.None && t.IsFBound)
                        return t;
            return x;
        }

        /// <summary>The core's top-level (defun ...) forms by name, read once
        /// from the cil-stdlib.lisp beside the loaded core.</summary>
        private static Dictionary<string, LispObject>? SourceIndex()
        {
            if (_sourceIndex != null || _sourceIndexError != null) return _sourceIndex;
            var dir = Startup.CorePath != null
                ? System.IO.Path.GetDirectoryName(System.IO.Path.GetFullPath(Startup.CorePath))
                : null;
            var path = dir != null ? System.IO.Path.Combine(dir, "cil-stdlib.lisp") : null;
            if (path == null || !System.IO.File.Exists(path))
            {
                _sourceIndexError = path == null ? "no core is loaded" : $"{path} does not exist";
                return null;
            }
            var stamp = System.IO.Path.Combine(dir!, "cil-stdlib.generation");
            if (System.IO.File.Exists(stamp))
            {
                var theirs = System.IO.File.ReadAllText(stamp).Trim();
                var mine = Startup.CoreGeneration();
                if (mine != null && theirs != mine)
                {
                    _sourceIndexError = $"{path} is from core generation {theirs}, but the loaded core is {mine}";
                    return null;
                }
            }
            var pkg = Package.FindPackage("DOTCL.CIL-COMPILER");
            if (pkg == null) { _sourceIndexError = "package DOTCL.CIL-COMPILER does not exist"; return null; }
            var index = new Dictionary<string, LispObject>();
            void Add(LispObject form)
            {
                if (form is not Cons c || c.Car is not Symbol op) return;
                switch (op.Name)
                {
                    case "DEFUN" when op.HomePackage?.Name == "COMMON-LISP":
                        if (c.Cdr is Cons nc && nc.Cdr is Cons) index[Key(nc.Car)] = Bridge(form, pkg);
                        break;
                    case "PROGN" when op.HomePackage?.Name == "COMMON-LISP":
                        for (var x = c.Cdr; x is Cons xc; x = xc.Cdr) Add(xc.Car);
                        break;
                    case "EVAL-WHEN" when op.HomePackage?.Name == "COMMON-LISP":
                        if (c.Cdr is Cons ec)
                            for (var x = ec.Cdr; x is Cons xc; x = xc.Cdr) Add(xc.Car);
                        break;
                }
            }
            DynamicBindings.Push(Startup.Sym("*PACKAGE*"), pkg);
            try
            {
                using var text = new System.IO.StreamReader(path);
                var reader = new Reader(text);
                while (reader.TryRead(out var form)) Add(form);
            }
            catch (LispErrorException e)
            {
                _sourceIndexError = $"reading {path} failed: {e.Message}";
                return null;
            }
            finally
            {
                DynamicBindings.Pop(Startup.Sym("*PACKAGE*"));
            }
            return _sourceIndex = index;
        }
    }

    /// <summary>True when FN's code is in DotCL.Runtime itself, so it exists in a
    /// process that has initialized the runtime without loading a core.</summary>
    private static bool IsRuntimeProvidedFunction(LispFunction fn)
    {
        // A compiled function of no arguments is entered through its 0-arity
        // delegate; its general entry is the runtime's adapter.
        var m = fn.TailDirect0 is { } f0 ? f0.Method : fn.GetJitDelegate().Delegate.Method;
        return m.DeclaringType != null && m.DeclaringType.Assembly == typeof(Runtime).Assembly
               && m.DeclaringType != typeof(LispFunction);
    }
#endif

#if DOTCL_EMIT
    // Cache: (selfType, methodName, paramTypeSig) -> DynamicMethod for non-virtual base call.
    private static System.Collections.Concurrent.ConcurrentDictionary<(Type, string, string), System.Reflection.Emit.DynamicMethod>? _lz__baseCallCache;
    private static System.Collections.Concurrent.ConcurrentDictionary<(Type, string, string), System.Reflection.Emit.DynamicMethod> _baseCallCache => System.Threading.Volatile.Read(ref _lz__baseCallCache) ?? System.Threading.Interlocked.CompareExchange(ref _lz__baseCallCache, new(), null) ?? _lz__baseCallCache!;
#endif

    /// <summary>(dotnet:call-base self "Method" &rest args)
    /// Call the base class implementation of a virtual method non-virtually
    /// (equivalent to C# base.Method(args)). self must be a dotcl-defined class
    /// instance; base type is self.GetType().BaseType. Requires the emitting runtime
    /// (emits a non-virtual call thunk via DynamicMethod).</summary>
    public static LispObject DotNetCallBase(LispObject[] args)
    {
#if !DOTCL_EMIT
        throw new LispErrorException(new LispProgramError(
            "DOTNET:CALL-BASE: requires the emitting runtime (not available on this build)"));
#else
        if (args.Length < 2)
            throw new LispErrorException(new LispProgramError(
                "DOTNET:CALL-BASE: requires at least 2 arguments (self method-name &rest args)"));
        if (args[0] is not LispDotNetObject dno)
            throw new LispErrorException(new LispTypeError(
                "DOTNET:CALL-BASE: first argument must be a .NET object", args[0]));

        var target    = dno.Value;
        var selfType  = target.GetType();
        var baseType  = selfType.BaseType
            ?? throw new LispErrorException(new LispError(
                $"DOTNET:CALL-BASE: {selfType.FullName} has no base type"));
        string methodName = NameArg(args[1]);
        var callArgs  = LispArgsToDotNetGeneric(args.Skip(2).ToArray());

        // Find best-matching method on base type by name + arg count.
        var candidates = baseType.GetMethods(
            System.Reflection.BindingFlags.Public | System.Reflection.BindingFlags.NonPublic | System.Reflection.BindingFlags.Instance)
            .Where(m => m.Name == methodName && m.GetParameters().Length == callArgs.Length)
            .ToArray();
        if (candidates.Length == 0)
            throw new LispErrorException(new LispError(
                $"DOTNET:CALL-BASE: no method {baseType.Name}.{methodName} with {callArgs.Length} args"));
        var baseMethod = candidates[0];
        var paramInfos = baseMethod.GetParameters();

        // Convert args to expected parameter types.
        var convertedArgs = new object?[callArgs.Length];
        for (int i = 0; i < callArgs.Length; i++)
            convertedArgs[i] = callArgs[i] == null ? null
                : Convert.ChangeType(callArgs[i], paramInfos[i].ParameterType,
                    System.Globalization.CultureInfo.InvariantCulture);

        // Get or create a DynamicMethod that emits `call` (non-virtual) to baseMethod.
        var sig = string.Join(",", paramInfos.Select(p => p.ParameterType.FullName));
        var dm = _baseCallCache.GetOrAdd((selfType, methodName, sig), _ =>
        {
            var pTypes   = new[] { selfType }.Concat(paramInfos.Select(p => p.ParameterType)).ToArray();
            var dynMethod = new System.Reflection.Emit.DynamicMethod(
                "__base_" + methodName, baseMethod.ReturnType, pTypes, selfType, skipVisibility: true);
            var il = dynMethod.GetILGenerator();
            il.Emit(System.Reflection.Emit.OpCodes.Ldarg_0);
            for (int i = 0; i < paramInfos.Length; i++)
                il.Emit(System.Reflection.Emit.OpCodes.Ldarg, i + 1);
            il.Emit(System.Reflection.Emit.OpCodes.Call, baseMethod);
            il.Emit(System.Reflection.Emit.OpCodes.Ret);
            return dynMethod;
        });

        var allArgs = new object?[] { target }.Concat(convertedArgs).ToArray();
        var result  = dm.Invoke(null, allArgs);
        return DotNetToLisp(result);
#endif
    }

    public static LispObject DotNetBox(LispObject[] args)
    {
        if (args.Length != 2)
            throw new LispErrorException(new LispProgramError(
                "DOTNET:BOX: requires 2 arguments (value type-name)"));

        string typeName = NameArg(args[1]);
        var type = ResolveDotNetType(typeName);
        var converted = LispToDotNet(args[0], type);
        return new LispDotNetBoxed(converted!, type);
    }

    /// <summary>
    /// <lispdoc>(dotnet:hint-type obj) -- For a value produced by dotnet:box, return its hint type (the user-supplied static type used to choose overloads) as a System.Type. Returns NIL for any object that carries no hint (an ordinary .NET object, or a non-.NET value). Use dotnet:object-type for the actual runtime type. (#31)</lispdoc>
    /// Return the static hint type of a LispDotNetBoxed value (the type given to
    /// dotnet:box, used for overload resolution), or NIL when OBJ carries no hint.
    /// </summary>
    [LispDoc("DOTNET:HINT-TYPE")]
    public static LispObject DotNetHintType(LispObject arg)
        => arg is LispDotNetBoxed boxed ? new LispDotNetObject(boxed.HintType) : Nil.Instance;

    /// <summary>
    /// <lispdoc>(dotnet:exception-type condition) -- For a condition that wraps a raw .NET exception (e.g. caught in handler-case), return the original CLR exception System.Type. Returns NIL for an ordinary Lisp condition. Use with dotnet:exception-typep / dotnet:handler-bind to dispatch on specific .NET exception types. (dotcl/dotcl#45)</lispdoc>
    /// </summary>
    [LispDoc("DOTNET:EXCEPTION-TYPE")]
    public static LispObject DotNetExceptionType(LispObject arg)
        => arg is LispCondition lc && lc.ClrExceptionType is Type ct
            ? new LispDotNetObject(ct) : Nil.Instance;

    /// <summary>
    /// <lispdoc>(dotnet:exception-object condition) -- For a condition that wraps a raw .NET exception, return the exception instance itself as a .NET object, so a handler can read detail the message loses: type-specific properties (e.g. SocketException.SocketErrorCode) or the InnerException chain (e.g. the SocketException inside the IOException a stream read timeout raises). Returns NIL for an ordinary Lisp condition.</lispdoc>
    /// </summary>
    [LispDoc("DOTNET:EXCEPTION-OBJECT")]
    public static LispObject DotNetExceptionObject(LispObject arg)
        => arg is LispCondition lc && lc.ClrException is Exception ex
            ? new LispDotNetObject(ex) : Nil.Instance;

    /// <summary>
    /// <lispdoc>(dotnet:exception-typep condition type) -- Return T if CONDITION wraps a raw .NET exception whose CLR type is TYPE or a subtype of it (Type.IsAssignableFrom), else NIL. TYPE is a type-name string/symbol or System.Type. This is the matcher dotnet:handler-bind uses. (dotcl/dotcl#45)</lispdoc>
    /// </summary>
    [LispDoc("DOTNET:EXCEPTION-TYPEP")]
    public static LispObject DotNetExceptionTypep(LispObject condition, LispObject typeName)
    {
        if (condition is LispCondition lc && lc.ClrExceptionType is Type ct)
        {
            var want = ResolveElementTypeArg(typeName);
            return want.IsAssignableFrom(ct) ? T.Instance : Nil.Instance;
        }
        return Nil.Instance;
    }

    /// <summary>
    /// <lispdoc>(dotnet:make-generic-type open-type type-args-list) -- Construct a closed generic System.Type from an open generic type definition and a Lisp list of type-argument names. open-type is the open definition name, with or without the CLR backtick-arity suffix (e.g. "System.Collections.Generic.Dictionary`2" or just "System.Collections.Generic.Dictionary"; the arity is inferred from the type-args list). The result is a System.Type usable with dotnet:new, dotnet:static-generic type args, etc. Example: (dotnet:make-generic-type "System.Collections.Generic.Dictionary" '("System.String" "System.Int32")). (dotcl/dotcl#45)</lispdoc>
    /// </summary>
    [LispDoc("DOTNET:MAKE-GENERIC-TYPE")]
    public static LispObject DotNetMakeGenericType(LispObject[] args)
    {
        if (args.Length != 2)
            throw new LispErrorException(new LispProgramError(
                "DOTNET:MAKE-GENERIC-TYPE: requires open-type and type-args-list"));

        // Parse the type-args list. Each element is a type-name string/symbol OR an
        // already-resolved System.Type: the latter is what makes nesting composable:
        // (make-generic-type "System.Action" (list (make-generic-type "...Task" ...)))
        // instead of spelling the whole assembly-qualified name by hand.
        var typeArgForms = new System.Collections.Generic.List<LispObject>();
        var cursor = args[1];
        while (cursor is Cons c)
        {
            typeArgForms.Add(c.Car);
            cursor = c.Cdr;
        }
        if (typeArgForms.Count == 0)
            throw new LispErrorException(new LispProgramError(
                "DOTNET:MAKE-GENERIC-TYPE: type-args-list must be a non-empty list of type names"));

        // Resolve the open generic definition. It may already be a System.Type (an open
        // generic definition); otherwise accept the name with an explicit backtick-arity
        // (Dictionary`2) or without (infer arity from the args).
        Type? openType;
        string openName;
        if (args[0] is LispDotNetObject odno && odno.Value is Type ot)
        {
            openType = ot;
            openName = ot.FullName ?? ot.Name;
        }
        else
        {
            openName = NameArg(args[0]);
            openType = TryResolveDotNetType(openName);
            if ((openType == null || !openType.IsGenericTypeDefinition) && !openName.Contains('`'))
                openType = TryResolveDotNetType($"{openName}`{typeArgForms.Count}");
        }
        if (openType == null)
            throw new LispErrorException(new LispError(
                $"DOTNET:MAKE-GENERIC-TYPE: cannot resolve open generic type {openName}"));
        if (!openType.IsGenericTypeDefinition)
            throw new LispErrorException(new LispError(
                $"DOTNET:MAKE-GENERIC-TYPE: {openType.FullName} is not an open generic type definition"));
        if (openType.GetGenericArguments().Length != typeArgForms.Count)
            throw new LispErrorException(new LispError(
                $"DOTNET:MAKE-GENERIC-TYPE: {openType.FullName} expects " +
                $"{openType.GetGenericArguments().Length} type arg(s), got {typeArgForms.Count}"));

        var typeArgs = typeArgForms.Select(ResolveElementTypeArg).ToArray();
        try
        {
            return new LispDotNetObject(openType.MakeGenericType(typeArgs));
        }
        catch (Exception e)
        {
            throw new LispErrorException(new LispError(
                $"DOTNET:MAKE-GENERIC-TYPE {openType.FullName}: MakeGenericType failed: {e.Message}"));
        }
    }

    /// <summary>
    /// <lispdoc>(dotnet:enum-or enum-type &amp;rest members) -- Combine [Flags] enum members with bitwise OR and return the resulting enum value. enum-type is a type-name string/symbol or System.Type. Each member is a member-name string/symbol (Enum.Parse, case-insensitive), an integer, or an existing enum value of the type. e.g. (dotnet:enum-or "System.IO.FileAccess" "Read" "Write"). (dotcl/dotcl#45)</lispdoc>
    /// </summary>
    [LispDoc("DOTNET:ENUM-OR")]
    public static LispObject DotNetEnumOr(LispObject[] args)
    {
        if (args.Length < 2)
            throw new LispErrorException(new LispProgramError(
                "DOTNET:ENUM-OR: requires enum-type and at least one member"));
        var type = ResolveElementTypeArg(args[0]);
        if (!type.IsEnum)
            throw new LispErrorException(new LispTypeError(
                $"DOTNET:ENUM-OR: {type.FullName} is not an enum type", args[0]));
        long acc = 0;
        for (int i = 1; i < args.Length; i++)
        {
            switch (args[i])
            {
                case Fixnum fx: acc |= fx.Value; break;
                case LispDotNetObject dno when dno.Value.GetType() == type:
                    acc |= Convert.ToInt64(dno.Value); break;
                default:
                    string name = NameArg(args[i]);
                    object parsed;
                    try { parsed = Enum.Parse(type, name, ignoreCase: true); }
                    catch (Exception e)
                    {
                        throw new LispErrorException(new LispError(
                            $"DOTNET:ENUM-OR: {name} is not a member of {type.FullName}: {e.Message}"));
                    }
                    acc |= Convert.ToInt64(parsed);
                    break;
            }
        }
        return DotNetToLisp(Enum.ToObject(type, acc));
    }

    /// <summary>
    /// <lispdoc>(dotnet:is-instance-of obj type) -- Return T if OBJ is an instance of TYPE, else NIL. TYPE is a type-name string/symbol or a resolved System.Type. OBJ may be a wrapped .NET object or a plain Lisp value (marshalled to its natural .NET type first, e.g. a string tests against System.String). Replaces manual Type.IsAssignableFrom checks. (dotcl/dotcl#45)</lispdoc>
    /// </summary>
    [LispDoc("DOTNET:IS-INSTANCE-OF")]
    public static LispObject DotNetIsInstanceOf(LispObject[] args)
    {
        if (args.Length != 2)
            throw new LispErrorException(new LispProgramError(
                "DOTNET:IS-INSTANCE-OF: requires 2 arguments (object type)"));
        var type = ResolveElementTypeArg(args[1]);
        var val  = LispToDotNetGeneric(args[0]);
        return (val != null && type.IsInstanceOfType(val)) ? T.Instance : Nil.Instance;
    }

    /// <summary>
    /// <lispdoc>(dotnet:cast obj type) -- Reference cast: verify OBJ is an instance of TYPE (signalling an error if not, like a C# cast) and return it re-wrapped carrying TYPE as its static hint, so subsequent dotnet:invoke / dotnet:new overload resolution treats it as TYPE (e.g. upcast to a base class or interface). TYPE is a type-name string/symbol or a System.Type. For value-type conversions use dotnet:box instead. (dotcl/dotcl#45)</lispdoc>
    /// </summary>
    [LispDoc("DOTNET:CAST")]
    public static LispObject DotNetCast(LispObject[] args)
    {
        if (args.Length != 2)
            throw new LispErrorException(new LispProgramError(
                "DOTNET:CAST: requires 2 arguments (object type)"));
        var type = ResolveElementTypeArg(args[1]);
        var val  = LispToDotNetGeneric(args[0]);
        if (val == null)
            throw new LispErrorException(new LispError("DOTNET:CAST: cannot cast NIL/null"));
        if (!type.IsInstanceOfType(val))
            throw new LispErrorException(new LispError(
                $"DOTNET:CAST: {val.GetType().FullName} is not an instance of {type.FullName}"));
        return new LispDotNetBoxed(val, type);
    }

    /// <summary>
    /// <lispdoc>(dotnet:object-type obj) -- Return the actual runtime type (value.GetType()) of a .NET object as a System.Type, or NIL if OBJ is not a .NET object. For a dotnet:box value this is the boxed value's real type, which may differ from dotnet:hint-type. (#31)</lispdoc>
    /// Return the actual runtime Type of a wrapped .NET object, or NIL otherwise.
    /// </summary>
    [LispDoc("DOTNET:OBJECT-TYPE")]
    public static LispObject DotNetObjectType(LispObject arg)
        => arg is LispDotNetObject dno ? new LispDotNetObject(dno.Type) : Nil.Instance;

    public static LispObject DotNetToStream(LispObject[] args)
    {
        if (args.Length < 1)
            throw new LispErrorException(new LispProgramError(
                "DOTNET:TO-STREAM: requires at least 1 argument"));

        System.IO.Stream netStream;
        if (args[0] is LispDotNetObject dno && dno.Value is System.IO.Stream s)
            netStream = s;
        else
            throw new LispErrorException(new LispTypeError(
                "DOTNET:TO-STREAM: argument must be a .NET Stream", args[0]));

        // Check for :binary / :bivalent keyword arguments
        bool binary = false, bivalent = false;
        for (int i = 1; i < args.Length - 1; i += 2)
        {
            if (args[i] is Symbol kw && args[i + 1] != Nil.Instance)
            {
                if (kw.Name == "BINARY") binary = true;
                else if (kw.Name == "BIVALENT") bivalent = true;
            }
        }

#if !NETSTANDARD2_0
        if (netStream is System.Net.Sockets.NetworkStream socketStream)
            netStream = new InterruptibleSocketStream(socketStream);
#endif

        if (binary)
            return new LispBinaryStream(netStream.CanWrite ? new WriteBufferedStream(netStream) : netStream);

        // Bivalent: a character stream that also serves read-byte/write-byte over the
        // same NetworkStream (SBCL-style), so byte-oriented protocol code (cl-rpc HTTP/WS)
        // works on a non-binary socket stream. No read-ahead, so char and byte reads
        // stay coordinated; UTF-8 with no BOM.
        if (bivalent)
        {
            var bw = new BivalentStreamWriter(netStream);
            return new LispBidirectionalStream(
                new BivalentStreamReader(netStream) { Partner = bw }, bw);
        }

        // BOM-less UTF-8 (encoderShouldEmitUTF8Identifier: false). Encoding.UTF8 emits a
        // BOM (EF BB BF) on the first write, which corrupts the head of a network/protocol
        // response (e.g. an HTTP/WebSocket reply written through a non-binary to-stream).
        var encoding = new System.Text.UTF8Encoding(false);

        // One-way streams are ordinary outside the socket case this was written for:
        // an HTTP request body only reads, a response body only writes, and so do
        // File.OpenRead / File.OpenWrite. Building both halves regardless made every
        // one of them throw out of the StreamReader/StreamWriter constructor
        // ("Stream was not writable" / "not readable") before any Lisp code ran.
        // Flushing follows the two-way case: the writer buffers until finish-output
        // or close.
        if (!netStream.CanWrite)
            return new LispInputStream(
                new System.IO.StreamReader(netStream, encoding, false, 4096, leaveOpen: false));
        if (!netStream.CanRead)
            return new LispOutputStream(
                new System.IO.StreamWriter(netStream, encoding, 4096, leaveOpen: false)
                { AutoFlush = false });

        var reader = new System.IO.StreamReader(netStream, encoding, false, 4096, leaveOpen: false);
        var writer = new System.IO.StreamWriter(netStream, encoding, 4096, leaveOpen: false)
        {
            AutoFlush = false
        };

        return new LispBidirectionalStream(reader, writer);
    }

    // --- Delegate marshal ---

    /// <summary>
    /// <lispdoc>(dotnet:make-delegate type-name function) -- Wrap a Lisp function as a .NET delegate. type-name is e.g. "System.Func`2[System.String,System.Boolean]". The delegate can be passed to any .NET method expecting that delegate type. LispFunction arguments are auto-converted via dotnet:call when the target parameter type is a delegate.</lispdoc>
    /// Wrap a Lisp <paramref name="fn"/> as a .NET delegate of <paramref name="delegateType"/>.
    /// Each call to the delegate marshals .NET args -> LispObject, calls <paramref name="fn"/>,
    /// then marshals the LispObject result back to the delegate's return type.
    /// </summary>
    [LispDoc("DOTNET:MAKE-DELEGATE")]
    public static LispObject DotNetMakeDelegate(LispObject[] args)
    {
        if (args.Length != 2)
            throw new LispErrorException(new LispProgramError(
                "DOTNET:MAKE-DELEGATE: requires 2 arguments (type-name function)"));

        if (args[1] is not LispFunction fn)
            throw new LispErrorException(new LispTypeError(
                "DOTNET:MAKE-DELEGATE: second argument must be a function", args[1]));

        // Accept a resolved System.Type (e.g. from dotnet:make-generic-type) as the
        // delegate type, in addition to a type-name string/symbol.
        Type delegateType;
        if (args[0] is LispDotNetObject tdno && tdno.Value is Type t0)
            delegateType = t0;
        else
        {
            string typeName = NameArg(args[0]);
            delegateType = ResolveDotNetType(typeName)
                ?? throw new LispErrorException(new LispProgramError(
                    $"DOTNET:MAKE-DELEGATE: cannot resolve type '{typeName}'"));
        }

        if (!typeof(Delegate).IsAssignableFrom(delegateType))
            throw new LispErrorException(new LispProgramError(
                $"DOTNET:MAKE-DELEGATE: '{delegateType.FullName}' is not a delegate type"));

        return new LispDotNetObject(CreateLispDelegate(fn, delegateType));
    }

    /// <summary>
    /// Build a .NET delegate of <paramref name="delegateType"/> that, when invoked,
    /// marshals its arguments to LispObject[], calls <paramref name="fn"/>, and
    /// marshals the return value back to the delegate's return type.
    /// Uses Expression.Lambda: no raw IL required.
    /// </summary>
    internal static Delegate CreateLispDelegate(LispFunction fn, Type delegateType,
        bool propagate = false)
    {
        var invokeMethod = delegateType.GetMethod("Invoke")
            ?? throw new InvalidOperationException(
                $"CreateLispDelegate: {delegateType} has no Invoke method");

        var paramInfos  = invokeMethod.GetParameters();
        var returnType  = invokeMethod.ReturnType;

#if DOTCL_EMIT
        // Prefer a delegate bound to an instance method whose parameters are exactly the
        // delegate's own: APIs that read delegate.Method (the minimal-API binder, DI
        // factories) then see the user's parameters, not the hidden Closure argument that
        // a compiled expression tree carries.
        var holderDel = TryCreateHolderDelegate(fn, delegateType, invokeMethod, propagate);
        if (holderDel != null) return holderDel;
#endif

        // Expression parameters matching the delegate signature
        var parameters = paramInfos
            .Select(p => System.Linq.Expressions.Expression.Parameter(p.ParameterType, p.Name))
            .ToArray();

        // Box each arg to object then call DotNetToLisp
        var dotNetToLisp = typeof(Runtime).GetMethod(nameof(DotNetToLisp))!;
        var lispArgs = parameters
            .Select(p => (System.Linq.Expressions.Expression)
                System.Linq.Expressions.Expression.Call(
                    dotNetToLisp,
                    System.Linq.Expressions.Expression.Convert(p, typeof(object))))
            .ToArray();

        // Runtime.InvokeForeignCallback(fn, new LispObject[] { ... }): wraps
        // fn.Invoke so a Lisp error inside the callback is handled at the boundary
        // (dotcl:*foreign-callback-handler*) instead of crashing the .NET caller.
        var argsArray = System.Linq.Expressions.Expression.NewArrayInit(
            typeof(LispObject), lispArgs);
        var invokeForeign = typeof(Runtime).GetMethod(
            propagate ? nameof(InvokeLibraryCallback) : nameof(InvokeForeignCallback))!;
        var callFn = System.Linq.Expressions.Expression.Call(
            invokeForeign,
            System.Linq.Expressions.Expression.Constant(Package.BindToCurrentUnit(fn), typeof(LispObject)),
            argsArray);

        System.Linq.Expressions.Expression body;
        if (returnType == typeof(void))
        {
            // Action<...>: discard return value
            body = System.Linq.Expressions.Expression.Block(
                callFn,
                System.Linq.Expressions.Expression.Empty());
        }
        else
        {
            // Func<...,TResult>: marshal LispObject result -> TResult
            var lispToDotNet = typeof(Runtime)
                .GetMethod(nameof(LispToDotNetReturn), System.Reflection.BindingFlags.NonPublic | System.Reflection.BindingFlags.Static,
                           null, new[] { typeof(LispObject), typeof(Type) }, null)!;
            var converted = System.Linq.Expressions.Expression.Call(
                lispToDotNet,
                callFn,
                System.Linq.Expressions.Expression.Constant(returnType));
            body = System.Linq.Expressions.Expression.Convert(converted, returnType);
        }

        return System.Linq.Expressions.Expression.Lambda(delegateType, body, parameters)
            .Compile();
    }

    /// <summary>The ERROR boundary of one callback into Lisp: the tag its handler throws, the handler
    /// and the one-binding cluster. A callback used to build all of them on every call (about 280 bytes);
    /// they are now kept per thread, one per nesting depth of live callbacks. Two boundaries live at once
    /// are at different depths, so they still have different tags, which is all the tag has to do.</summary>
    private sealed class CallbackBoundary
    {
        public readonly object Tag = new object();
        public readonly HandlerBinding[] Cluster;
        public CallbackBoundary(bool declineRaw)
        {
            var tag = Tag;
            var handler = declineRaw
                ? new LispFunction(
                    hargs => hargs.Length > 0 && IsRawExceptionCondition(hargs[0])
                        ? Nil.Instance
                        : throw new HandlerCaseInvocationException(
                            tag, 0, hargs.Length > 0 ? hargs[0] : Nil.Instance),
                    "%FOREIGN-CALLBACK-BOUNDARY", -1)
                : new LispFunction(
                    h => throw new HandlerCaseInvocationException(tag, 0, h.Length > 0 ? h[0] : Nil.Instance),
                    "%LIBRARY-BOUNDARY", -1);
            Cluster = new[] { new HandlerBinding(Startup.Sym("ERROR"), handler) };
        }
    }

    [ThreadStatic] private static CallbackBoundary?[]? t_foreignBoundaries;
    [ThreadStatic] private static int t_foreignDepth;
    [ThreadStatic] private static CallbackBoundary?[]? t_libraryBoundaries;
    [ThreadStatic] private static int t_libraryDepth;

    private static CallbackBoundary AcquireBoundary(bool declineRaw)
    {
        ref var pool = ref (declineRaw ? ref t_foreignBoundaries : ref t_libraryBoundaries);
        ref var depth = ref (declineRaw ? ref t_foreignDepth : ref t_libraryDepth);
        pool ??= new CallbackBoundary?[8];
        if (depth == pool.Length) Array.Resize(ref pool, pool.Length * 2);
        return pool[depth++] ??= new CallbackBoundary(declineRaw);
    }

    private static void ReleaseBoundary(bool declineRaw)
    {
        if (declineRaw) t_foreignDepth--; else t_libraryDepth--;
    }

    /// <summary>Call FN from the C# side of a library: an ERROR it does not handle
    /// leaves as a LispErrorException carrying the condition, without entering the
    /// debugger, and the primary value is returned.</summary>
    public static LispObject InvokeLibraryCallback(LispObject fn, LispObject[] args)
    {
        var boundary = AcquireBoundary(false);
        var tag = boundary.Tag;
        HandlerClusterStack.PushCluster(boundary.Cluster);
        LispObject result;
        LispObject? failed = null;
        try { result = UnwrapMv(Funcall(fn, args)); }
        catch (HandlerCaseInvocationException ex) when (ReferenceEquals(ex.Tag, tag))
        {
            failed = ex.Condition;
            result = Nil.Instance;
        }
        finally { HandlerClusterStack.PopCluster(); ReleaseBoundary(false); }
        // Constructed outside the handler: a LispErrorException signals its
        // condition, which would land back in the handler above.
        if (failed != null)
            throw LibraryAbi.ExceptionFor(failed as LispCondition
                ?? new LispError(failed.ToString() ?? "error"));
        return result;
    }

#if DOTCL_EMIT
    private static readonly System.Collections.Concurrent.ConcurrentDictionary<Type, System.Reflection.MethodInfo?>
        _holderMethods = new();
    private static System.Reflection.Emit.ModuleBuilder? _holderModule;

    /// <summary>Called by the emitted holder methods: marshal the arguments, call FN,
    /// marshal the result to RETURNTYPE (null for void).</summary>
    public static object? InvokeLispDelegate(LispObject fn, bool propagate, object?[] args, Type returnType)
    {
        var lispArgs = new LispObject[args.Length];
        for (int i = 0; i < args.Length; i++) lispArgs[i] = DotNetToLisp(args[i]);
        var result = propagate ? InvokeLibraryCallback(fn, lispArgs) : InvokeForeignCallback(fn, lispArgs);
        if (returnType == typeof(void)) return null;
        return LispToDotNetReturn(result, returnType);
    }

#endif
    /// <summary>The value a Lisp function's result stands for as the return value of a delegate of return type
    /// RT. A delegate that returns Task or Task&lt;T&gt; is what a .NET caller awaits, and null is not something it
    /// can await (ASP.NET Core answers 500 for a null Task from a handler). A Lisp function has no Task of its own to
    /// return unless it made one, so for those return types: a Task the function returned is the answer (a
    /// Task&lt;LispObject&gt; from DOTCL:ASYNC is converted to the Task&lt;T&gt; asked for); any other value, NIL
    /// included, is the result of an already completed task.</summary>
    internal static object? LispToDotNetReturn(LispObject result, Type rt)
    {
        if (rt == typeof(System.Threading.Tasks.Task))
            return (result as LispDotNetObject)?.Value is System.Threading.Tasks.Task t ? t : System.Threading.Tasks.Task.CompletedTask;
        if (!rt.IsGenericType || rt.GetGenericTypeDefinition() != typeof(System.Threading.Tasks.Task<>))
            return LispToDotNet(result, rt);
        var arg = rt.GetGenericArguments()[0];
        var raw = (result as LispDotNetObject)?.Value;
        if (raw != null && rt.IsInstanceOfType(raw)) return raw;
        if (raw is System.Threading.Tasks.Task<LispObject> lt)
            return typeof(Runtime).GetMethod(nameof(ConvertLispTask), System.Reflection.BindingFlags.NonPublic | System.Reflection.BindingFlags.Static)!
                .MakeGenericMethod(arg).Invoke(null, new object[] { lt });
        if (raw is System.Threading.Tasks.Task) return LispToDotNet(result, rt);
        return typeof(System.Threading.Tasks.Task).GetMethod(nameof(System.Threading.Tasks.Task.FromResult))!
            .MakeGenericMethod(arg).Invoke(null, new object?[] { LispToDotNet(result, arg) });
    }

    private static System.Threading.Tasks.Task<T> ConvertLispTask<T>(System.Threading.Tasks.Task<LispObject> source)
    {
        var tcs = new System.Threading.Tasks.TaskCompletionSource<T>();
        source.ContinueWith(t =>
        {
            if (t.IsFaulted) tcs.SetException(t.Exception!.InnerExceptions);
            else if (t.IsCanceled) tcs.SetCanceled();
            else
            {
                try { tcs.SetResult((T)LispToDotNet(t.Result, typeof(T))!); }
                catch (Exception e) { tcs.SetException(e); }
            }
        }, System.Threading.Tasks.TaskContinuationOptions.ExecuteSynchronously);
        return tcs.Task;
    }
#if DOTCL_EMIT

    public class LispDelegateHolder
    {
        public LispObject? Fn;
        public bool Propagate;
    }

    private static Delegate? TryCreateHolderDelegate(LispFunction fn, Type delegateType,
        System.Reflection.MethodInfo invoke, bool propagate)
    {
        var ps = invoke.GetParameters();
        var rt = invoke.ReturnType;
        if (!delegateType.IsVisible || (rt != typeof(void) && !rt.IsVisible)
            || rt.IsByRef || rt.IsPointer || IsByRefLikeType(rt)) return null;
        foreach (var p in ps)
            if (p.ParameterType.IsByRef || p.ParameterType.IsPointer || !p.ParameterType.IsVisible
                || IsByRefLikeType(p.ParameterType)) return null;
        try
        {
            var method = _holderMethods.GetOrAdd(delegateType, _ => BuildHolderMethod(delegateType, invoke, ps));
            if (method == null) return null;
            var holder = (LispDelegateHolder)Activator.CreateInstance(method.DeclaringType!)!;
            holder.Fn = Package.BindToCurrentUnit(fn);
            holder.Propagate = propagate;
            return Delegate.CreateDelegate(delegateType, holder, method);
        }
        catch (Exception) { return null; }
    }

    private static System.Reflection.MethodInfo? BuildHolderMethod(Type delegateType,
        System.Reflection.MethodInfo invoke, System.Reflection.ParameterInfo[] ps)
    {
        lock (_holderMethods)
        {
            if (_holderModule == null)
            {
                var ab = System.Reflection.Emit.AssemblyBuilder.DefineDynamicAssembly(
                    new System.Reflection.AssemblyName("DotclDelegateHolders"), RuntimeLoadContext.RunAccess);
                _holderModule = ab.DefineDynamicModule("m");
            }
            var tb = _holderModule.DefineType("Holder_" + _holderMethods.Count,
                System.Reflection.TypeAttributes.Public | System.Reflection.TypeAttributes.Sealed,
                typeof(LispDelegateHolder));
            tb.DefineDefaultConstructor(System.Reflection.MethodAttributes.Public);
            var rt = invoke.ReturnType;
            var mb = tb.DefineMethod("Invoke",
                System.Reflection.MethodAttributes.Public | System.Reflection.MethodAttributes.HideBySig,
                rt, ps.Select(p => p.ParameterType).ToArray());
            for (int i = 0; i < ps.Length; i++)
                mb.DefineParameter(i + 1, System.Reflection.ParameterAttributes.None, ps[i].Name ?? ("a" + i));
            var il = mb.GetILGenerator();
            il.Emit(System.Reflection.Emit.OpCodes.Ldarg_0);
            il.Emit(System.Reflection.Emit.OpCodes.Ldfld, typeof(LispDelegateHolder).GetField("Fn")!);
            il.Emit(System.Reflection.Emit.OpCodes.Ldarg_0);
            il.Emit(System.Reflection.Emit.OpCodes.Ldfld, typeof(LispDelegateHolder).GetField("Propagate")!);
            il.Emit(System.Reflection.Emit.OpCodes.Ldc_I4, ps.Length);
            il.Emit(System.Reflection.Emit.OpCodes.Newarr, typeof(object));
            for (int i = 0; i < ps.Length; i++)
            {
                il.Emit(System.Reflection.Emit.OpCodes.Dup);
                il.Emit(System.Reflection.Emit.OpCodes.Ldc_I4, i);
                il.Emit(System.Reflection.Emit.OpCodes.Ldarg, (short)(i + 1));
                if (ps[i].ParameterType.IsValueType)
                    il.Emit(System.Reflection.Emit.OpCodes.Box, ps[i].ParameterType);
                il.Emit(System.Reflection.Emit.OpCodes.Stelem_Ref);
            }
            il.Emit(System.Reflection.Emit.OpCodes.Ldtoken, rt);
            il.Emit(System.Reflection.Emit.OpCodes.Call, typeof(Type).GetMethod("GetTypeFromHandle")!);
            il.Emit(System.Reflection.Emit.OpCodes.Call, typeof(Runtime).GetMethod(nameof(InvokeLispDelegate))!);
            if (rt == typeof(void)) il.Emit(System.Reflection.Emit.OpCodes.Pop);
            else il.Emit(System.Reflection.Emit.OpCodes.Unbox_Any, rt);
            il.Emit(System.Reflection.Emit.OpCodes.Ret);
            var created = tb.CreateType()!;
            return created.GetMethod("Invoke");
        }
    }
#endif

    private static readonly System.Runtime.CompilerServices.ConditionalWeakTable<Delegate, LispFunction>
        _delegateFunctions = new();

    /// <summary>A .NET delegate as a callable Lisp function: arguments are marshalled
    /// to the delegate's parameter types, the result back with DotNetToLisp (NIL for
    /// a void delegate). An exception the delegate throws reaches the caller as it
    /// was thrown.</summary>
    internal static LispFunction DelegateAsFunction(Delegate d)
        => _delegateFunctions.GetValue(d, MakeDelegateFunction);

    private static LispFunction MakeDelegateFunction(Delegate d)
    {
        var type = d.GetType();
        var invoke = type.GetMethod("Invoke")!;
        var ps = invoke.GetParameters();
        bool isVoid = invoke.ReturnType == typeof(void);
        return new LispFunction(args =>
        {
            if (args.Length != ps.Length)
                throw new LispErrorException(new LispProgramError(
                    $"{type.Name}: called with {args.Length} arguments, expects {ps.Length}"));
            var converted = new object?[ps.Length];
            for (int i = 0; i < ps.Length; i++)
                converted[i] = LispToDotNetParam(args[i], ps[i].ParameterType);
            object? result;
            try { result = d.DynamicInvoke(converted); }
            catch (System.Reflection.TargetInvocationException tie) when (tie.InnerException != null)
            {
                System.Runtime.ExceptionServices.ExceptionDispatchInfo.Capture(tie.InnerException).Throw();
                throw;
            }
            return isVoid ? Nil.Instance : DotNetToLisp(result);
        }, type.Name, ps.Length);
    }

    private static Symbol? _foreignCbHandlerSym;
    private static Symbol ForeignCbHandlerSym =>
        _foreignCbHandlerSym ??= Startup.SymInPkg("*FOREIGN-CALLBACK-HANDLER*", "DOTCL");

    private static Symbol? _foreignCbPropagateSym;
    private static Symbol ForeignCbPropagateSym =>
        _foreignCbPropagateSym ??= Startup.SymInPkg("*FOREIGN-CALLBACK-PROPAGATE*", "DOTCL");

    /// <summary>True when dotcl:*foreign-callback-propagate* asks for a callback's Lisp
    /// error to reach the caller instead of being contained at the boundary.</summary>
    private static bool ForeignCallbackPropagates()
        => IsTruthy(DynamicBindings.Get(ForeignCbPropagateSym));

    /// <summary>
    /// Invoke a Lisp function at a C#->Lisp callback boundary (a delegate built by
    /// CreateLispDelegate, an event handler, or a dotnet:%define-class method
    /// override), keeping a Lisp error from tearing through the host. Such errors
    /// otherwise escape as LispErrorException -> TargetInvocationException and crash
    /// the .NET caller (e.g. a MonoGame Game.Run loop calling an overridden Draw).
    ///
    /// On a LispErrorException the condition is handed to dotcl:*foreign-callback-
    /// handler*: a function of one argument (the condition) whose return value
    /// becomes the callback's result. When that variable is NIL (the default) the
    /// condition is reported to *error-output* and NIL is returned, so the marshal
    /// layer yields the return type's default and the host keeps running. Non-Lisp
    /// .NET exceptions are NOT caught here; they propagate as before.
    /// </summary>
    public static LispObject InvokeForeignCallback(LispObject fn, LispObject[] args)
    {
        // Establish a handler-bind for ERROR around the callback (like handler-case)
        // so the condition is intercepted at the SIGNAL point: before the error
        // function would invoke the debugger. That matters because the host caller
        // is typically a non-interactive loop (a 60fps Game.Run, an event handler);
        // entering the debugger there would hang. The handler unwinds to the catch
        // below carrying the ORIGINAL condition.
        // A raw .NET exception is left to propagate to the .NET caller.
        var boundary = AcquireBoundary(true);
        var tag = boundary.Tag;
        HandlerClusterStack.PushCluster(boundary.Cluster);
        // Set when dotcl:*foreign-callback-propagate* asks for the caller to see the
        // error. It is re-signalled AFTER the try, because signalling inside the catch
        // would hit this boundary's own ERROR handler, still on the cluster stack until
        // the finally runs, and bounce straight back here.
        LispCondition? propagate = null;
        try
        {
            return Funcall(fn, args);
        }
        catch (HandlerCaseInvocationException ex) when (ReferenceEquals(ex.Tag, tag))
        {
            var cond = ex.Condition as LispCondition ?? new LispError(ex.Condition.ToString() ?? "error");
            if (!ForeignCallbackPropagates()) return HandleForeignCallbackError(cond);
            propagate = cond;
        }
        catch (LispErrorException ex) when (ex.Condition is not LispStorageCondition)
        {
            // A LispErrorException that bypassed the handler-bind (e.g. signaled with
            // no ERROR match, or thrown directly) is still handled at the boundary --
            // unless it is stack exhaustion. This boundary keeps Lisp errors out of
            // the host, and a STORAGE-CONDITION is not one (CLHS puts it beside ERROR
            // under SERIOUS-CONDITION). Containing it answered the host with the
            // return type's default and let the recursion that ran out of stack carry
            // on as if nothing had happened.
            //
            // A filter, not a catch-and-rethrow: the condition may have to cross
            // thousands of these boundaries on its way out (a recursion that goes
            // through a delegate at every level), and catching and rethrowing at each
            // restarts the dispatch every time -- which itself ran out of stack and
            // took the process down. The filter is a type test, so it is safe to run
            // where the stack is exhausted.
            if (!ForeignCallbackPropagates()) return HandleForeignCallbackError(ex.Condition);
            propagate = ex.Condition;
        }
        finally
        {
            HandlerClusterStack.PopCluster();
            ReleaseBoundary(true);
        }
        throw new LispErrorException(propagate);
    }

    private static LispObject HandleForeignCallbackError(LispCondition condition)
    {
        var handler = DynamicBindings.Get(ForeignCbHandlerSym);
        if (handler is not Nil)
        {
            // A user handler decides the callback's result. If it is not actually
            // funcallable or itself errors, fall through to the default report
            // rather than re-crossing the boundary.
            try { return Funcall(handler, condition); }
            catch (LispErrorException) { }
        }
        // Default: report and continue with NIL so the host is not torn down.
        try
        {
            var errOut = DynamicBindings.Get(Startup.SymInPkg("*ERROR-OUTPUT*", "COMMON-LISP"));
            var writer = (errOut as LispOutputStream)?.Writer
                         ?? (errOut as LispBidirectionalStream)?.Writer;
            var msg = $";; Unhandled error in foreign callback: {ConditionText.Line(condition)}";
            if (writer != null) writer.WriteLine(msg);
            else Console.Error.WriteLine(msg);
        }
        catch { /* never let reporting itself escape the boundary */ }
        return Nil.Instance;
    }

    /// <summary>
    /// <lispdoc>(dotnet:call-out type-or-obj "Method" &amp;rest in-args) -- Call a .NET method that has out/ref parameters. type-or-obj is a type-name string for static calls, or a .NET object for instance calls. in-args supplies every parameter except the out ones; a ref parameter is in-out, so pass its initial value (e.g. the EndPoint for Socket.ReceiveFrom). Returns multiple values: the method's return value (T for void), followed by each out/ref parameter value in declaration order. Example: (multiple-value-bind (ok n) (dotnet:call-out "System.Int32" "TryParse" "42") ...). On a COM object reached through IDispatch there is no signature: pass every argument, out positions too; all go by reference and each one's value after the call follows the return value.</lispdoc>
    /// Invoke a .NET static or instance method that has <c>out</c>/<c>ref</c> parameters.
    /// Supply every argument except <c>out</c> positions from Lisp (a <c>ref</c>
    /// parameter is in-out: pass its initial value); out positions are filled automatically.
    /// Returns multiple values: return-value (T for void) followed by each out/ref value.
    /// </summary>
    [LispDoc("DOTNET:CALL-OUT")]
    public static LispObject DotNetCallOut(LispObject[] args)
    {
        if (args.Length < 2)
            throw new LispErrorException(new LispProgramError(
                "DOTNET:CALL-OUT: requires type-or-obj method-name &rest in-args"));

        string memberName = NameArg(args[1]);
        var lispInArgs   = new LispObject[args.Length - 2];
        Array.Copy(args, 2, lispInArgs, 0, lispInArgs.Length);

        List<System.Reflection.MethodInfo> methods;
        object? target;
        Type    type;

        if (args[0] is LispDotNetObject dno)
        {
            // Instance call
            target = dno.Value;
            type   = target.GetType();
            methods = FindOutMethods(type, memberName, lispInArgs.Length,
                          System.Reflection.BindingFlags.Public | System.Reflection.BindingFlags.Instance);
            if (methods.Count == 0
                && FindOutMethodOnInterfaces(type, (dno as LispDotNetBoxed)?.HintType,
                       target, memberName, lispInArgs.Length) is { } viaIface)
                methods.Add(viaIface);
            if (methods.Count == 0 && type.IsCOMObject)
                return ComCallOut(type, target, memberName, lispInArgs);
            if (methods.Count == 0)
                throw new LispErrorException(new LispError(
                         $"DOTNET:CALL-OUT: no instance method {type.Name}.{memberName} " +
                         $"with {lispInArgs.Length} in-parameter(s)"));
        }
        else
        {
            // Static call
            string typeName = NameArg(args[0]);
            type   = ResolveDotNetType(typeName);
            target = null;
            methods = FindOutMethods(type, memberName, lispInArgs.Length,
                          System.Reflection.BindingFlags.Public | System.Reflection.BindingFlags.Static);
            if (methods.Count == 0)
                throw new LispErrorException(new LispError(
                         $"DOTNET:CALL-OUT: no static method {typeName}.{memberName} " +
                         $"with {lispInArgs.Length} in-parameter(s)"));
        }

        var method = methods.Count == 1
            ? methods[0]
            : methods.FirstOrDefault(m => PlausibleOverload(m, lispInArgs, outAware: true)) ?? methods[0];
        var paramInfos = CachedParameters(method);
        var callArgs = CallOutArgs(method, lispInArgs);

        object? returnVal;
        try
        {
            returnVal = InvokeMethod(method, target, callArgs);
        }
        catch (System.Reflection.TargetInvocationException tie)
        {
            throw DotNetInvokeError($"DOTNET:CALL-OUT {type.Name}.{memberName}", tie);
        }

        int outs = 0;
        for (int i = 0; i < paramInfos.Length; i++)
            if (paramInfos[i].IsOut || paramInfos[i].ParameterType.IsByRef) outs++;
        var mvVals = new LispObject[outs + 1];
        mvVals[0] = method.ReturnType == typeof(void) ? T.Instance : DotNetToLisp(returnVal);
        int next = 1;
        for (int i = 0; i < paramInfos.Length; i++)
        {
            if (paramInfos[i].IsOut || paramInfos[i].ParameterType.IsByRef)
                mvVals[next++] = DotNetToLisp(callArgs[i]);
        }
        return MultipleValues.Values(mvVals);
    }

    /// <summary>An interface member: the one a dotnet:cast named first, else any
    /// interface the type implements (an explicit implementation is private on the
    /// type itself).</summary>
    private static System.Reflection.MethodInfo? FindOutMethodOnInterfaces(
        Type type, Type? hint, object target, string name, int inArgCount)
    {
        var flags = System.Reflection.BindingFlags.Public | System.Reflection.BindingFlags.Instance;
        bool cast = hint != null && hint.IsInterface && hint.IsInstanceOfType(target);
        var pools = cast
            ? new[] { new[] { hint! }, hint!.GetInterfaces() }
            : new[] { type.GetInterfaces() };
        foreach (var pool in pools)
            foreach (var iface in pool)
                if (FindOutMethod(iface, name, inArgCount, flags) is { } m) return m;
        return null;
    }

    /// <summary>call-out on a COM object reached through IDispatch, which carries no
    /// signature to tell the out positions apart: the caller passes every argument,
    /// all of them go by reference, and each one's value after the call follows the
    /// return value.</summary>
    private static LispObject ComCallOut(Type type, object target, string name, LispObject[] lispArgs)
    {
        var callArgs = LispArgsToDotNetGeneric(lispArgs);
        System.Reflection.ParameterModifier[]? mods = null;
        if (callArgs.Length > 0)
        {
            var mod = new System.Reflection.ParameterModifier(callArgs.Length);
            for (int i = 0; i < callArgs.Length; i++) mod[i] = true;
            mods = new[] { mod };
        }
        object? ret;
        try
        {
            ret = type.InvokeMember(name, System.Reflection.BindingFlags.InvokeMethod,
                                    null, target, callArgs, mods, null, null);
        }
        catch (System.Reflection.TargetInvocationException tie)
        {
            throw DotNetInvokeError($"DOTNET:CALL-OUT {type.Name}.{name}", tie);
        }
        catch (System.Runtime.InteropServices.COMException ce)
        {
            throw DotNetInvokeError($"DOTNET:CALL-OUT {type.Name}.{name}", ce, ce);
        }
        var vals = new LispObject[callArgs.Length + 1];
        vals[0] = DotNetToLisp(ret);
        for (int i = 0; i < callArgs.Length; i++) vals[i + 1] = DotNetToLisp(callArgs[i]);
        return MultipleValues.Values(vals);
    }

    private static object?[] CallOutArgs(System.Reflection.MethodInfo method, LispObject[] lispInArgs)
    {
        var paramInfos = CachedParameters(method);
        var callArgs   = new object?[paramInfos.Length];
        int inIdx = 0;
        for (int i = 0; i < paramInfos.Length; i++)
        {
            var p = paramInfos[i];
            // Only a true `out` param is caller-invisible. A plain `ref` param is
            // in-out: the caller must supply its initial value (Socket.ReceiveFrom's
            // ref EndPoint). Treating ref as out shifted the remaining in-args into
            // the wrong parameter slots -> "Object must implement IConvertible".
            if (p.IsOut)
                callArgs[i] = null; // placeholder; filled by .NET on return
            else
            {
                var elemType = p.ParameterType.IsByRef ? p.ParameterType.GetElementType()! : p.ParameterType;
                callArgs[i] = LispToDotNetParam(lispInArgs[inIdx++], elemType);
            }
        }
        return callArgs;
    }

    /// <summary>DEFS instantiated with TYPEARGS, the first plausible one for the
    /// arguments (in SpanOverloadRank order), and its
    /// converted arguments.</summary>
    private static (System.Reflection.MethodInfo, object?[]) SelectGenericOverload(
        List<System.Reflection.MethodInfo> defs, Type[] typeArgs, LispObject[] lispArgs, bool outAware, string context)
    {
        var concrete = new List<System.Reflection.MethodInfo>();
        string? makeError = null;
        foreach (var d in defs)
        {
            try { concrete.Add(d.MakeGenericMethod(typeArgs)); }
            catch (ArgumentException e) { makeError ??= e.Message; }
        }
        if (concrete.Count == 0)
            throw new LispErrorException(new LispError($"{context}: MakeGenericMethod failed: {makeError}"));
        var ordered = concrete.OrderBy(c => outAware || c.GetParameters().Length == lispArgs.Length ? 0 : 1)
                              .ThenBy(c => StringArgsNotOnStringParams(c, lispArgs))
                              .ThenBy(SpanOverloadRank).ToList();
        var m = ordered.FirstOrDefault(c => PlausibleOverload(c, lispArgs, outAware)) ?? ordered[0];
        if (outAware) return (m, CallOutArgs(m, lispArgs));
        // Overloads of one arity can differ only in the type of a supplied argument
        // (Deserialize<T>(string, ...) and Deserialize<T>(JsonDocument, ...)): take the
        // first plausible one the arguments convert to, and report the first one's error
        // when none does.
        foreach (var c in ordered.Where(c => PlausibleOverload(c, lispArgs, false)))
            if (TryConvertGenericArgs(c, lispArgs, out var converted)) return (c, converted);
        var ps = m.GetParameters();
        var callArgs = new object?[ps.Length];
        for (int i = 0; i < ps.Length; i++)
            callArgs[i] = i < lispArgs.Length
                ? LispToDotNetParam(lispArgs[i], ps[i].ParameterType)
                : (ps[i].HasDefaultValue ? ps[i].DefaultValue : Type.Missing);
        return (m, callArgs);
    }

    /// <summary>How many Lisp string arguments sit on a parameter that is not System.String:
    /// the overload with fewer is the closer one.</summary>
    private static int StringArgsNotOnStringParams(System.Reflection.MethodInfo c, LispObject[] lispArgs)
    {
        var ps = c.GetParameters();
        int n = 0;
        for (int i = 0; i < lispArgs.Length && i < ps.Length; i++)
            if (lispArgs[i] is LispString && ps[i].ParameterType != typeof(string)) n++;
        return n;
    }

    private static bool TryConvertGenericArgs(System.Reflection.MethodInfo c, LispObject[] lispArgs, out object?[] callArgs)
    {
        var ps = c.GetParameters();
        callArgs = new object?[ps.Length];
        LispErrorException.QuietDepth++;
        try
        {
            for (int i = 0; i < ps.Length; i++)
                callArgs[i] = i < lispArgs.Length
                    ? LispToDotNetParam(lispArgs[i], ps[i].ParameterType)
                    : (ps[i].HasDefaultValue ? ps[i].DefaultValue : Type.Missing);
            return true;
        }
        // An argument that does not fit this overload may fail in the .NET conversion (a delegate for an
        // IComparer<T> parameter: Convert.ChangeType throws InvalidCastException) instead of as a Lisp
        // error; that is also "not this overload", and the next candidate is tried.
        catch (Exception ex) when (ex is LispErrorException or InvalidCastException or FormatException
                                      or OverflowException or ArgumentException) { return false; }
        finally { LispErrorException.QuietDepth--; }
    }

    /// <summary>True when M takes exactly N arguments, or more with every
    /// parameter after the first N optional.</summary>
    private static bool ArityFitsWithOptionals(System.Reflection.MethodInfo m, int n)
    {
        var ps = m.GetParameters();
        if (ps.Length == n) return true;
        if (ps.Length < n) return false;
        for (int i = n; i < ps.Length; i++)
            if (!ps[i].IsOptional) return false;
        return true;
    }

    /// <summary>Every NAME overload taking INARGCOUNT in-args, in declaration order,
    /// ordered by SpanOverloadRank.</summary>
    private static System.Collections.Concurrent.ConcurrentDictionary<(Type, string, int, System.Reflection.BindingFlags), List<System.Reflection.MethodInfo>>? _lz__outMethodsCache;
    private static System.Collections.Concurrent.ConcurrentDictionary<(Type, string, int, System.Reflection.BindingFlags), List<System.Reflection.MethodInfo>> _outMethodsCache => System.Threading.Volatile.Read(ref _lz__outMethodsCache) ?? System.Threading.Interlocked.CompareExchange(ref _lz__outMethodsCache, new(), null) ?? _lz__outMethodsCache!;

    private static readonly System.Collections.Concurrent.ConcurrentDictionary<System.Reflection.MethodInfo, System.Reflection.ParameterInfo[]>
        _methodParamsCache = new();

    /// <summary>How many times dotnet:call-out found its methods and parameter list in the caches (read by tests).</summary>
    internal static long CallOutPlanHits;

    /// <summary>The parameters of M, held: GetParameters copies the array on every call.</summary>
    private static System.Reflection.ParameterInfo[] CachedParameters(System.Reflection.MethodInfo m)
        => _methodParamsCache.GetOrAdd(m, static mm => mm.GetParameters());

    private static List<System.Reflection.MethodInfo> FindOutMethods(
        Type type, string name, int inArgCount, System.Reflection.BindingFlags flags)
    {
        var key = (type, name, inArgCount, flags);
        if (_outMethodsCache.TryGetValue(key, out var held) && held.Count > 0)
        {
            System.Threading.Interlocked.Increment(ref CallOutPlanHits);
            return held;
        }
        var found = type.GetMethods(flags)
            .Where(m => m.Name == name && !m.IsGenericMethodDefinition
                        && CachedParameters(m).Count(p => !p.IsOut) == inArgCount)
            .OrderBy(SpanOverloadRank)
            .ToList();
        // An empty answer is not kept: the caller adds the interface method it finds to that list.
        if (found.Count > 0) _outMethodsCache[key] = found;
        return found;
    }

    private static System.Reflection.MethodInfo? FindOutMethod(
        Type type, string name, int inArgCount, System.Reflection.BindingFlags flags)
    {
        return type.GetMethods(flags)
            .Where(m => m.Name == name)
            .FirstOrDefault(m => {
                var ps = m.GetParameters();
                // ref params count as in (their initial value is supplied); only
                // true out params are excluded.
                var inCount = ps.Count(p => !p.IsOut);
                return inCount == inArgCount;
            });
    }

    /// <summary>
    /// <lispdoc>(dotnet:call-out-generic type-or-obj "Method" type-args-list &amp;rest in-args) -- Call a generic .NET method that has out/ref parameters. Combines generic type-argument instantiation (MakeGenericMethod) with out/ref handling: type-or-obj is a type-name string for static calls or a .NET object for instance calls; type-args-list is a Lisp list of type-name strings; in-args supplies every parameter except the out ones (a ref parameter is in-out: pass its initial value). Returns multiple values: the method's return value (T for void) followed by each out/ref parameter value in declaration order. Example: (multiple-value-bind (ok day) (dotnet:call-out-generic "System.Enum" "TryParse" '("System.DayOfWeek") "Monday") ...)</lispdoc>
    /// Generic counterpart of dotnet:call-out: resolve an open generic method
    /// definition with explicit type arguments (MakeGenericMethod), then invoke it
    /// handling out/ref parameters like call-out. This is the combined
    /// generic + out/ref path requested in dotcl/dotcl#45.
    /// </summary>
    [LispDoc("DOTNET:CALL-OUT-GENERIC")]
    public static LispObject DotNetCallOutGeneric(LispObject[] args)
    {
        if (args.Length < 3)
            throw new LispErrorException(new LispProgramError(
                "DOTNET:CALL-OUT-GENERIC: requires type-or-obj method-name type-args-list &rest in-args"));

        string memberName = NameArg(args[1]);

        // Parse type-args list (a Lisp list of type-name strings).
        var typeArgNames = new System.Collections.Generic.List<string>();
        var cursor = args[2];
        while (cursor is Cons c)
        {
            typeArgNames.Add(NameArg(c.Car));
            cursor = c.Cdr;
        }

        var lispInArgs = args.Skip(3).ToArray();

        object? target;
        Type    type;
        System.Reflection.BindingFlags flags;
        if (args[0] is LispDotNetObject dno)
        {
            target = dno.Value;
            type   = target.GetType();
            flags  = System.Reflection.BindingFlags.Public | System.Reflection.BindingFlags.Instance;
        }
        else
        {
            string typeName = NameArg(args[0]);
            type   = ResolveDotNetType(typeName);
            target = null;
            flags  = System.Reflection.BindingFlags.Public | System.Reflection.BindingFlags.Static;
        }

        // Find the open generic method definition: name + generic arity + in-param count.
        // in-param count excludes only true out parameters (same rule as call-out:
        // a ref parameter is in-out and consumes an in-arg), and is computed on
        // the OPEN definition (IsByRef/IsOut are visible there).
        var methodDefs = type.GetMethods(flags)
            .Where(m => m.Name == memberName
                     && m.IsGenericMethodDefinition
                     && m.GetGenericArguments().Length == typeArgNames.Count
                     && m.GetParameters().Count(p => !p.IsOut) == lispInArgs.Length)
            .ToList();
        if (methodDefs.Count == 0)
            throw new LispErrorException(new LispError(
                $"DOTNET:CALL-OUT-GENERIC: no generic method {type.Name}.{memberName} " +
                $"with {typeArgNames.Count} type arg(s) and {lispInArgs.Length} in-parameter(s)"));

        var concreteTypes = typeArgNames.Select(ResolveDotNetType).ToArray();
        var (method, callArgs) = SelectGenericOverload(methodDefs, concreteTypes, lispInArgs, true,
            $"DOTNET:CALL-OUT-GENERIC {type.Name}.{memberName}");
        var paramInfos = method.GetParameters();

        object? returnVal;
        try
        {
            returnVal = InvokeMethod(method, target, callArgs);
        }
        catch (System.Reflection.TargetInvocationException tie)
        {
            throw DotNetInvokeError($"DOTNET:CALL-OUT-GENERIC {type.Name}.{memberName}", tie);
        }

        var mvVals = new System.Collections.Generic.List<LispObject>();
        mvVals.Add(method.ReturnType == typeof(void) ? T.Instance : DotNetToLisp(returnVal));
        for (int i = 0; i < paramInfos.Length; i++)
        {
            if (paramInfos[i].IsOut || paramInfos[i].ParameterType.IsByRef)
                mvVals.Add(DotNetToLisp(callArgs[i]));
        }
        return MultipleValues.Values(mvVals.ToArray());
    }

    /// <summary>
    /// <lispdoc>(dotnet:static-generic "TypeName" "MethodName" type-args-list &amp;rest args) -- Call a generic static method with explicit type arguments. type-args-list is a Lisp list of type-name strings. Uses type-guided conversion so Lisp lambdas are auto-marshaled to the concrete delegate type. Example: (dotnet:static-generic "System.Linq.Enumerable" "Where" '("System.Int32") list (lambda (x) (> x 3)))</lispdoc>
    /// Invoke a generic static method with explicit type arguments.
    /// <paramref name="args"/>[0] = type name, [1] = method name,
    /// [2] = Lisp list of type-arg strings, [3..] = method arguments.
    /// Uses type-guided conversion, so LispFunction args are auto-marshaled to
    /// the concrete delegate types inferred from <c>MakeGenericMethod</c>.
    /// </summary>
    [LispDoc("DOTNET:STATIC-GENERIC")]
    public static LispObject DotNetStaticGeneric(LispObject[] args)
    {
        if (args.Length < 3)
            throw new LispErrorException(new LispProgramError(
                "DOTNET:STATIC-GENERIC: requires type-name method-name type-args-list &rest args"));

        // The declaring type and each type arg may be a name string/symbol or an
        // already-resolved System.Type (e.g. from dotnet:make-generic-type).
        string memberName = NameArg(args[1]);
        var    type       = ResolveElementTypeArg(args[0]);
        string typeName   = type.FullName ?? type.Name;
        var    lispArgs   = args.Skip(3).ToArray();

        // Parse type-args list
        var typeArgForms = new System.Collections.Generic.List<LispObject>();
        var cursor = args[2];
        while (cursor is Cons c)
        {
            typeArgForms.Add(c.Car);
            cursor = c.Cdr;
        }
        int typeArgCount = typeArgForms.Count;

        if (TryStaticGenericCached(type, memberName, typeArgForms, lispArgs, out var cachedResult))
            return cachedResult;

        // Find the generic method definition matching name + arity
        var methodDefs = type.GetMethods(
                System.Reflection.BindingFlags.Public | System.Reflection.BindingFlags.Static)
            .Where(m => m.Name == memberName
                     && m.IsGenericMethodDefinition
                     && m.GetGenericArguments().Length == typeArgCount
                     && ArityFitsWithOptionals(m, lispArgs.Length))
            .ToList();
        if (methodDefs.Count == 0)
            throw new LispErrorException(new LispError(
                $"DOTNET:STATIC-GENERIC: no generic static method {typeName}.{memberName} " +
                $"with {typeArgCount} type arg(s) and {lispArgs.Length} parameter(s)"));

        var concreteTypes  = typeArgForms.Select(ResolveElementTypeArg).ToArray();
        var (concreteMethod, callArgs) = SelectGenericOverload(methodDefs, concreteTypes, lispArgs, false,
            $"DOTNET:STATIC-GENERIC {typeName}.{memberName}");
        RememberStaticGeneric(type, memberName, concreteTypes, lispArgs, concreteMethod);

        try
        {
            var result = InvokeMethod(concreteMethod, null, callArgs);
            return DotNetToLisp(result);
        }
        catch (System.Reflection.TargetInvocationException tie)
        {
            throw DotNetInvokeError($"DOTNET:STATIC-GENERIC {typeName}.{memberName}", tie);
        }
    }

    /// <summary>(dotnet:invoke-generic object "Method" '("TypeArg" ...) &rest args)
    /// Instance counterpart of dotnet:static-generic: invoke a generic instance method on
    /// OBJECT, instantiating it with the given type-argument names (MakeGenericMethod)
    /// before the call (e.g. ContentManager.Load&lt;Texture2D&gt;) (dotcl/dotcl#23).</summary>
    public static LispObject DotNetInvokeGeneric(LispObject[] args)
    {
        if (args.Length < 3)
            throw new LispErrorException(new LispProgramError(
                "DOTNET:INVOKE-GENERIC: requires object method-name type-args-list &rest args"));
        var    target     = InvocationReceiver(args[0]);
        if (target == null)
            throw new LispErrorException(new LispTypeError(
                "DOTNET:INVOKE-GENERIC: first argument must be a .NET object, string, character or number",
                args[0]));

        var    type       = target.GetType();
        string memberName = NameArg(args[1]);
        var    lispArgs   = args.Skip(3).ToArray();

        // Parse type-args list
        var typeArgNames = new System.Collections.Generic.List<string>();
        var cursor = args[2];
        while (cursor is Cons c)
        {
            typeArgNames.Add(NameArg(c.Car));
            cursor = c.Cdr;
        }

        // Find the generic instance method matching name + type-arg arity + param count
        var methodDefs = type.GetMethods(
                System.Reflection.BindingFlags.Public | System.Reflection.BindingFlags.Instance)
            .Where(m => m.Name == memberName
                     && m.IsGenericMethodDefinition
                     && m.GetGenericArguments().Length == typeArgNames.Count
                     && ArityFitsWithOptionals(m, lispArgs.Length))
            .ToList();
        // Not on the concrete type: it may be implemented explicitly for an
        // interface, where the method is private and only reachable through the
        // interface (IFeatureCollection.Get<TFeature> is the shape).
        if (methodDefs.Count == 0
            && FindInterfaceGenericMethod(type, (args[0] as LispDotNetBoxed)?.HintType,
                                          target, memberName, typeArgNames.Count, lispArgs.Length) is { } viaIface)
            methodDefs.Add(viaIface);
        if (methodDefs.Count == 0)
            throw new LispErrorException(new LispError(
                $"DOTNET:INVOKE-GENERIC: no generic instance method {type.Name}.{memberName} " +
                $"with {typeArgNames.Count} type arg(s) and {lispArgs.Length} parameter(s)"));

        var concreteTypes  = typeArgNames.Select(ResolveDotNetType).ToArray();
        var (concreteMethod, callArgs) = SelectGenericOverload(methodDefs, concreteTypes, lispArgs, false,
            $"DOTNET:INVOKE-GENERIC {type.Name}.{memberName}");

        try
        {
            var result = InvokeMethod(concreteMethod, target, callArgs);
            return DotNetToLisp(result);
        }
        catch (System.Reflection.TargetInvocationException tie)
        {
            throw DotNetInvokeError($"DOTNET:INVOKE-GENERIC {type.Name}.{memberName}", tie);
        }
    }

    // ---- Member discovery ------------------------------------------------
    //
    // The interop surface spells .NET members as strings, so nothing in the
    // image tells a reader what may be called on a value: the name, its
    // casing, the overloads and the optional parameters all have to be known
    // in advance. Reflection knows all of it already, so expose it as data
    // that a person at the REPL -- or an editor asking on their behalf -- can
    // read.

    private static string MemberTypeName(Type t)
        => t.IsGenericType
           ? t.Name.Split('`')[0] + "<" + string.Join(", ", t.GetGenericArguments().Select(MemberTypeName)) + ">"
           : t.Name;

    private static string MemberParams(System.Reflection.ParameterInfo[] ps)
        => "(" + string.Join(", ", ps.Select(p =>
               MemberTypeName(p.ParameterType) + (p.IsOptional ? "?" : ""))) + ")";

    private static string MemberSignature(System.Reflection.MemberInfo m) => m switch
    {
        System.Reflection.MethodInfo mi =>
            MemberParams(mi.GetParameters()) + " => " + MemberTypeName(mi.ReturnType),
        System.Reflection.ConstructorInfo ci => MemberParams(ci.GetParameters()),
        System.Reflection.PropertyInfo pi => MemberTypeName(pi.PropertyType),
        System.Reflection.FieldInfo fi => MemberTypeName(fi.FieldType),
        System.Reflection.EventInfo ei => MemberTypeName(ei.EventHandlerType ?? typeof(object)),
        _ => ""
    };

    private static string MemberKind(System.Reflection.MemberInfo m) => m switch
    {
        System.Reflection.ConstructorInfo => "CONSTRUCTOR",
        System.Reflection.MethodInfo => "METHOD",
        System.Reflection.PropertyInfo => "PROPERTY",
        System.Reflection.FieldInfo => "FIELD",
        System.Reflection.EventInfo => "EVENT",
        _ => "MEMBER"
    };

    private static bool MemberIsStatic(System.Reflection.MemberInfo m) => m switch
    {
        System.Reflection.MethodBase mb => mb.IsStatic,
        System.Reflection.FieldInfo fi => fi.IsStatic,
        System.Reflection.PropertyInfo pi => (pi.GetMethod ?? pi.SetMethod)?.IsStatic ?? false,
        System.Reflection.EventInfo ei => (ei.AddMethod ?? ei.RemoveMethod)?.IsStatic ?? false,
        _ => false
    };

    /// <summary>
    /// Extension methods that apply to TYPE, gathered from the static classes of
    /// every loaded assembly. They matter more here than in C#: the ASP.NET and
    /// LINQ surfaces are largely extension methods, and dotnet:invoke reaches
    /// them by name, so a listing that omitted them would omit the calls people
    /// actually write.
    /// </summary>
    private static IEnumerable<System.Reflection.MethodInfo> ExtensionMethodsFor(Type type)
    {
        foreach (var asm in AppDomain.CurrentDomain.GetAssemblies())
        {
            Type[] types;
            try { types = asm.GetTypes(); }
            catch (System.Reflection.ReflectionTypeLoadException e)
            { types = e.Types.Where(t => t != null).ToArray()!; }
            catch { continue; }

            foreach (var host in types)
            {
                if (host == null || !host.IsSealed || !host.IsAbstract || host.IsGenericType) continue;
                if (!host.IsDefined(typeof(System.Runtime.CompilerServices.ExtensionAttribute), false)) continue;
                System.Reflection.MethodInfo[] methods;
                try
                {
                    methods = host.GetMethods(System.Reflection.BindingFlags.Public
                                              | System.Reflection.BindingFlags.Static);
                }
                catch { continue; }
                foreach (var mi in methods)
                {
                    if (!mi.IsDefined(typeof(System.Runtime.CompilerServices.ExtensionAttribute), false)) continue;
                    var ps = mi.GetParameters();
                    if (ps.Length == 0) continue;
                    var recv = ps[0].ParameterType;
                    bool applies;
                    try { applies = recv.IsAssignableFrom(type); }
                    catch { applies = false; }
                    // A generic receiver (IEnumerable<T> and friends) never answers
                    // IsAssignableFrom for a closed type, so match the definition.
                    if (!applies && recv.IsGenericType)
                    {
                        var def = recv.GetGenericTypeDefinition();
                        applies = type.GetInterfaces().Append(type).Any(
                            i => i.IsGenericType && i.GetGenericTypeDefinition() == def);
                    }
                    if (applies) yield return mi;
                }
            }
        }
    }

    /// <summary>
    /// <lispdoc>(dotnet:members type-or-object &amp;key kind prefix static inherited extensions) -- List the .NET members reachable on a type, or on the runtime type of an object, as a list of plists (:name :kind :static :signature :declaring-type). KIND keeps one of :method :property :field :event :constructor; PREFIX keeps names starting with a string (case-insensitive); STATIC is :both (default), :static or :instance; INHERITED defaults to T; EXTENSIONS defaults to T and adds the extension methods that apply to the type. Property accessors are listed under their real names (get_Item, set_Width) because those are the names dotnet:invoke takes.</lispdoc>
    /// </summary>
    [LispDoc("DOTNET:MEMBERS")]
    public static LispObject DotNetMembers(LispObject[] args)
    {
        if (args.Length < 1)
            throw new LispErrorException(new LispProgramError(
                "DOTNET:MEMBERS: requires at least 1 argument (type or object)"));

        Type type = args[0] is LispDotNetObject dno
            ? (dno.Value is Type asType ? asType : dno.Type)
            : ResolveElementTypeArg(args[0]);

        string? kind = null, prefix = null, statics = "BOTH";
        bool inherited = true, extensions = true, documentation = false, documentationWait = false;
        for (int i = 1; i + 1 < args.Length; i += 2)
        {
            if (args[i] is not Symbol kw) continue;
            var v = args[i + 1];
            switch (kw.Name)
            {
                // String designators throughout: a keyword argument may arrive as
                // a symbol, a simple string, or a string with a fill pointer --
                // the last is what SUBSEQ of an adjustable string hands back, and
                // matching only LispString silently dropped the filter, so every
                // member came back as if no prefix had been given.
                case "KIND":
                    kind = v == Nil.Instance ? null : ToStringDesignator(v, "DOTNET:MEMBERS");
                    break;
                case "PREFIX":
                    prefix = v == Nil.Instance ? null : ToStringDesignator(v, "DOTNET:MEMBERS");
                    break;
                case "STATIC":
                    statics = v == Nil.Instance ? "BOTH" : ToStringDesignator(v, "DOTNET:MEMBERS");
                    break;
                case "INHERITED": inherited = v != Nil.Instance; break;
                case "EXTENSIONS": extensions = v != Nil.Instance; break;
                // T asks for the sentences already read and never waits (a completion list
                // one keystroke behind beats a late one); :WAIT reads the file first.
                case "DOCUMENTATION":
                    documentation = v != Nil.Instance;
                    documentationWait = v is Symbol { Name: "WAIT" };
                    break;
            }
        }

        var flags = System.Reflection.BindingFlags.Public;
        if (statics != "INSTANCE") flags |= System.Reflection.BindingFlags.Static;
        if (statics != "STATIC") flags |= System.Reflection.BindingFlags.Instance;
        if (!inherited) flags |= System.Reflection.BindingFlags.DeclaredOnly;

        var rows = new List<(string Name, string Kind, bool Static, string Sig, string Owner)>();
        foreach (var m in type.GetMembers(flags))
        {
            var k = MemberKind(m);
            if (k == "MEMBER") continue;
            rows.Add((m.Name, k, MemberIsStatic(m), MemberSignature(m),
                      m.DeclaringType?.FullName ?? type.FullName ?? ""));
        }

        // An extension method is called instance-style through dotnet:invoke, so
        // it is reported as an instance member with the receiver dropped from the
        // printed parameter list -- otherwise the signature would not match the
        // call the reader is about to write.
        if (extensions && statics != "STATIC")
            foreach (var mi in ExtensionMethodsFor(type))
                rows.Add((mi.Name, "METHOD", false,
                          MemberParams(mi.GetParameters().Skip(1).ToArray())
                              + " => " + MemberTypeName(mi.ReturnType),
                          mi.DeclaringType?.FullName ?? ""));

        IEnumerable<(string Name, string Kind, bool Static, string Sig, string Owner)> result = rows;
        if (kind != null)
            result = result.Where(r => string.Equals(r.Kind, kind, StringComparison.OrdinalIgnoreCase));
        if (!string.IsNullOrEmpty(prefix))
            result = result.Where(r => r.Name.StartsWith(prefix!, StringComparison.OrdinalIgnoreCase));

        LispObject list = Nil.Instance;
        foreach (var r in result
                     .GroupBy(r => r.Name + "|" + r.Sig).Select(g => g.First())
                     .OrderBy(r => r.Name, StringComparer.Ordinal)
                     .ThenBy(r => r.Sig, StringComparer.Ordinal)
                     .Reverse()
                     .ToList())
        {
            var plist = Runtime.List(
                Startup.Keyword("NAME"), new LispString(r.Name),
                Startup.Keyword("KIND"), Startup.Keyword(r.Kind),
                Startup.Keyword("STATIC"), r.Static ? T.Instance : Nil.Instance,
                Startup.Keyword("SIGNATURE"), new LispString(r.Sig),
                Startup.Keyword("DECLARING-TYPE"), new LispString(r.Owner));
            // The sentence the framework ships for this member, when it has been
            // asked for and the file it is in has already been read.
            var summary = documentation
                ? (documentationWait ? DocumentationFor(type, r.Name, wait: true)?.Summary : SummaryFor(type, r.Name))
                : null;
            if (summary != null)
                plist = new Cons(Startup.Keyword("DOCUMENTATION"),
                                 new Cons(new LispString(summary), plist));
            list = new Cons(plist, list);
        }
        return list;
    }


    // ---- Type-name index -------------------------------------------------
    //
    // Completing (dotnet:new "System.Text.Str asks a different question from
    // completing a member: there is no receiver to resolve, only the set of
    // types this image can name. That set changes when an assembly loads, which
    // is the same event the resolve-type cache already watches, so the index
    // rides on the same epoch instead of inventing a second notion of staleness.

    private static volatile int _assemblySetEpoch;
    private static string[]? _typeNameIndex;
    private static int _typeNameIndexEpoch = -1;
    private static readonly object _typeNameIndexLock = new();

    /// <summary>Public type names across loaded assemblies, sorted for prefix search.
    /// Generic arity suffixes are dropped: (dotnet:make-generic-type "...List" ...) is
    /// how a generic is named here, so List`1 would be a name nobody types.</summary>
    private static string[] TypeNameIndex()
    {
        var epoch = _assemblySetEpoch;
        var index = _typeNameIndex;
        if (index != null && _typeNameIndexEpoch == epoch) return index;

        lock (_typeNameIndexLock)
        {
            if (_typeNameIndex != null && _typeNameIndexEpoch == epoch) return _typeNameIndex;

            var names = new HashSet<string>(StringComparer.Ordinal);
            foreach (var assembly in AppDomain.CurrentDomain.GetAssemblies())
            {
                Type[] types;
                try { types = assembly.GetExportedTypes(); }
                catch (System.Reflection.ReflectionTypeLoadException e)
                { types = e.Types.Where(t => t != null).ToArray()!; }
                catch { continue; }

                foreach (var type in types)
                {
                    var full = type?.FullName;
                    if (full == null) continue;
                    int tick = full.IndexOf('`');
                    names.Add(tick >= 0 ? full.Substring(0, tick) : full);
                }
            }
            var sorted = names.ToArray();
            Array.Sort(sorted, StringComparer.OrdinalIgnoreCase);
            _typeNameIndex = sorted;
            _typeNameIndexEpoch = epoch;
            return sorted;
        }
    }

    /// <summary>Index of the first entry not ordered before PREFIX.</summary>
    private static int LowerBound(string[] sorted, string prefix)
    {
        int low = 0, high = sorted.Length;
        while (low < high)
        {
            int mid = (low + high) / 2;
            if (StringComparer.OrdinalIgnoreCase.Compare(sorted[mid], prefix) < 0) low = mid + 1;
            else high = mid;
        }
        return low;
    }

    /// <summary>
    /// <lispdoc>(dotnet:type-names prefix &amp;key limit wait) -- The type names starting with PREFIX, as a list of plists (:name :kind). KIND is :class for a type and :namespace for a name that only leads to more names: completing "System.Te" answers with the namespace "System.Text." as well as the types directly under it, the way a namespace is stepped into one segment at a time. LIMIT caps the result (default 200). With WAIT true the scan of the types that are available but not loaded is finished on the calling thread first, so the second value (complete or not) is true on return. The set is indexed once per change to the loaded assemblies, so a package resolved with nuget:require shows up without restarting.</lispdoc>
    /// </summary>
    [LispDoc("DOTNET:TYPE-NAMES")]
    public static LispObject DotNetTypeNames(LispObject[] args)
    {
        string prefix = (args.Length >= 1 && args[0] is not Nil)
            ? ToStringDesignator(args[0], "DOTNET:TYPE-NAMES") : "";
        int limit = 200;
        bool wait = false;
        for (int i = 1; i + 1 < args.Length; i += 2)
        {
            if (args[i] is Symbol kw && kw.Name == "LIMIT" && args[i + 1] is Fixnum lf)
                limit = (int)lf.Value;
            else if (args[i] is Symbol kww && kww.Name == "WAIT")
                wait = args[i + 1] is not Nil;
        }
        if (wait) FinishMetadataScan();

        // Loaded assemblies answer at once; the metadata scan of what is merely
        // available lands later, and until it does the caller is told the list
        // is partial.
        StartMetadataScan(_assemblySetEpoch);
        var namespaces = new List<string>();
        var seenNamespaces = new HashSet<string>(StringComparer.OrdinalIgnoreCase);
        var seenTypes = new HashSet<string>(StringComparer.Ordinal);
        var types = new List<string>();

        foreach (var sorted in new[] { TypeNameIndex(), _metadataTypeNames })
        {
            if (sorted == null) continue;
            for (int i = LowerBound(sorted, prefix); i < sorted.Length; i++)
            {
                var name = sorted[i];
                if (!name.StartsWith(prefix, StringComparison.OrdinalIgnoreCase)) break;
                var rest = name.Substring(prefix.Length);
                int dot = rest.IndexOf('.');
                if (dot >= 0)
                {
                    // A name that continues past a dot contributes the namespace
                    // it leads into, not itself: one step at a time, or "System."
                    // alone would answer with every type in the framework.
                    var space = name.Substring(0, prefix.Length + dot + 1);
                    if (seenNamespaces.Add(space)) namespaces.Add(space);
                }
                else if (types.Count < limit && seenTypes.Add(name))
                {
                    types.Add(name);
                }
            }
        }
        namespaces.Sort(StringComparer.OrdinalIgnoreCase);
        types.Sort(StringComparer.OrdinalIgnoreCase);

        LispObject result = Nil.Instance;
        var kindNamespace = Startup.Keyword("NAMESPACE");
        var kindClass = Startup.Keyword("CLASS");
        var nameKey = Startup.Keyword("NAME");
        var kindKey = Startup.Keyword("KIND");
        // LIMIT caps the whole answer: the namespaces first, the types in what is left.
        var takenSpaces = namespaces.Take(limit).ToList();
        foreach (var name in Enumerable.Reverse(types.Take(Math.Max(0, limit - takenSpaces.Count)).ToList()))
            result = new Cons(Runtime.List(nameKey, new LispString(name), kindKey, kindClass), result);
        foreach (var space in Enumerable.Reverse(takenSpaces))
            result = new Cons(Runtime.List(nameKey, new LispString(space), kindKey, kindNamespace), result);
        // Second value: whether this is everything. A client that speaks LSP
        // turns a NIL here into isIncomplete, which is how it learns to ask
        // again while the scan is still running.
        return MultipleValues.Values2(result,
                                      TypeNameIndexComplete ? T.Instance : Nil.Instance);
    }


    // ---- Types that are available but not loaded ------------------------
    //
    // The index above answers with what this image has loaded, which is not
    // what a reader is choosing from: (dotnet:new "System.Text.Json. offers
    // nothing until something has pulled that assembly in, even though naming
    // the type would load it -- ResolveDotNetType already loads by namespace
    // prefix when a type is actually used.
    //
    // The gap is discovery, not use, so it is closed by reading metadata rather
    // than by loading: a PEReader over the framework's own directory lists the
    // public types without putting a single assembly into the execution
    // context. Typing stays free of side effects, which is the same line the
    // completion of a receiver holds.
    //
    // Cost is a file scan whose size depends on the machine and on whether the
    // pages are warm, so nothing here waits for it: the scan runs on a
    // background thread and the answer improves when it lands. Callers ask
    // TypeNameIndexComplete and tell their client the list is partial (LSP's
    // isIncomplete), which makes the client ask again as the reader types.

    private static string[]? _metadataTypeNames;
    private static int _metadataEpoch = -1;
#if !NETSTANDARD2_0
    // Only the scan reads this, and the scan is compiled away on the emit-free
    // build (warnings are errors there, and an unread field is one).
    private static int _metadataScanStartedFor = -1;
    private static readonly object _metadataLock = new();
#endif

    /// <summary>Whether the type-name index has its metadata half for the current
    /// assembly set. False while the background scan is still running.</summary>
    internal static bool TypeNameIndexComplete
        => _metadataEpoch == _assemblySetEpoch;

#if !NETSTANDARD2_0
    private static IEnumerable<string> MetadataScanDirectories()
    {
        // The shared framework, found through the assembly every image has.
        var core = typeof(object).Assembly.Location;
        if (!string.IsNullOrEmpty(core))
        {
            var dir = System.IO.Path.GetDirectoryName(core);
            if (dir != null) yield return dir;
        }
        // What this application shipped with.
        var baseDir = AppContext.BaseDirectory;
        if (!string.IsNullOrEmpty(baseDir)) yield return baseDir;
    }

    /// <summary>Public type names in one assembly file, read without loading it.</summary>
    private static void ReadTypeNames(string path, HashSet<string> into)
    {
        using var stream = System.IO.File.OpenRead(path);
        using var reader = new System.Reflection.PortableExecutable.PEReader(stream);
        if (!reader.HasMetadata) return;
        // GetMetadataReader is an extension in System.Reflection.Metadata; this
        // file carries no usings, so it is named in full.
        var metadata = System.Reflection.Metadata.PEReaderExtensions.GetMetadataReader(reader);
        foreach (var handle in metadata.TypeDefinitions)
        {
            var definition = metadata.GetTypeDefinition(handle);
            // Public, top level. A nested type's name is only reachable through
            // its parent, and the parent is already here.
            var visibility = definition.Attributes
                             & System.Reflection.TypeAttributes.VisibilityMask;
            if (visibility != System.Reflection.TypeAttributes.Public) continue;

            var space = metadata.GetString(definition.Namespace);
            var name = metadata.GetString(definition.Name);
            if (string.IsNullOrEmpty(name)) continue;
            int tick = name.IndexOf('`');
            if (tick >= 0) name = name.Substring(0, tick);
            into.Add(string.IsNullOrEmpty(space) ? name : space + "." + name);
        }
    }

    private static void StartMetadataScan(int epoch)
    {
        lock (_metadataLock)
        {
            if (_metadataScanStartedFor == epoch) return;
            _metadataScanStartedFor = epoch;
        }
        System.Threading.Tasks.Task.Run(() => RunMetadataScan(epoch));
    }

    private static void RunMetadataScan(int epoch)
    {
        var names = new HashSet<string>(StringComparer.Ordinal);
        foreach (var directory in MetadataScanDirectories())
        {
            string[] files;
            try { files = System.IO.Directory.GetFiles(directory, "*.dll"); }
            catch { continue; }
            foreach (var file in files)
            {
                try { ReadTypeNames(file, names); }
                catch { /* not a managed assembly, or unreadable: skip it */ }
            }
        }
        var sorted = names.ToArray();
        Array.Sort(sorted, StringComparer.OrdinalIgnoreCase);
        lock (_metadataLock)
        {
            // A load that happened while the scan ran moved the epoch on; the
            // result still describes the files on disk, so it is kept, and
            // the next call starts a fresh scan for the newer epoch. A scan of an older
            // epoch that finishes after a newer one (the background scan and a :WAIT scan
            // overlap) must not take the index back to the older epoch.
            if (epoch < _metadataEpoch) return;
            _metadataTypeNames = sorted;
            _metadataEpoch = epoch;
        }
    }

    /// <summary>Scan on the calling thread until the index is complete for the current
    /// assembly set. The background scan needs a thread-pool thread and starts only once
    /// per epoch, so a caller that must have the complete answer (a test, a tool that
    /// cannot ask again) cannot count on it arriving. The scan itself loads assemblies
    /// the first time (System.Reflection.Metadata), which moves the epoch, so it is
    /// repeated until the epoch holds still (a few rounds at most).</summary>
    private static void FinishMetadataScan()
    {
        for (int round = 0; round < 5 && !TypeNameIndexComplete; round++)
        {
            int epoch = _assemblySetEpoch;
            RunMetadataScan(epoch);
        }
    }
#else
    private static void StartMetadataScan(int epoch) { }
    private static void FinishMetadataScan() { }
#endif

}

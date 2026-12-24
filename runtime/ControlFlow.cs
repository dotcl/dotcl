namespace DotCL;

/// <summary>
/// Exception for block/return-from non-local exit.
/// Tag is compared by reference identity (each block creates a unique object).
/// </summary>
/// <summary>
/// What a local function (LABELS / FLET) that never escapes returns, instead of
/// throwing a BlockReturnException, when it does a RETURN-FROM to a block outside
/// itself. Every direct call of such a function looks at its result: a token is
/// either handed on (the caller is such a function too) or turned into the local
/// return of the block it names. Never visible to Lisp code.
/// </summary>
public sealed class BlockExitToken : LispObject
{
    public readonly LispObject Tag;
    public readonly LispObject Value;
    public BlockExitToken(LispObject tag, LispObject value) { Tag = tag; Value = value; }
    public override string ToString() => "#<block exit>";
}

public class BlockReturnException : Exception
{
    public object Tag { get; }
    public LispObject Value { get; }

    public BlockReturnException(object tag, LispObject value)
        : base("block return")
    {
        Tag = tag;
        Value = value;
    }
}

/// <summary>
/// The process is ending: DOTCL:QUIT, or a script whose error reached the
/// debugger. It unwinds the thread that is running the script to the top, so the
/// cleanup forms of UNWIND-PROTECT run on the way, and the top then exits with
/// Code. Control flow, not a condition: no handler sees it.
/// </summary>
public sealed class ScriptExitException : Exception
{
    public int Code { get; }
    public ScriptExitException(int code) : base("exit") { Code = code; }
}

/// <summary>
/// Exception for catch/throw non-local exit.
/// Tag is compared by EQ (reference identity for most objects).
/// Uses thread-local caching to avoid repeated allocation.
/// </summary>
public class CatchThrowException : Exception
{
    public LispObject Tag { get; private set; }
    public LispObject Value { get; private set; }

    [ThreadStatic]
    private static CatchThrowException? _cached;

    // The cached instance is built empty and filled by Get before every use.
    private CatchThrowException() : base("catch throw")
    {
        Tag = Nil.Instance;
        Value = Nil.Instance;
    }

    public CatchThrowException(LispObject tag, LispObject value)
        : base("catch throw")
    {
        // Called from CIL newobj: return cached instance via static Get
        Tag = tag;
        Value = value;
    }

    /// <summary>Get a (possibly cached) instance. Avoids allocation in hot loops.</summary>
    public static CatchThrowException Get(LispObject tag, LispObject value)
    {
        var ex = _cached ??= new CatchThrowException();
        ex.Tag = tag;
        ex.Value = value;
        return ex;
    }
}

/// <summary>
/// Exception-filter predicate for CATCH: does this in-flight exception target the
/// catch whose tag is TAG? Compiled CATCH runs it as a CIL filter rather than
/// catching every CatchThrowException and rethrowing the ones meant for an outer
/// catch. A rethrow restarts exception dispatch from inside the handler funclet,
/// which stays live while the exception keeps travelling, so N nested catches cost
/// N stacked dispatches; a filter that answers "not mine" leaves the frame
/// untouched and costs nothing. The tree-walk evaluator establishes one CATCH per
/// interpreted call (every function body is a BLOCK), so a THROW out of deep
/// interpreted recursion used to need stack proportional to the depth it crossed
/// and died as an uncatchable .NET StackOverflowException.
/// Returns int because a CIL filter block yields 1 (handle) / 0 (keep looking).
/// </summary>
public static class ControlFlowFilters
{
    /// <summary>What a filter of CATCH, BLOCK, TAGBODY, HANDLER-CASE or
    /// RESTART-CASE matches on: EX, or for a raw .NET exception the non-local
    /// exit its handlers took (the exception is signalled here if no filter
    /// nearer the raise point did), else the error it unwinds as.</summary>
    public static object Transfer(object ex) => Runtime.EffectiveException(ex, false);

    /// <summary>Transfer, for the handler block of the filter that took EX.</summary>
    public static object TakeTransfer(object ex) => Runtime.EffectiveException(ex, true);

    public static int CatchTagMatches(object ex, LispObject tag)
        => ex is CatchThrowException c && Runtime.IsTrueEq(c.Tag, tag) ? 1 : 0;

    /// <summary>Filter predicate for BLOCK: does this non-local RETURN-FROM target
    /// the block whose tag is TAG? Same reasoning as CatchTagMatches: a block that
    /// caught every BlockReturnException to rethrow the ones it did not own paid a
    /// stacked dispatch for each level a return crossed.</summary>
    public static int BlockTagMatches(object ex, LispObject tag)
        => ex is BlockReturnException b && ReferenceEquals(b.Tag, tag) ? 1 : 0;

    /// <summary>A BLOCK or TAGBODY whose tag is a cons, left: the tag's CAR becomes T.
    /// A closure that outlives it and does a RETURN-FROM / GO to it then finds nobody to
    /// catch the transfer; CheckLive turns that into a CONTROL-ERROR (CLHS 5.2: the
    /// consequences are undefined; SBCL signals CONTROL-ERROR) instead of an exception
    /// nothing catches, which ended the process.</summary>
    public static void MarkExited(LispObject tag)
    {
        if (tag is Cons c) c.Car = T.Instance;
    }

    public static bool IsExitToken(LispObject x) => x is BlockExitToken;

    public static LispObject MakeExitToken(LispObject tag, LispObject value)
        => new BlockExitToken(tag, value);

    public static bool TokenTagIs(LispObject token, LispObject tag)
        => ReferenceEquals(((BlockExitToken)token).Tag, tag);

    public static LispObject TokenValue(LispObject token) => ((BlockExitToken)token).Value;

    /// <summary>The exception a token stands for, for a caller that cannot return it
    /// to the block directly.</summary>
    public static Exception TokenException(LispObject token)
    {
        var t = (BlockExitToken)token;
        return new BlockReturnException(t.Tag, t.Value);
    }

    public static void CheckBlockLive(LispObject tag)
    {
        if (tag is Cons c && c.Car is T)
            throw new LispErrorException(new LispControlError(
                "RETURN-FROM: attempt to return from a block that has already exited"));
    }

    public static void CheckTagbodyLive(LispObject tag)
    {
        if (tag is Cons c && c.Car is T)
            throw new LispErrorException(new LispControlError(
                "GO: attempt to go to a tag of a TAGBODY that has already exited"));
    }

    /// <summary>Filter predicate for TAGBODY: does this non-local GO target the
    /// tagbody whose id is ID? Same reasoning as CatchTagMatches.</summary>
    public static int GoTagbodyMatches(object ex, LispObject id)
        => ex is GoException g && ReferenceEquals(g.TagbodyId, id) ? 1 : 0;

    /// <summary>The condition an in-flight exception presents to HANDLER-CASE, or
    /// null when the exception is not one a handler may see (a Lisp non-local exit
    /// passing through). A raw .NET exception is wrapped, exactly as the old
    /// per-catch code did.</summary>
    private static LispObject? ConditionOf(object ex)
    {
        if (ex is LispErrorException lee) return lee.Condition;
        if (ex is Exception e && !Runtime.IsLispControlFlowException(e))
            return Runtime.WrapDotNetExceptionObj(e);
        return null;
    }

    /// <summary>Filter predicate for HANDLER-CASE: the index of the clause that
    /// takes this exception, or -1 for "not mine, keep unwinding".
    ///
    /// TAG identifies this handler-case instance, so its own
    /// HandlerCaseInvocationException (thrown by the handler function
    /// HandlerClusterStack.Signal called) is recognized by identity and carries the
    /// clause index with it. Anything else is matched by type against SPECS, the
    /// clause type specifiers in clause order: first match wins, as CL requires.
    ///
    /// Running this as a CIL filter is what keeps a signal that crosses N nested
    /// handler-cases from costing N stacked exception dispatches: a frame that
    /// answers -1 is never entered, where catching and rethrowing left a live
    /// handler funclet behind at every level (deep recursion with a handler-case
    /// per level died as an uncatchable .NET StackOverflowException at ~20k
    /// frames, a depth the same recursion survives a hundredfold without one).</summary>
    /// <remarks>This is the pre-cluster-identity shape, kept because code compiled
    /// before the change baked a reference to it: a fasl bakes the method token, and
    /// a .sil names it. Same predicate, with the tag and the specifiers passed
    /// separately.</remarks>
    public static int HandlerCaseClause(object ex, object tag, LispObject[] specs)
    {
        if (ex is HandlerCaseInvocationException hci)
            return ReferenceEquals(hci.Tag, tag)
                   && hci.ClauseIndex >= 0 && hci.ClauseIndex < specs.Length
                ? hci.ClauseIndex : -1;
        var cond = ConditionOf(ex);
        if (cond == null) return -1;
        for (int i = 0; i < specs.Length; i++)
            if (Runtime.IsTruthy(Runtime.Typep(cond, specs[i]))) return i;
        return -1;
    }

    /// <summary>HANDLER-CASE clause filter, cluster form: CLUSTER is both the type
    /// specifiers to match against and the identity of this handler-case invocation.
    /// It is allocated once per entry, so it is already unique, and SIGNAL throws
    /// with the cluster it found the clause in. A separate tag object and a separate
    /// specifier array said the same two things and cost 56 bytes on every entry,
    /// signalled or not.</summary>
    public static int HandlerCaseClause(object ex, HandlerBinding[] cluster)
    {
        if (ex is HandlerCaseInvocationException hci)
            return ReferenceEquals(hci.Tag, cluster)
                   && hci.ClauseIndex >= 0 && hci.ClauseIndex < cluster.Length
                ? hci.ClauseIndex : -1;
        var cond = ConditionOf(ex);
        if (cond == null) return -1;
        for (int i = 0; i < cluster.Length; i++)
            if (Runtime.IsTruthy(Runtime.Typep(cond, cluster[i].TypeSpec))) return i;
        return -1;
    }

    /// <summary>Filter predicate for RESTART-CASE: the index of the clause whose
    /// restart this invocation targets, or -1 for "not mine, keep unwinding".
    ///
    /// TAGS holds one unique object per clause, the same objects the LispRestart
    /// entries carry, so INVOKE-RESTART identifies its clause by reference.
    ///
    /// This runs as a CIL filter for the same reason HANDLER-CASE's does: invoking
    /// a restart established far out crosses every restart-case in between, and
    /// catching the invocation only to rethrow it left a live handler funclet at
    /// each one. The cost was quadratic in the number of levels crossed and the
    /// stack it held eventually killed the process.</summary>
    /// <summary>The filter of RESTART-CASE: the index in CLUSTER of the restart EX invokes, or -1. A
    /// restart made without a tag is its own tag.</summary>
    public static int RestartCaseCluster(object ex, LispRestart[] cluster)
    {
        if (ex is not RestartInvocationException rie) return -1;
        for (int i = 0; i < cluster.Length; i++)
            if (ReferenceEquals(rie.Tag, cluster[i].Tag)) return i;
        return -1;
    }

    public static int RestartCaseTag(object ex, object[] tags)
    {
        if (ex is not RestartInvocationException rie) return -1;
        for (int i = 0; i < tags.Length; i++)
            if (ReferenceEquals(rie.Tag, tags[i])) return i;
        return -1;
    }

    /// <summary>The condition object to bind to the clause variable, for an
    /// exception whose filter already answered "mine".</summary>
    public static LispObject HandlerCaseCondition(object ex)
        => ex is HandlerCaseInvocationException hci
            ? hci.Condition
            : ConditionOf(ex) ?? Nil.Instance;
}

/// <summary>
/// Exception for tagbody/go non-local transfer.
/// TagbodyId is compared by reference identity.
/// TargetLabel is the integer index of the target tag within the tagbody.
/// </summary>
public class GoException : Exception
{
    public object TagbodyId { get; }
    public int TargetLabel { get; }

    public GoException(object tagbodyId, int targetLabel)
        : base("go")
    {
        TagbodyId = tagbodyId;
        TargetLabel = targetLabel;
    }
}

/// <summary>
/// Runtime stack of active catch tags. Used by throw to check whether
/// a matching catch exists before throwing CatchThrowException.
/// If no matching catch, throw signals CONTROL-ERROR instead.
/// </summary>
/// <summary>Per-thread state of CATCH / THROW: the catch tags and ThrowReturn's
/// arm, in one thread-static object so the common path reads one TLS slot.</summary>
internal struct TagSlot { internal LispObject Tag; }

internal sealed class CatchState
{
    internal TagSlot[] Tags = new TagSlot[16];
    internal int Count;
    internal LispFunction? ArmFn;
    internal int ArmIdx;
    internal LispObject? Pending;
    internal int AsyncDepth;
}

public static class CatchTagStack
{
    [ThreadStatic]
    private static CatchState? _state;

    internal static CatchState State
    {
        [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
        get => _state ?? NewState();
    }

    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
    private static CatchState NewState() => _state = new CatchState();

    internal static CatchState? StateOrNull => _state;

    /// <summary>Push TAG and return this thread's catch state, to be passed to
    /// Leave (and ThrowReturn.CallNS) so they need not look it up again.</summary>
    [System.Runtime.CompilerServices.MethodImpl((System.Runtime.CompilerServices.MethodImplOptions)512)] // AggressiveOptimization
    public static object Enter(LispObject tag)
    {
        var s = State;
        int n = s.Count;
        if (n == s.Tags.Length) Array.Resize(ref s.Tags, n * 2);
        s.Tags[n].Tag = tag;
        s.Count = n + 1;
        return s;
    }

    public static void Leave(object state)
    {
        var s = System.Runtime.CompilerServices.Unsafe.As<CatchState>(state);
        s.Tags[--s.Count].Tag = null!;
    }

    public static void Push(LispObject tag) => PushIndex(tag);

    public static void Pop()
    {
        var s = _state!;
        s.Tags[--s.Count].Tag = null!;
    }

    public static int PushIndex(LispObject tag)
    {
        var s = State;
        int n = s.Count;
        if (n == s.Tags.Length) Array.Resize(ref s.Tags, n * 2);
        s.Tags[n].Tag = tag;
        s.Count = n + 1;
        return n;
    }

    /// <summary>Index of the innermost entry that the CATCH filter would accept
    /// for TAG (EQ), or -1.</summary>
    public static int InnermostIndex(LispObject tag)
    {
        var s = _state;
        if (s == null) return -1;
        var tags = s.Tags;
        for (int i = s.Count - 1; i >= 0; i--)
            if (Runtime.IsTrueEq(tags[i].Tag, tag)) return i;
        return -1;
    }

    public static bool HasMatchingCatch(LispObject tag)
    {
        var s = _state;
        if (s == null) return false;
        var tags = s.Tags;
        for (int i = s.Count - 1; i >= 0; i--)
            if (Runtime.IsTrueEq(tags[i].Tag, tag)) return true;
        return false;
    }
}

/// <summary>
/// THROW without a .NET exception, for one shape: the CATCH body's value is a
/// call (CallN, "armed" with the callee and the catch's CatchTagStack index) and
/// the callee is a compiled function containing the THROW, which takes the arm
/// on entry (Claim). A THROW in it whose innermost matching catch is the claimed
/// one leaves the function normally (cleanups run as finally blocks) and returns
/// Sentinel, which only ever reaches the CallN that armed it.
/// </summary>
public static unsafe class ThrowReturn
{
    private sealed class SentinelObject : LispObject
    {
        public override string ToString() => "#<throw-return>";
    }

    private static readonly LispObject Sentinel = new SentinelObject();

    /// <summary>Entry of a function that may return Sentinel: the claimed catch
    /// index, or -1. Always disarms.</summary>
    public static int Claim(LispFunction self)
    {
        var s = CatchTagStack.StateOrNull;
        if (s == null) return -1;
        var fn = s.ArmFn;
        if (fn == null) return -1;
        s.ArmFn = null;
        return ReferenceEquals(fn, self) ? s.ArmIdx : -1;
    }

    /// <summary>Whether a THROW of TAG may leave by returning to the claimed catch.</summary>
    public static bool CanReturn(LispObject tag, int claimed)
    {
        if (claimed < 0) return false;
        var s = CatchTagStack.StateOrNull;
        if (s == null || s.AsyncDepth > 0 || claimed >= s.Count) return false;
        var tags = s.Tags;
        for (int i = s.Count - 1; i > claimed; i--)
            if (Runtime.IsTrueEq(tags[i].Tag, tag)) return false;
        return Runtime.IsTrueEq(tags[claimed].Tag, tag);
    }

    /// <summary>The function's exit for such a THROW, after its cleanups ran.</summary>
    public static LispObject Return(LispObject value)
    {
        CatchTagStack.State.Pending = value;
        return Sentinel;
    }

    // Claim, CanReturn and Return with the thread's catch state kept by the
    // caller: ClaimS gives the state (null when nothing is claimed) and
    // ClaimedIndex, read right after it, the claimed index.
    [System.Runtime.CompilerServices.MethodImpl((System.Runtime.CompilerServices.MethodImplOptions)512)] // AggressiveOptimization
    public static object? ClaimS(LispFunction self)
    {
        var s = CatchTagStack.StateOrNull;
        if (s == null) return null;
        var fn = s.ArmFn;
        if (fn == null) return null;
        s.ArmFn = null;
        return ReferenceEquals(fn, self) ? s : null;
    }

    public static int ClaimedIndex(object? state)
        => state == null ? -1 : System.Runtime.CompilerServices.Unsafe.As<CatchState>(state).ArmIdx;

    [System.Runtime.CompilerServices.MethodImpl((System.Runtime.CompilerServices.MethodImplOptions)512)] // AggressiveOptimization
    public static bool CanReturnS(LispObject tag, int claimed, object? state)
    {
        if (claimed < 0) return false;
        var s = System.Runtime.CompilerServices.Unsafe.As<CatchState>(state)!;
        if (s.AsyncDepth > 0 || claimed >= s.Count) return false;
        var tags = s.Tags;
        for (int i = s.Count - 1; i > claimed; i--)
            if (Runtime.IsTrueEq(tags[i].Tag, tag)) return false;
        return Runtime.IsTrueEq(tags[claimed].Tag, tag);
    }

    public static LispObject ReturnS(LispObject value, object? state)
    {
        System.Runtime.CompilerServices.Unsafe.As<CatchState>(state)!.Pending = value;
        return Sentinel;
    }

    /// <summary>Clear the arm around runtime work that may run Lisp code between
    /// arming and the callee's entry (interrupts, stack checks).</summary>
    internal static LispFunction? Disarm()
    {
        var s = CatchTagStack.StateOrNull;
        if (s == null) return null;
        var fn = s.ArmFn;
        s.ArmFn = null;
        return fn;
    }

    internal static void Rearm(LispFunction? fn)
    {
        if (fn != null) CatchTagStack.State.ArmFn = fn;
    }

    private static LispObject Take(CatchState s, LispObject r)
    {
        if (!ReferenceEquals(r, Sentinel)) return r;
        r = s.Pending!;
        s.Pending = null;
        return r;
    }

    /// <summary>Before a CATCH body's direct self-call of a typed entry: arm the callee (the same function) to claim
    /// the catch just entered, so its THROW may return to it instead of raising an exception. Pair with FinishTyped.</summary>
    public static void ArmTyped(LispFunction self, object state)
    {
        var s = System.Runtime.CompilerServices.Unsafe.As<CatchState>(state);
        s.ArmIdx = s.Count - 1; s.ArmFn = self;
    }

    /// <summary>After that call: disarm, and take the value of a THROW that returned.</summary>
    public static LispObject FinishTyped(LispObject r, object state)
    {
        var s = System.Runtime.CompilerServices.Unsafe.As<CatchState>(state);
        s.ArmFn = null;
        return Take(s, r);
    }

    public static bool IsReturned(LispObject r) => ReferenceEquals(r, Sentinel);

    public static LispObject TakePending()
    {
        var s = CatchTagStack.State;
        var r = s.Pending!;
        s.Pending = null;
        return r;
    }

    // A self-call of a function holding a claim: the callee may take it over
    // and return Sentinel, which the caller passes on.
    public static LispObject Forward0(LispFunction fn, int idx)
    {
        if (idx < 0 || fn._func0 == null) return fn.Invoke0();
        var s = CatchTagStack.State;
        s.ArmIdx = idx; s.ArmFn = fn;
        var r = fn.Invoke0();
        s.ArmFn = null;
        return r;
    }

    public static LispObject Forward1(LispFunction fn, LispObject a, int idx)
    {
        if (idx < 0 || fn._func1 == null) return fn.Invoke1(a);
        var s = CatchTagStack.State;
        s.ArmIdx = idx; s.ArmFn = fn;
        var r = fn.Invoke1(a);
        s.ArmFn = null;
        return r;
    }

    public static LispObject Forward2(LispFunction fn, LispObject a, LispObject b, int idx)
    {
        if (idx < 0 || fn._func2 == null) return fn.Invoke2(a, b);
        var s = CatchTagStack.State;
        s.ArmIdx = idx; s.ArmFn = fn;
        var r = fn.Invoke2(a, b);
        s.ArmFn = null;
        return r;
    }

    public static LispObject Forward3(LispFunction fn, LispObject a, LispObject b, LispObject c, int idx)
    {
        if (idx < 0 || fn._func3 == null) return fn.Invoke3(a, b, c);
        var s = CatchTagStack.State;
        s.ArmIdx = idx; s.ArmFn = fn;
        var r = fn.Invoke3(a, b, c);
        s.ArmFn = null;
        return r;
    }

    public static LispObject Forward4(LispFunction fn, LispObject a, LispObject b, LispObject c, LispObject d, int idx)
    {
        if (idx < 0 || fn._func4 == null) return fn.Invoke4(a, b, c, d);
        var s = CatchTagStack.State;
        s.ArmIdx = idx; s.ArmFn = fn;
        var r = fn.Invoke4(a, b, c, d);
        s.ArmFn = null;
        return r;
    }

    public static LispObject Forward0M(LispFunction fn, int mode, int idx)
    {
        if (idx < 0 || fn._func0 == null) return fn.Invoke0M(mode);
        var s = CatchTagStack.State;
        s.ArmIdx = idx; s.ArmFn = fn;
        var r = fn.Invoke0M(mode);
        s.ArmFn = null;
        return r;
    }

    public static LispObject Forward1M(LispFunction fn, LispObject a, int mode, int idx)
    {
        if (idx < 0 || fn._func1 == null) return fn.Invoke1M(a, mode);
        var s = CatchTagStack.State;
        s.ArmIdx = idx; s.ArmFn = fn;
        var r = fn.Invoke1M(a, mode);
        s.ArmFn = null;
        return r;
    }

    public static LispObject Forward2M(LispFunction fn, LispObject a, LispObject b, int mode, int idx)
    {
        if (idx < 0 || fn._func2 == null) return fn.Invoke2M(a, b, mode);
        var s = CatchTagStack.State;
        s.ArmIdx = idx; s.ArmFn = fn;
        var r = fn.Invoke2M(a, b, mode);
        s.ArmFn = null;
        return r;
    }

    public static LispObject Forward3M(LispFunction fn, LispObject a, LispObject b, LispObject c, int mode, int idx)
    {
        if (idx < 0 || fn._func3 == null) return fn.Invoke3M(a, b, c, mode);
        var s = CatchTagStack.State;
        s.ArmIdx = idx; s.ArmFn = fn;
        var r = fn.Invoke3M(a, b, c, mode);
        s.ArmFn = null;
        return r;
    }

    public static LispObject Forward4M(LispFunction fn, LispObject a, LispObject b, LispObject c, LispObject d, int mode, int idx)
    {
        if (idx < 0 || fn._func4 == null) return fn.Invoke4M(a, b, c, d, mode);
        var s = CatchTagStack.State;
        s.ArmIdx = idx; s.ArmFn = fn;
        var r = fn.Invoke4M(a, b, c, d, mode);
        s.ArmFn = null;
        return r;
    }

    public static LispObject Call0(LispFunction fn, int idx)
    {
        if (fn._func0 == null) return fn.Invoke0();
        var s = CatchTagStack.State;
        s.ArmIdx = idx; s.ArmFn = fn;
        LispObject r;
        if (fn._entryKey == 1)
        {
            var saved = LispFunction.CurrentTop;
            try { r = ((delegate*<LispFunction, LispObject>)fn._entry)(fn); GC.KeepAlive(fn); }
            finally { LispFunction.RestoreTop(saved); }
        }
        else r = fn.Invoke0();
        s.ArmFn = null;
        return Take(s, r);
    }

    public static LispObject Call1(LispFunction fn, LispObject a, int idx)
    {
        if (fn._func1 == null) return fn.Invoke1(a);
        var s = CatchTagStack.State;
        s.ArmIdx = idx; s.ArmFn = fn;
        LispObject r;
        if (fn._entryKey == 2)
        {
            var saved = LispFunction.CurrentTop;
            try { r = ((delegate*<LispFunction, LispObject, LispObject>)fn._entry)(fn, a); GC.KeepAlive(fn); }
            finally { LispFunction.RestoreTop(saved); }
        }
        else r = fn.Invoke1(a);
        s.ArmFn = null;
        return Take(s, r);
    }

    public static LispObject Call2(LispFunction fn, LispObject a, LispObject b, int idx)
    {
        if (fn._func2 == null) return fn.Invoke2(a, b);
        var s = CatchTagStack.State;
        s.ArmIdx = idx; s.ArmFn = fn;
        LispObject r;
        if (fn._entryKey == 3)
        {
            var saved = LispFunction.CurrentTop;
            try { r = ((delegate*<LispFunction, LispObject, LispObject, LispObject>)fn._entry)(fn, a, b); GC.KeepAlive(fn); }
            finally { LispFunction.RestoreTop(saved); }
        }
        else r = fn.Invoke2(a, b);
        s.ArmFn = null;
        return Take(s, r);
    }

    public static LispObject Call3(LispFunction fn, LispObject a, LispObject b, LispObject c, int idx)
    {
        if (fn._func3 == null) return fn.Invoke3(a, b, c);
        var s = CatchTagStack.State;
        s.ArmIdx = idx; s.ArmFn = fn;
        LispObject r;
        if (fn._entryKey == 4)
        {
            var saved = LispFunction.CurrentTop;
            try { r = ((delegate*<LispFunction, LispObject, LispObject, LispObject, LispObject>)fn._entry)(fn, a, b, c); GC.KeepAlive(fn); }
            finally { LispFunction.RestoreTop(saved); }
        }
        else r = fn.Invoke3(a, b, c);
        s.ArmFn = null;
        return Take(s, r);
    }

    // CallN for a CATCH entered with CatchTagStack.Enter: STATE is its result,
    // and the catch is the innermost entry.
    [System.Runtime.CompilerServices.MethodImpl((System.Runtime.CompilerServices.MethodImplOptions)512)] // AggressiveOptimization
    public static LispObject Call0S(LispFunction fn, object state)
    {
        if (fn._func0 == null) return fn.Invoke0();
        var s = System.Runtime.CompilerServices.Unsafe.As<CatchState>(state);
        s.ArmIdx = s.Count - 1; s.ArmFn = fn;
        LispObject r;
        if (fn._entryKey == 1)
        {
            var saved = LispFunction.CurrentTop;
            try { r = ((delegate*<LispFunction, LispObject>)fn._entry)(fn); GC.KeepAlive(fn); }
            finally { LispFunction.RestoreTop(saved); }
        }
        else r = fn.Invoke0();
        s.ArmFn = null;
        return Take(s, r);
    }

    [System.Runtime.CompilerServices.MethodImpl((System.Runtime.CompilerServices.MethodImplOptions)512)] // AggressiveOptimization
    public static LispObject Call1S(LispFunction fn, LispObject a, object state)
    {
        if (fn._func1 == null) return fn.Invoke1(a);
        var s = System.Runtime.CompilerServices.Unsafe.As<CatchState>(state);
        s.ArmIdx = s.Count - 1; s.ArmFn = fn;
        LispObject r;
        if (fn._entryKey == 2)
        {
            var saved = LispFunction.CurrentTop;
            try { r = ((delegate*<LispFunction, LispObject, LispObject>)fn._entry)(fn, a); GC.KeepAlive(fn); }
            finally { LispFunction.RestoreTop(saved); }
        }
        else r = fn.Invoke1(a);
        s.ArmFn = null;
        return Take(s, r);
    }

    [System.Runtime.CompilerServices.MethodImpl((System.Runtime.CompilerServices.MethodImplOptions)512)] // AggressiveOptimization
    public static LispObject Call2S(LispFunction fn, LispObject a, LispObject b, object state)
    {
        if (fn._func2 == null) return fn.Invoke2(a, b);
        var s = System.Runtime.CompilerServices.Unsafe.As<CatchState>(state);
        s.ArmIdx = s.Count - 1; s.ArmFn = fn;
        LispObject r;
        if (fn._entryKey == 3)
        {
            var saved = LispFunction.CurrentTop;
            try { r = ((delegate*<LispFunction, LispObject, LispObject, LispObject>)fn._entry)(fn, a, b); GC.KeepAlive(fn); }
            finally { LispFunction.RestoreTop(saved); }
        }
        else r = fn.Invoke2(a, b);
        s.ArmFn = null;
        return Take(s, r);
    }

    [System.Runtime.CompilerServices.MethodImpl((System.Runtime.CompilerServices.MethodImplOptions)512)] // AggressiveOptimization
    public static LispObject Call3S(LispFunction fn, LispObject a, LispObject b, LispObject c, object state)
    {
        if (fn._func3 == null) return fn.Invoke3(a, b, c);
        var s = System.Runtime.CompilerServices.Unsafe.As<CatchState>(state);
        s.ArmIdx = s.Count - 1; s.ArmFn = fn;
        LispObject r;
        if (fn._entryKey == 4)
        {
            var saved = LispFunction.CurrentTop;
            try { r = ((delegate*<LispFunction, LispObject, LispObject, LispObject, LispObject>)fn._entry)(fn, a, b, c); GC.KeepAlive(fn); }
            finally { LispFunction.RestoreTop(saved); }
        }
        else r = fn.Invoke3(a, b, c);
        s.ArmFn = null;
        return Take(s, r);
    }

    [System.Runtime.CompilerServices.MethodImpl((System.Runtime.CompilerServices.MethodImplOptions)512)] // AggressiveOptimization
    public static LispObject Call4S(LispFunction fn, LispObject a, LispObject b, LispObject c, LispObject d, object state)
    {
        if (fn._func4 == null) return fn.Invoke4(a, b, c, d);
        var s = System.Runtime.CompilerServices.Unsafe.As<CatchState>(state);
        s.ArmIdx = s.Count - 1; s.ArmFn = fn;
        LispObject r;
        if (fn._entryKey == 5)
        {
            var saved = LispFunction.CurrentTop;
            try { r = ((delegate*<LispFunction, LispObject, LispObject, LispObject, LispObject, LispObject>)fn._entry)(fn, a, b, c, d); GC.KeepAlive(fn); }
            finally { LispFunction.RestoreTop(saved); }
        }
        else r = fn.Invoke4(a, b, c, d);
        s.ArmFn = null;
        return Take(s, r);
    }

    public static LispObject Call4(LispFunction fn, LispObject a, LispObject b, LispObject c, LispObject d, int idx)
    {
        if (fn._func4 == null) return fn.Invoke4(a, b, c, d);
        var s = CatchTagStack.State;
        s.ArmIdx = idx; s.ArmFn = fn;
        LispObject r;
        if (fn._entryKey == 5)
        {
            var saved = LispFunction.CurrentTop;
            try { r = ((delegate*<LispFunction, LispObject, LispObject, LispObject, LispObject, LispObject>)fn._entry)(fn, a, b, c, d); GC.KeepAlive(fn); }
            finally { LispFunction.RestoreTop(saved); }
        }
        else r = fn.Invoke4(a, b, c, d);
        s.ArmFn = null;
        return Take(s, r);
    }
}

/// <summary>
/// Marks the dynamic extent in which Lisp is running as the continuation of an
/// (ASYNC ...) block, on a thread the async machinery handed the work to.
///
/// It exists for one question: whether a THROW with no CATCH on THIS thread is
/// already an error. Normally it is, and reporting it at the throw site is what
/// keeps a HANDLER-CASE for CONTROL-ERROR around the THROW able to see it. In a
/// continuation it is not: the catch tags of the code that awaited this block
/// are on the awaiting thread's stack, and the exception's route back to them is
/// the Task fault, which is exactly what the continuation's caller turns it
/// into. Deciding "no catcher" here would replace the condition actually being
/// signalled -- the one the awaiting HANDLER-CASE was written for -- with a
/// CONTROL-ERROR about a tag the user never wrote.
///
/// So inside a continuation the check is not skipped, only deferred: the throw
/// travels as a Task fault, DOTNET:AWAIT rethrows it on the awaiting thread, and
/// if no catcher is outstanding THERE it becomes CONTROL-ERROR at that boundary.
///
/// A depth, not a flag: a continuation that awaits an already-completed Task
/// runs the inner continuation inline on the same thread, so these nest.
/// </summary>
public static class AsyncContinuation
{
    public static bool Active => CatchTagStack.StateOrNull is { AsyncDepth: > 0 };

    public static void Enter() => CatchTagStack.State.AsyncDepth++;

    public static void Exit() => CatchTagStack.State.AsyncDepth--;
}

/// <summary>
/// Wraps an exception with source location information (file + line).
/// Nested loads produce a chain of LispSourceExceptions forming a stack trace.
/// </summary>
public class LispSourceException : Exception
{
    public string FilePath { get; }
    public int Line { get; }

    public LispSourceException(string filePath, int line, Exception inner)
        : base($"{filePath}:{line}: {GetRootMessage(inner)}", inner)
    {
        FilePath = filePath;
        Line = line;
    }

    private static string RootMessageOf(Exception ex) => GetRootMessage(ex);

    private static string GetRootMessage(Exception ex)
    {
        // Walk to the innermost non-LispSourceException for the actual error message
        while (ex.InnerException is LispSourceException lse)
            ex = lse.InnerException!;
        // The same words the STORAGE-CONDITION a handler sees carries, not the CLR's
        // "Exception of type 'System.OutOfMemoryException' was thrown."
        if (ex is OutOfMemoryException)
            return "Heap exhausted: the allocation could not be satisfied (STORAGE-CONDITION)";
        return ex.Message;
    }

    /// <summary>
    /// Build a source location trace like:
    ///   file2.lisp:20: Unbound variable: X
    ///     from file1.lisp:10
    /// Innermost (deepest) location first, outermost last.
    /// </summary>
    public string FormatTrace()
    {
        // Collect chain: this -> inner -> inner.inner -> ...
        var chain = new System.Collections.Generic.List<(string file, int line)>();
        Exception cur = this;
        while (cur is LispSourceException lse)
        {
            chain.Add((lse.FilePath, lse.Line));
            cur = lse.InnerException!;
        }
        // Reverse so innermost is first
        chain.Reverse();
        var sb = new System.Text.StringBuilder();
        // An error raised inside a Lisp function is placed at that function's
        // definition rather than at the top-level form that called it, when the
        // definition's place is known for sure.
        var origin = (cur as LispErrorException)?.Origin;
        var (file0, line0) = chain[0];
        if (origin?.Function is { } fn)
        {
            var found = Runtime.DefinitionSourcesForFrame(fn);
            if (found.Count == 1) { file0 = found[0].File; line0 = found[0].Line; }
        }
        sb.AppendLine($"{file0}:{line0}: {RootMessageOf(cur)}");
        if (origin?.Frames is { Length: > 0 } frames)
            for (int i = 0; i < frames.Length; i++)
                sb.AppendLine($"  {i,3}: {frames[i]}");
        for (int i = 1; i < chain.Count; i++)
            sb.AppendLine($"  from {chain[i].file}:{chain[i].line}");
        // Under dotcl:*debug-stacktrace*, append the underlying .NET exception's
        // type and stack trace. Without this a raw .NET exception (e.g.
        // ArrayTypeMismatchException) that unwinds past all Lisp handlers loses
        // its origin entirely: the Lisp backtrace is empty because the frames
        // already unwound.
        if (Startup.DebugStacktrace && cur != null && !string.IsNullOrEmpty(cur.StackTrace))
        {
            sb.AppendLine($"[.NET {cur.GetType().Name}]");
            sb.Append(cur.StackTrace);
        }
        return sb.ToString().TrimEnd();
    }

    /// MSBuild canonical diagnostic so IDEs (VS / Rider / VS Code) surface the
    /// error in their Error List with click-to-navigate (dotcl/dotcl#48):
    ///   file(line): error DOTCL: message
    ///     from outer(line)
    /// The innermost (deepest) frame, where compilation actually failed, is the
    /// clickable canonical error; outer frames are informational `from` lines.
    public string FormatMsBuildDiagnostic()
    {
        var chain = new System.Collections.Generic.List<(string file, int line)>();
        Exception cur = this;
        while (cur is LispSourceException lse)
        {
            chain.Add((lse.FilePath, lse.Line));
            cur = lse.InnerException!;
        }
        chain.Reverse();
        var sb = new System.Text.StringBuilder();
        sb.AppendLine($"{chain[0].file}({chain[0].line}): error DOTCL: {cur.Message}");
        for (int i = 1; i < chain.Count; i++)
            sb.AppendLine($"  from {chain[i].file}({chain[i].line})");
        return sb.ToString().TrimEnd();
    }
}

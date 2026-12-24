namespace DotCL;

/// <summary>
/// Wraps a .NET Thread as a Lisp object.
/// </summary>
public class LispThread : LispObject
{
    public Thread Thread { get; }
    public string ThreadName { get; }
    public LispObject? ReturnValue { get; set; }

    /// <summary>
    /// Functions queued by INTERRUPT-THREAD, to run ON this thread the next time
    /// it notices: which, on .NET, means when a blocking wait it is sitting in
    /// throws ThreadInterruptedException. See Runtime.InterruptThread.
    /// </summary>
    public System.Collections.Concurrent.ConcurrentQueue<LispObject> PendingInterrupts { get; }
        = new System.Collections.Concurrent.ConcurrentQueue<LispObject>();

    /// <summary>0: not in a Lisp blocking wait, 1: in one, 2: INTERRUPT-THREAD
    /// is poking it. See Runtime.EnterInterruptibleWait.</summary>
    internal int WaitState;

    /// <summary>Set before a Thread.Interrupt is sent to this thread by INTERRUPT-THREAD, DESTROY-THREAD or
    /// the thread itself: a wait that ends then may leave the .NET interrupt pending, and
    /// LeaveInterruptibleWait has to absorb it. Zero means none was sent, and the absorbing wait is skipped.</summary>
    internal int PokeSent;

    /// <summary>Set (then the queue is emptied) when the thread body ends, so that a request queued after that point is
    /// taken back by whoever queued it: each queued item raised Runtime.SafepointInterruptsPending, and one nobody
    /// will ever drain would keep every poll in the process on its slow path.</summary>
    internal int Exited;

    internal bool MadeByLisp;

    public LispThread(Thread thread, string name)
    {
        Thread = thread;
        ThreadName = name;
    }

    public override string ToString() => $"#<THREAD \"{ThreadName}\" {(Thread.IsAlive ? "RUNNING" : "FINISHED")}>";
}

/// <summary>
/// Wraps a .NET Monitor-based lock as a Lisp object.
/// .NET's System.Threading.Monitor is re-entrant, so this serves
/// both (bt:make-lock) and (bt:make-recursive-lock).
/// </summary>
public class LispLock : LispObject
{
    public object Monitor { get; } = new object();
    public string LockName { get; }
    public bool Recursive { get; }

    public LispLock(string name, bool recursive = false)
    {
        LockName = name;
        Recursive = recursive;
    }

    public override string ToString() =>
        $"#<{(Recursive ? "RECURSIVE-" : "")}LOCK \"{LockName}\">";
}

/// <summary>
/// Condition variable: wraps Monitor.Wait / Pulse on an internal object.
/// (bordeaux-threads compatible)
/// </summary>
public class LispConditionVariable : LispObject
{
    public object SyncObj { get; } = new object();
    public string CvName { get; }

    public LispConditionVariable(string name) => CvName = name;

    public override string ToString() => $"#<CONDITION-VARIABLE \"{CvName}\">";
}

/// <summary>
/// Counting semaphore: wraps System.Threading.SemaphoreSlim.
/// (bordeaux-threads / SBCL-style)
/// </summary>
public class LispSemaphore : LispObject
{
    public System.Threading.SemaphoreSlim Sem { get; }
    public string SemName { get; }

    public LispSemaphore(string name, int initialCount)
    {
        SemName = name;
        Sem = new System.Threading.SemaphoreSlim(initialCount, int.MaxValue);
    }

    public override string ToString() =>
        $"#<SEMAPHORE \"{SemName}\" count={Sem.CurrentCount}>";
}

/// <summary>
/// A single 64-bit cell supporting lock-free atomic compare-and-swap, increment,
/// and decrement via System.Threading.Interlocked. The atomic concurrency
/// primitive layer (alongside LispLock); bordeaux-threads' atomic-integer is meant
/// to back its counter cell with one of these. Values are treated as signed 64-bit,
/// which covers all realistic counter use (full unsigned-64 would need bit
/// reinterpretation on read).
/// </summary>
public sealed class LispAtomicLong : LispObject
{
    private long _value;
    public LispAtomicLong(long value) => _value = value;

    /// <summary>Atomic read.</summary>
    public long Read() => System.Threading.Interlocked.Read(ref _value);
    /// <summary>Atomic write, returns the new value.</summary>
    public long Write(long v) { System.Threading.Interlocked.Exchange(ref _value, v); return v; }
    /// <summary>CAS: if the current value == old, set to @new and return true.</summary>
    public bool CompareAndSwap(long old, long @new)
        => System.Threading.Interlocked.CompareExchange(ref _value, @new, old) == old;
    /// <summary>Atomic add, returns the new value.</summary>
    public long Add(long delta) => System.Threading.Interlocked.Add(ref _value, delta);

    public override string ToString() => $"#<ATOMIC-LONG {Read()}>";
}

public partial class Runtime
{
    [ThreadStatic]
    private static LispThread? _currentLispThread;

    private static readonly System.Collections.Concurrent.ConcurrentDictionary<int, LispThread>
        _threadRegistry = new();

    // --- atomic-long helpers (dotcl:make-atomic-long et al.) ---
    private static LispAtomicLong AtomicLongArg(LispObject[] args, int i, string fn)
        => (i < args.Length ? args[i] : Nil.Instance) as LispAtomicLong
           ?? throw new LispErrorException(new LispTypeError(
               $"{fn}: not an ATOMIC-LONG", i < args.Length ? args[i] : Nil.Instance,
               T.Instance));
    private static long AtomicLongInt(LispObject o, string fn) => o switch
    {
        Fixnum f => f.Value,
        Bignum b => (long)b.Value,
        _ => throw new LispErrorException(new LispTypeError(
            $"{fn}: integer expected", o, Startup.Sym("INTEGER")))
    };
    private static LispObject AtomicLongResult(long v)
        => Bignum.MakeInteger((System.Numerics.BigInteger)v);

    internal static LispObject MakeAtomicLong(LispObject[] args)
        => new LispAtomicLong(args.Length > 0 && args[0] is not Nil
               ? AtomicLongInt(args[0], "MAKE-ATOMIC-LONG") : 0L);
    internal static LispObject AtomicLongValue(LispObject[] args)
        => AtomicLongResult(AtomicLongArg(args, 0, "ATOMIC-LONG-VALUE").Read());
    internal static LispObject SetAtomicLongValue(LispObject[] args)
        // (set-atomic-long-value al newval) and the (setf atomic-long-value) order
        // (newval al) are both accepted: pick the ATOMIC-LONG and the integer by type.
    {
        var al = (args[0] as LispAtomicLong) ?? (args.Length > 1 ? args[1] as LispAtomicLong : null)
                 ?? throw new LispErrorException(new LispTypeError(
                     "SET-ATOMIC-LONG-VALUE: no ATOMIC-LONG argument", args[0], T.Instance));
        var nv = ReferenceEquals(al, args[0]) ? args[1] : args[0];
        al.Write(AtomicLongInt(nv, "SET-ATOMIC-LONG-VALUE"));
        return nv;
    }
    internal static LispObject AtomicLongCas(LispObject[] args)
        => AtomicLongArg(args, 0, "ATOMIC-LONG-CAS").CompareAndSwap(
               AtomicLongInt(args[1], "ATOMIC-LONG-CAS"),
               AtomicLongInt(args[2], "ATOMIC-LONG-CAS"))
           ? T.Instance : (LispObject)Nil.Instance;
    internal static LispObject AtomicLongIncf(LispObject[] args)
        => AtomicLongResult(AtomicLongArg(args, 0, "ATOMIC-LONG-INCF").Add(
               args.Length > 1 ? AtomicLongInt(args[1], "ATOMIC-LONG-INCF") : 1L));
    internal static LispObject AtomicLongDecf(LispObject[] args)
        => AtomicLongResult(AtomicLongArg(args, 0, "ATOMIC-LONG-DECF").Add(
               -(args.Length > 1 ? AtomicLongInt(args[1], "ATOMIC-LONG-DECF") : 1L)));

    // Typed direct delegates for the hot 1-arg / 2-arg calls (e.g. the compiler's
    // uninterned-var counter increments once per fresh gensym during a compile).
    // A LispAtomicLong argument reuses the array validator by wrapping the single
    // arg; the delta-less form is the common one.
    private static LispAtomicLong AtomicLong1(LispObject o, string fn)
        => o as LispAtomicLong ?? throw new LispErrorException(new LispTypeError(
               $"{fn}: not an ATOMIC-LONG", o, T.Instance));
    internal static LispObject AtomicLongIncf1(LispObject a)
        => AtomicLongResult(AtomicLong1(a, "ATOMIC-LONG-INCF").Add(1L));
    internal static LispObject AtomicLongIncf2(LispObject a, LispObject b)
        => AtomicLongResult(AtomicLong1(a, "ATOMIC-LONG-INCF").Add(AtomicLongInt(b, "ATOMIC-LONG-INCF")));
    internal static LispObject AtomicLongDecf1(LispObject a)
        => AtomicLongResult(AtomicLong1(a, "ATOMIC-LONG-DECF").Add(-1L));
    internal static LispObject AtomicLongDecf2(LispObject a, LispObject b)
        => AtomicLongResult(AtomicLong1(a, "ATOMIC-LONG-DECF").Add(-AtomicLongInt(b, "ATOMIC-LONG-DECF")));

    /// <summary>The stack a thread that runs Lisp code is created with: the size
    /// the main thread gets (Program.cs), on a 64-bit process. The compiler
    /// recurses on the nesting of the code it compiles, and the much smaller
    /// stack .NET gives a new thread by default is used up by a COND of a few
    /// thousand clauses or a few hundred nested LETs. Those compile on the main thread, so the same
    /// code failed only when a SLIME / SLY worker or a bordeaux-threads thread
    /// compiled it. The size is a reservation; pages are committed as the stack
    /// grows. 0 (the default size) on a 32-bit process, where address space for
    /// many such reservations may not exist.</summary>
    internal static int LispThreadStackSize => System.Environment.Is64BitProcess ? 256 * 1024 * 1024 : 0;

    /// <summary>
    /// (bt:make-thread function &key name)
    /// Creates and starts a new thread running FUNCTION.
    /// The new thread does NOT inherit the parent thread's dynamic bindings; it
    /// sees the global (top-level) values of special variables, matching SBCL and
    /// bordeaux-threads. (bt exposes *default-special-bindings* for opting specific
    /// specials in; a worker that needs the parent's stream bindings must establish
    /// them itself, as micros does via its own with-io-redirection.)
    /// </summary>
    public static LispObject MakeThread(LispObject[] args)
    {
        if (args.Length < 1)
            throw new LispErrorException(new LispProgramError("MAKE-THREAD: requires a function"));

        var fn = args[0];
        string name = "Anonymous";
        bool nameSeen = false;
        for (int i = 1; i + 1 < args.Length; i += 2)
        {
            if (!nameSeen && args[i] is Symbol s && s.Name == "NAME")
            {
                name = StringValueOrNull(args[i + 1]) ?? args[i + 1].ToString();
                nameSeen = true;
            }
        }

        LispThread? lispThread = null;
        var thread = new Thread(() =>
        {
            // Publish stable LispThread identity for (current-thread) inside this thread
            _currentLispThread = lispThread;
            // The dynamic-binding stack is [ThreadStatic] and starts empty here, so
            // special-variable reads see their global values (no parent inheritance).
            LispObject? result = null;
            // Establish a top-level ABORT restart for this worker thread, like the
            // REPL does for the main thread (Program.cs), so a concurrency library
            // that terminates a worker via (invoke-restart 'abort) finds one;
            // compute-restarts was empty in worker threads, breaking lparallel's
            // active-worker-replacement (invoke-abort-thread). The stack is
            // [ThreadStatic], so this cluster is private to this thread.
            var abortTag = new object();
            RestartClusterStack.PushCluster(new[] {
                new LispRestart("ABORT", _ => Nil.Instance,
                    description: "Abort this thread.", tag: abortTag) });
            // An error nothing handles ends this thread, not the process: the hook a script run installs for the
            // whole process (print and exit 1) is for the main thread. The thread-local binding is seen by ERROR,
            // by a THROW with no CATCH (a CONTROL-ERROR) and by the functions INTERRUPT-THREAD runs here, as
            // the errors the runtime itself signals already behave (see the catch below).
            var invokeHookSym = Startup.SymInPkg("*INVOKE-DEBUGGER-HOOK*", "DOTCL");
            var userHookSym = Startup.Sym("*DEBUGGER-HOOK*");
            DynamicBindings.Push(invokeHookSym, ConditionSystem.ReportingDebuggerHook(new LispFunction(hookArgs =>
            {
                if (DynamicBindings.TryGet(userHookSym, out var userHook) && userHook is not Nil)
                    return Nil.Instance;
                var w = Console.Error;
                w.WriteLine($"Thread \"{name}\" error: {ConditionText.ScriptLine(hookArgs[0])}");
                w.Flush();
                throw new RestartInvocationException(abortTag, Array.Empty<LispObject>());
            }, "*THREAD-DEBUGGER-HOOK*", 2)));
            Package.EnterInheritedUnit();
            try
            {
                if (fn is LispFunction lfn)
                    result = lfn.Invoke();
                else if (fn is Symbol sym && sym.Function is LispFunction sfn)
                    result = sfn.Invoke();
            }
            catch (RestartInvocationException rie) when (ReferenceEquals(rie.Tag, abortTag))
            {
                // (invoke-restart 'abort) in the worker -> unwind the body and end
                // the thread cleanly, returning NIL.
                result = Nil.Instance;
            }
            catch (System.Threading.ThreadInterruptedException)
            {
                // DESTROY-THREAD. Asking a thread to die is not an error to
                // report: and the caller doing it routinely (bordeaux-threads'
                // WITH-TIMEOUT retires its watchdog this way on every successful
                // body) would otherwise print on every normal completion.
                result = Nil.Instance;
            }
            catch (Exception ex)
            {
                // Don't let thread exceptions crash the process
                var w = Console.Error;
                w.WriteLine($"Thread \"{name}\" error: {ex.Message}");
                if (Startup.DebugStacktrace && !string.IsNullOrEmpty(ex.StackTrace))
                    w.WriteLine(ex.StackTrace);
                w.Flush();
            }
            finally
            {
                DynamicBindings.Pop(invokeHookSym);
                Package.LeaveThreadUnit();
                RestartClusterStack.PopCluster();
                if (lispThread != null)
                {
                    Volatile.Write(ref lispThread.Exited, 1);
                    ReleasePendingInterrupts(lispThread);
                    lispThread.ReturnValue = result ?? Nil.Instance;
                    _threadRegistry.TryRemove(lispThread.Thread.ManagedThreadId, out _);
                }
            }
        }, LispThreadStackSize)
        {
            Name = name,
            IsBackground = true
        };

        lispThread = new LispThread(thread, name) { MadeByLisp = true };
        _threadRegistry[thread.ManagedThreadId] = lispThread;
        thread.Start();
        return lispThread;
    }

    /// <summary>(bt:current-thread) -> thread object</summary>
    public static LispObject CurrentThread(LispObject[] args)
    {
        if (_currentLispThread == null)
        {
            _currentLispThread = new LispThread(Thread.CurrentThread, Thread.CurrentThread.Name ?? "main");
            PruneStoppedThreads();
            _threadRegistry[Thread.CurrentThread.ManagedThreadId] = _currentLispThread;
        }
        return _currentLispThread;
    }

    /// <summary>Drop the entries of threads that have ended. A thread Lisp made
    /// removes itself on the way out; a thread that came from outside (a host
    /// thread that asked for its CURRENT-THREAD) has no such exit, so without
    /// this its entry stayed for the life of the process. Only Stopped threads go:
    /// a thread MAKE-THREAD registered but has not started yet is Unstarted, not
    /// Stopped, and must stay.</summary>
    private static void PruneStoppedThreads()
    {
        var entries = (ICollection<KeyValuePair<int, LispThread>>)_threadRegistry;
        foreach (var kv in _threadRegistry)
            if ((kv.Value.Thread.ThreadState & ThreadState.Stopped) != 0)
                entries.Remove(kv);   // only if the id still maps to this entry
    }

    /// <summary>Number of entries in the thread registry. For tests.</summary>
    public static LispObject ThreadRegistryCount(LispObject[] args)
        => Fixnum.Make(_threadRegistry.Count);

    /// <summary>(bt:thread-alive-p thread) -> boolean</summary>
    public static LispObject ThreadAliveP(LispObject[] args)
    {
        if (args.Length < 1 || args[0] is not LispThread lt)
            throw new LispErrorException(new LispProgramError("THREAD-ALIVE-P: requires a thread"));
        return lt.Thread.IsAlive ? T.Instance : Nil.Instance;
    }

    /// <summary>(dotcl:thread-object thread) -> the underlying System.Threading.Thread,
    /// wrapped as a .NET object so it can be inspected or passed to .NET APIs
    /// (e.g. ManagedThreadId, Priority, IsBackground) (dotcl/dotcl#26).</summary>
    public static LispObject ThreadObject(LispObject[] args)
    {
        if (args.Length < 1 || args[0] is not LispThread lt)
            throw new LispErrorException(new LispProgramError("THREAD-OBJECT: requires a thread"));
        return new LispDotNetObject(lt.Thread);
    }

    /// <summary>
    /// (dotcl:interrupt-thread thread function): queue FUNCTION to run on
    /// THREAD and poke the thread so it notices.
    ///
    /// Delivery is what .NET can offer without VM support: Thread.Interrupt
    /// unblocks a thread sitting in a wait (SLEEP, JOIN, lock/condition-variable/
    /// semaphore) and nothing else. A thread busy in a computation is NOT
    /// interrupted: the function stays queued until that thread next blocks.
    /// This covers the timeout cases that matter in practice (I/O, locks,
    /// condition variables); killing a compute loop needs cooperative safepoints
    /// in generated code, which is a separate, much larger change.
    ///
    /// The function runs on the target thread at the point where the wait was
    /// interrupted, so a non-local exit from it (SIGNAL, THROW, an ABORT
    /// restart) unwinds that thread: which is how a timeout is delivered.
    /// If it returns normally, the interrupted wait gives up and returns.
    /// </summary>
    public static LispObject InterruptThread(LispObject[] args)
    {
        if (args.Length < 2 || args[0] is not LispThread lt)
            throw new LispErrorException(new LispProgramError(
                "INTERRUPT-THREAD: requires a thread and a function"));
        var fn = args[1];
        if (fn is not LispFunction && !(fn is Symbol s && s.Function is LispFunction))
            throw new LispErrorException(new LispProgramError(
                "INTERRUPT-THREAD: second argument must be a function"));
        if (!lt.Thread.IsAlive) return Nil.Instance;
        lt.PendingInterrupts.Enqueue(fn);
        // Tier 2: computing threads see the enqueue at their next safepoint
        // (loop back-edge poll / periodic call check).
        Interlocked.Increment(ref SafepointInterruptsPending);
        if (Volatile.Read(ref lt.Exited) != 0) ReleasePendingInterrupts(lt);
        ConditionSystem.RaisePollGate();
        // Poke only a thread in a Lisp blocking wait: a pending Thread.Interrupt
        // fires in the next wait of any kind, including a lock inside the
        // runtime, and there it ends the thread instead of running FN.
        if (Interlocked.CompareExchange(ref lt.WaitState, 2, 1) == 1)
        {
            Volatile.Write(ref lt.PokeSent, 1);
            try { lt.Thread.Interrupt(); }
            finally { Volatile.Write(ref lt.WaitState, 1); }
        }
        return T.Instance;
    }

    private static LispThread? SelfLispThread()
        => _currentLispThread
           ?? (_threadRegistry.TryGetValue(Thread.CurrentThread.ManagedThreadId, out var reg)
               ? reg : null);

    /// <summary>Around the wait of a blocking primitive that handles
    /// ThreadInterruptedException by running the queued functions.</summary>
    internal static LispThread? EnterInterruptibleWait()
    {
        var self = SelfLispThread();
        if (self == null || InterruptsDeferred()) return null;
        Interlocked.Exchange(ref self.WaitState, 1);
        if (!self.PendingInterrupts.IsEmpty)
        {
            Volatile.Write(ref self.PokeSent, 1);
            Thread.CurrentThread.Interrupt();
        }
        return self;
    }

    /// <summary>How many times the calling thread left an interruptible wait with a poke to absorb
    /// (a Thread.Sleep(0)). A test reads it to see that a wait nobody poked does not yield.</summary>
    [ThreadStatic] public static long WaitAbsorbYields;

    /// <summary>Ends the window and absorbs a poke that arrived after the
    /// wait returned; what it queued stays queued for the next safepoint.</summary>
    internal static void LeaveInterruptibleWait(LispThread? self)
    {
        if (self == null) return;
        while (Interlocked.CompareExchange(ref self.WaitState, 0, 1) != 1)
            Thread.SpinWait(20);
        // The wait is left without a Thread.Sleep(0) (a scheduler yield per wake-up) unless a poke was
        // sent: only then can an interrupt be pending to absorb.
        if (Interlocked.Exchange(ref self.PokeSent, 0) == 0) return;
        WaitAbsorbYields++;
        try { Thread.Sleep(0); }
        catch (ThreadInterruptedException) { }
    }

    /// <summary>Process-wide count of INTERRUPT-THREAD functions enqueued but
    /// not yet run. Zero means no thread anywhere has a pending interrupt.
    /// Loop polls read ConditionSystem.PollGate instead.</summary>
    internal static int SafepointInterruptsPending;

    /// <summary>
    /// Deliver INTERRUPT-THREAD functions to the CURRENT thread at a compiled
    /// -code safepoint. This is what makes INTERRUPT-THREAD reach a thread
    /// that is computing rather than waiting (Tier 2): the blocking
    /// primitives deliver via RunPendingInterrupts when their wait is cut
    /// short, but a compute loop never waits.
    /// </summary>
    internal static void RunPendingInterruptsAtSafepoint()
    {
        var self = SelfLispThread();
        if (self == null || self.PendingInterrupts.IsEmpty || InterruptsDeferred()) return;
        while (self.PendingInterrupts.TryDequeue(out var fn))
        {
            Interlocked.Decrement(ref SafepointInterruptsPending);
            if (ReferenceEquals(fn, s_destroyRequest))
            {
                AbsorbDestroyPoke(self);
                throw new ThreadInterruptedException("destroy-thread");
            }
            if (fn is LispFunction lfn) lfn.Invoke();
            else if (fn is Symbol sym && sym.Function is LispFunction sfn) sfn.Invoke();
        }
    }

    /// <summary>
    /// Run every function INTERRUPT-THREAD queued for the current thread, in
    /// order; return whether there was anything to run. Called from the blocking
    /// primitives when their wait is cut short by Thread.Interrupt. A queued
    /// function that exits non-locally takes the rest of the queue with it;
    /// same as any handler that unwinds.
    ///
    /// A false return means the interrupt was not one of ours: DESTROY-THREAD
    /// also pokes the thread (that is all .NET offers), and its contract is that
    /// the thread dies. Callers rethrow in that case, which is what the
    /// blocking primitives did before INTERRUPT-THREAD existed.
    /// </summary>
    public static bool RunPendingInterrupts()
    {
        // The main thread has no LispThread until someone asks for one, and
        // INTERRUPT-THREAD can only have been handed one that exists: so look
        // it up rather than creating a fresh (empty) one here.
        var self = SelfLispThread();
        if (self == null) return false;
        if (InterruptsDeferred())
        {
            // Only DESTROY-THREAD pokes a wait inside WITHOUT-INTERRUPTS. The
            // wait cannot be resumed, so the thread ends. The rest of the
            // queue runs when the unwind leaves WITHOUT-INTERRUPTS.
            DropDestroyRequests(self);
            return false;
        }
        bool ran = false;
        while (self.PendingInterrupts.TryDequeue(out var fn))
        {
            ran = true;
            Interlocked.Decrement(ref SafepointInterruptsPending);
            if (ReferenceEquals(fn, s_destroyRequest))
                throw new ThreadInterruptedException("destroy-thread");
            if (fn is LispFunction lfn) lfn.Invoke();
            else if (fn is Symbol sym && sym.Function is LispFunction sfn) sfn.Invoke();
        }
        return ran;
    }

    /// <summary>Sentinel queued by DESTROY-THREAD. When either drain dequeues
    /// it, the target thread throws ThreadInterruptedException on itself;
    /// the same control-flow exception a destroy delivers to a waiting
    /// thread: so unwind-protect cleanups run and the thread dies.</summary>
    private static readonly Symbol s_destroyRequest = new Symbol("%DESTROY-THREAD-REQUEST%");

    /// <summary>(bt:destroy-thread thread)
    ///
    /// Thread.Interrupt alone only reaches a thread that is (or next goes)
    /// waiting: a compute-bound thread (lparallel's kill-tasks target shape)
    /// would never die. So also queue a destroy sentinel: the safepoint drain
    /// picks it up at the next loop back-edge / periodic check and the thread
    /// terminates itself from compiled code, running its cleanups on the way
    /// out (that is what fulfills lparallel's :abort push of
    /// task-killed-error to the task's waiters).</summary>
    public static LispObject DestroyThread(LispObject[] args)
    {
        if (args.Length < 1 || args[0] is not LispThread lt)
            throw new LispErrorException(new LispProgramError("DESTROY-THREAD: requires a thread"));
        if (!lt.Thread.IsAlive) return T.Instance;
        // The poke goes out before the request is queued: a thread that takes the request at a safepoint then
        // finds the poke already pending and absorbs it (see RunPendingInterruptsAtSafepoint), so it cannot fire
        // later in a blocking wait of the thread's own cleanups (a contended lock) and cut them short.
        if (lt.MadeByLisp)
        {
            Volatile.Write(ref lt.PokeSent, 1);
            lt.Thread.Interrupt();
        }
        lt.PendingInterrupts.Enqueue(s_destroyRequest);
        Interlocked.Increment(ref SafepointInterruptsPending);
        if (Volatile.Read(ref lt.Exited) != 0) { ReleasePendingInterrupts(lt); return T.Instance; }
        ConditionSystem.RaisePollGate();
        if (lt.MadeByLisp)
        {
            // The thread unwinds on its own (its cleanups close what it holds: a listening socket, a lock); wait a
            // moment for that, as a caller that destroys a server thread and starts the next one at once expects.
            if (!ReferenceEquals(lt.Thread, System.Threading.Thread.CurrentThread)) lt.Thread.Join(250);
        }
        else if (Interlocked.CompareExchange(ref lt.WaitState, 2, 1) == 1)
        {
            // A host thread outlives the destroy and goes back to host code,
            // where a leftover Thread.Interrupt would fire in its next wait.
            Volatile.Write(ref lt.PokeSent, 1);
            try { lt.Thread.Interrupt(); }
            finally { Volatile.Write(ref lt.WaitState, 1); }
        }
        return T.Instance;
    }

    internal static Symbol? InterruptsEnabledSym;

    /// <summary>True inside WITHOUT-INTERRUPTS: DOTCL:*INTERRUPTS-ENABLED* is
    /// NIL on this thread. Read only where an interrupt is about to be
    /// delivered.</summary>
    internal static bool InterruptsDeferred()
    {
        var sym = InterruptsEnabledSym;
        return sym != null && DynamicBindings.TryGet(sym, out var v) && v is Nil;
    }

    /// <summary>Around the outermost host call: a destroy that did not land
    /// while the host thread ran Lisp must not fire in a later call.</summary>
    internal static void DropPendingDestroy()
    {
        if (Volatile.Read(ref SafepointInterruptsPending) == 0) return;
        var self = SelfLispThread();
        if (self == null || self.MadeByLisp || self.PendingInterrupts.IsEmpty) return;
        DropDestroyRequests(self);
    }

    /// <summary>Take back what was queued for a thread that has ended: nothing will drain it, and each item counted
    /// in SafepointInterruptsPending, which keeps PollGate up (and every loop poll on its slow path) while it is not 0.</summary>
    private static void ReleasePendingInterrupts(LispThread lt)
    {
        while (lt.PendingInterrupts.TryDequeue(out _)) Interlocked.Decrement(ref SafepointInterruptsPending);
    }

    /// <summary>The thread has taken a destroy request at a safepoint and is about to unwind. DESTROY-THREAD poked it
    /// (Thread.Interrupt) before queueing the request, and a computing thread never reached a wait that would take
    /// the poke: absorb it here, so it does not fire in the first blocking wait of the thread's cleanups.</summary>
    private static void AbsorbDestroyPoke(LispThread self)
    {
        if (Interlocked.Exchange(ref self.PokeSent, 0) == 0) return;
        try { Thread.Sleep(0); }
        catch (ThreadInterruptedException) { }
    }

    private static void DropDestroyRequests(LispThread self)
    {
        int n = self.PendingInterrupts.Count;
        for (int i = 0; i < n && self.PendingInterrupts.TryDequeue(out var fn); i++)
        {
            if (ReferenceEquals(fn, s_destroyRequest))
                Interlocked.Decrement(ref SafepointInterruptsPending);
            else
                self.PendingInterrupts.Enqueue(fn);
        }
    }

    /// <summary>(bt:thread-name thread) -> string</summary>
    public static LispObject ThreadName(LispObject[] args)
    {
        if (args.Length < 1 || args[0] is not LispThread lt)
            throw new LispErrorException(new LispProgramError("THREAD-NAME: requires a thread"));
        return new LispString(lt.ThreadName);
    }

    /// <summary>(bt:threadp object) -> boolean</summary>
    public static LispObject Threadp(LispObject[] args)
    {
        if (args.Length < 1) return Nil.Instance;
        return args[0] is LispThread ? T.Instance : Nil.Instance;
    }

    /// <summary>(bt:make-lock &optional name) -> lock</summary>
    public static LispObject MakeLock(LispObject[] args)
    {
        string name = (args.Length > 0 ? StringValueOrNull(args[0]) : null) ?? "anonymous";
        return new LispLock(name);
    }

    /// <summary>(bt:acquire-lock lock &optional wait-p timeout-sec) -> boolean</summary>
    public static LispObject AcquireLock(LispObject[] args)
    {
        if (args.Length < 1 || args[0] is not LispLock lk)
            throw new LispErrorException(new LispProgramError("ACQUIRE-LOCK: requires a lock"));
        bool wait = args.Length < 2 || args[1] is not Nil;
        // Optional 3rd arg: timeout in seconds
        if (args.Length >= 3 && args[2] is not Nil)
        {
            var v = args[2];
            double timeoutSec = v switch
            {
                Fixnum f => (double)f.Value,
                SingleFloat sf => sf.Value,
                DoubleFloat df => df.Value,
                Ratio r => Arithmetic.RatioToDouble(r),
                _ => 0.0
            };
            int timeoutMs = Math.Max(0, (int)(timeoutSec * 1000));
            bool entered = System.Threading.Monitor.TryEnter(lk.Monitor, timeoutMs);
            return entered ? T.Instance : Nil.Instance;
        }
        if (wait)
        {
            System.Threading.Monitor.Enter(lk.Monitor);
            return T.Instance;
        }
        return System.Threading.Monitor.TryEnter(lk.Monitor) ? T.Instance : Nil.Instance;
    }

    /// <summary>(bt:release-lock lock)</summary>
    public static LispObject ReleaseLock(LispObject[] args)
    {
        if (args.Length < 1)
            throw new LispErrorException(new LispProgramError("RELEASE-LOCK: requires a lock"));
        return ReleaseLock1(args[0]);
    }

    // 1-arg direct-delegate entry: (acquire-lock lock) with both optionals
    // defaulted, which is what WITH-LOCK-HELD expands to and therefore the shape
    // nearly every acquire takes. Same path AcquireLock runs for one argument
    // (wait defaults true, no timeout), same error for a non-lock. Calls that do
    // pass the optionals still go through the args-array wrapper.
    public static LispObject AcquireLock1(LispObject a)
    {
        if (a is not LispLock lk)
            throw new LispErrorException(new LispProgramError("ACQUIRE-LOCK: requires a lock"));
        System.Threading.Monitor.Enter(lk.Monitor);
        return T.Instance;
    }

    // 1-arg direct-delegate entry (same code path as ReleaseLock with one arg;
    // the not-a-lock case raises the identical error).
    public static LispObject ReleaseLock1(LispObject a)
    {
        if (a is not LispLock lk)
            throw new LispErrorException(new LispProgramError("RELEASE-LOCK: requires a lock"));
        // A lock this thread does not hold is left alone, as SBCL's RELEASE-MUTEX
        // does by default (:IF-NOT-OWNER :PUNT). Monitor.Exit would throw
        // SynchronizationLockException; anypool releases its lock early inside an
        // UNWIND-PROTECT whose cleanup releases it again.
        if (!System.Threading.Monitor.IsEntered(lk.Monitor))
            return Nil.Instance;
        System.Threading.Monitor.Exit(lk.Monitor);
        return T.Instance;
    }

    // (%CAS-SYMBOL-VALUE lock symbol old new): DOTCL:COMPARE-AND-SWAP on a
    // globally special variable. The same read-compare-write the general
    // expansion makes under LOCK (the global CAS lock), with the read and the
    // write done here. The general expansion holds the lock across the Lisp code
    // that reads and writes the place, which in interpreted code is many
    // evaluation steps; every thread waiting on the lock waits for all of them.
    // Returns the value read, as COMPARE-AND-SWAP does.
    public static LispObject CasSymbolValue(LispObject[] args)
    {
        if (args.Length != 4 || args[0] is not LispLock lk || args[1] is not Symbol sym)
            throw new LispErrorException(new LispProgramError("%CAS-SYMBOL-VALUE: requires a lock, a symbol, old and new"));
        lock (lk.Monitor)
        {
            var cur = DynamicBindings.Get(sym);
            if (IsTrueEql(cur, args[2]))
                DynamicBindings.SetChecked(sym, args[3]);
            return cur;
        }
    }

    // (%CAS-CAR cons old new) and (%CAS-CDR cons old new): DOTCL:COMPARE-AND-SWAP
    // on (CAR X) and (CDR X), without the global CAS lock. The comparison stays
    // EQL (see %CAS-EXPAND): read the current value; if it is not EQL to OLD,
    // return it; otherwise swap against the very object read, so a boxed number
    // that is EQL to OLD but not EQ to it still swaps, and retry if another
    // thread changed the cell in between. Returns the value read.
    public static LispObject CasCar(LispObject cell, LispObject old, LispObject @new)
    {
        if (cell is not Cons c)
            throw new LispErrorException(new LispTypeError("COMPARE-AND-SWAP: not a cons", cell, Startup.Sym("CONS")));
        while (true)
        {
            var cur = System.Threading.Volatile.Read(ref c._car);
            if (!IsTrueEql(cur, old)) return cur;
            if (ReferenceEquals(System.Threading.Interlocked.CompareExchange(ref c._car, @new, cur), cur))
                return cur;
        }
    }

    // (%CAS-STRUCT-SLOT struct index old new), (%ATOMIC-DELTA-STRUCT-SLOT struct index delta subtract-p) and the SVREF pair:
    // DOTCL:COMPARE-AND-SWAP / ATOMIC-INCF / ATOMIC-DECF of a structure accessor or an SVREF, lock-free like the cons fields.
    private static LispStruct CasStruct(LispObject o, string who)
        => o as LispStruct ?? throw new LispErrorException(new LispTypeError(who + ": not a structure", o, Startup.Sym("STRUCTURE-OBJECT")));

    public static LispObject CasStructSlot(LispObject a0, LispObject a1, LispObject a2, LispObject a3)
        => CasStruct(a0, "COMPARE-AND-SWAP").CasSlot((int)((Fixnum)a1).Value, a2, a3);

    public static LispObject AtomicDeltaStructSlot(LispObject a0, LispObject a1, LispObject a2, LispObject a3)
        => CasStruct(a0, "ATOMIC-INCF").AtomicDeltaSlot((int)((Fixnum)a1).Value, a2, a3 is not Nil);

    private static LispObject[] SimpleVectorElements(LispObject v, LispObject index, string who, out int i)
    {
        if (v is LispVector lv && lv._numData == null && lv._displacedTo == null && lv._bitData == null && lv._dimensions == null
            && index is Fixnum f && (ulong)f.Value < (ulong)lv._elements.Length)
        {
            i = (int)f.Value;
            return lv._elements;
        }
        throw new LispErrorException(new LispTypeError(who + ": not a simple-vector and an index in range", v, Startup.Sym("SIMPLE-VECTOR")));
    }

    public static LispObject CasSvref(LispObject a0, LispObject a1, LispObject a2, LispObject a3)
    {
        var items = SimpleVectorElements(a0, a1, "COMPARE-AND-SWAP", out int i);
        while (true)
        {
            var raw = System.Threading.Volatile.Read(ref items[i]);
            var cur = raw ?? Nil.Instance;
            if (!IsTrueEql(cur, a2)) return cur;
            if (ReferenceEquals(System.Threading.Interlocked.CompareExchange(ref items[i], a3, raw), raw)) return cur;
        }
    }

    public static LispObject AtomicDeltaSvref(LispObject a0, LispObject a1, LispObject a2, LispObject a3)
    {
        var items = SimpleVectorElements(a0, a1, "ATOMIC-INCF", out int i);
        while (true)
        {
            var raw = System.Threading.Volatile.Read(ref items[i]);
            var r = a3 is Nil ? Add(raw ?? Nil.Instance, a2) : Subtract(raw ?? Nil.Instance, a2);
            if (ReferenceEquals(System.Threading.Interlocked.CompareExchange(ref items[i], r, raw), raw)) return r;
        }
    }

    public static LispObject CasCdr(LispObject cell, LispObject old, LispObject @new)
    {
        if (cell is not Cons c)
            throw new LispErrorException(new LispTypeError("COMPARE-AND-SWAP: not a cons", cell, Startup.Sym("CONS")));
        while (true)
        {
            var cur = System.Threading.Volatile.Read(ref c._cdr);
            if (!IsTrueEql(cur, old)) return cur;
            if (ReferenceEquals(System.Threading.Interlocked.CompareExchange(ref c._cdr, @new, cur), cur))
                return cur;
        }
    }

    // (%ATOMIC-DELTA-CAR cons delta subtract-p) and %ATOMIC-DELTA-CDR:
    // DOTCL:ATOMIC-INCF / ATOMIC-DECF on (CAR X) and (CDR X), as a CAS loop on the
    // field, so they exclude %CAS-CAR / %CAS-CDR on the same cell as the lock did.
    // Returns the new value.
    public static LispObject AtomicDeltaCar(LispObject cell, LispObject delta, LispObject subtract)
    {
        if (cell is not Cons c)
            throw new LispErrorException(new LispTypeError("ATOMIC-INCF: not a cons", cell, Startup.Sym("CONS")));
        while (true)
        {
            var cur = System.Threading.Volatile.Read(ref c._car);
            var r = subtract is Nil ? Add(cur, delta) : Subtract(cur, delta);
            if (ReferenceEquals(System.Threading.Interlocked.CompareExchange(ref c._car, r, cur), cur))
                return r;
        }
    }

    public static LispObject AtomicDeltaCdr(LispObject cell, LispObject delta, LispObject subtract)
    {
        if (cell is not Cons c)
            throw new LispErrorException(new LispTypeError("ATOMIC-INCF: not a cons", cell, Startup.Sym("CONS")));
        while (true)
        {
            var cur = System.Threading.Volatile.Read(ref c._cdr);
            var r = subtract is Nil ? Add(cur, delta) : Subtract(cur, delta);
            if (ReferenceEquals(System.Threading.Interlocked.CompareExchange(ref c._cdr, r, cur), cur))
                return r;
        }
    }

    private static LispObject CasArgs(LispObject[] args, string who, Func<LispObject, LispObject, LispObject, LispObject> fn)
    {
        if (args.Length != 3)
            throw new LispErrorException(new LispProgramError($"{who}: requires three arguments"));
        return fn(args[0], args[1], args[2]);
    }

    // (%ATOMIC-DELTA-SYMBOL-VALUE lock symbol delta subtract-p): DOTCL:ATOMIC-INCF
    // (or ATOMIC-DECF when SUBTRACT-P) on a globally special variable, under LOCK,
    // for the reason CasSymbolValue gives. Returns the new value.
    public static LispObject AtomicDeltaSymbolValue(LispObject[] args)
    {
        if (args.Length != 4 || args[0] is not LispLock lk || args[1] is not Symbol sym)
            throw new LispErrorException(new LispProgramError("%ATOMIC-DELTA-SYMBOL-VALUE: requires a lock, a symbol, a delta and a flag"));
        lock (lk.Monitor)
        {
            var cur = DynamicBindings.Get(sym);
            var r = args[3] is Nil ? Add(cur, args[2]) : Subtract(cur, args[2]);
            DynamicBindings.SetChecked(sym, r);
            return r;
        }
    }

    /// <summary>(bt:thread-join thread) -> thread's return value</summary>
    public static LispObject ThreadJoin(LispObject[] args)
    {
        if (args.Length < 1 || args[0] is not LispThread lt)
            throw new LispErrorException(new LispProgramError("THREAD-JOIN: requires a thread"));
        if (lt.Thread == Thread.CurrentThread)
            throw new LispErrorException(new LispError($"THREAD-JOIN: {lt} cannot join itself"));
        bool interrupted = false;
        var self = EnterInterruptibleWait();
        try { lt.Thread.Join(); }
        catch (System.Threading.ThreadInterruptedException) { interrupted = true; }
        finally { LeaveInterruptibleWait(self); }
        if (interrupted && !RunPendingInterrupts()) throw new System.Threading.ThreadInterruptedException();
        return lt.ReturnValue ?? Nil.Instance;
    }

    /// <summary>(bt:thread-yield): hint to scheduler</summary>
    public static LispObject ThreadYield(LispObject[] args)
    {
        Thread.Yield();
        return T.Instance;
    }

    /// <summary>(bt:make-recursive-lock &optional name) -> lock (re-entrant)</summary>
    public static LispObject MakeRecursiveLock(LispObject[] args)
    {
        string name = (args.Length > 0 ? StringValueOrNull(args[0]) : null) ?? "anonymous";
        return new LispLock(name, recursive: true);
    }

    // --- Condition variables ---

    /// <summary>(bt:make-condition-variable &key name) -> cv</summary>
    public static LispObject MakeConditionVariable(LispObject[] args)
    {
        string name = "anonymous";
        bool nameSeen = false;
        for (int i = 0; i + 1 < args.Length; i += 2)
        {
            if (!nameSeen && args[i] is Symbol s && s.Name == "NAME")
            {
                name = StringValueOrNull(args[i + 1]) ?? args[i + 1].ToString()!;
                nameSeen = true;
            }
        }
        return new LispConditionVariable(name);
    }

    /// <summary>
    /// (bt:condition-wait cv lock &key timeout)
    /// Caller must hold LOCK. Atomically releases lock and waits for notification;
    /// re-acquires lock before returning. Returns T (or NIL on timeout).
    /// </summary>
    public static LispObject ConditionWait(LispObject[] args)
    {
        if (args.Length < 2 || args[0] is not LispConditionVariable cv || args[1] is not LispLock lk)
            throw new LispErrorException(new LispProgramError(
                "CONDITION-WAIT: requires (cv lock)"));
        // Optional :timeout seconds
        double? timeoutSec = null;
        bool timeoutSeen = false;
        for (int i = 2; i + 1 < args.Length; i += 2)
        {
            if (!timeoutSeen && args[i] is Symbol s && s.Name == "TIMEOUT")
            {
                var v = args[i + 1];
                timeoutSec = v switch
                {
                    Fixnum f => (double)f.Value,
                    SingleFloat sf => sf.Value,
                    DoubleFloat df => df.Value,
                    Ratio r => Arithmetic.RatioToDouble(r),
                    _ => (double?)null
                };
                timeoutSeen = true;
            }
        }

        // Enter CV monitor before releasing lock so a concurrent notify
        // cannot slip through between Exit(lock) and Wait(cv.SyncObj).
        System.Threading.Monitor.Enter(cv.SyncObj);
        bool signaled = true;
        bool interrupted = false;
        LispThread? self = null;
        try
        {
            System.Threading.Monitor.Exit(lk.Monitor);
            self = EnterInterruptibleWait();
            if (timeoutSec.HasValue)
                signaled = System.Threading.Monitor.Wait(cv.SyncObj,
                    TimeSpan.FromSeconds(timeoutSec.Value));
            else
                System.Threading.Monitor.Wait(cv.SyncObj);
        }
        catch (System.Threading.ThreadInterruptedException)
        {
            // INTERRUPT-THREAD cut the wait short. The finally below still
            // restores the documented lock state before the queued function
            // runs, so it sees CONDITION-WAIT's normal postcondition.
            interrupted = true;
        }
        finally
        {
            LeaveInterruptibleWait(self);
            System.Threading.Monitor.Exit(cv.SyncObj);
            System.Threading.Monitor.Enter(lk.Monitor);
        }
        if (interrupted)
        {
            if (!RunPendingInterrupts())
                throw new System.Threading.ThreadInterruptedException();
            return Nil.Instance;   // woke without a notification
        }
        return signaled ? T.Instance : Nil.Instance;
    }

    /// <summary>(bt:condition-notify cv): wake one waiter</summary>
    public static LispObject ConditionNotify(LispObject[] args)
    {
        if (args.Length < 1 || args[0] is not LispConditionVariable cv)
            throw new LispErrorException(new LispProgramError("CONDITION-NOTIFY: requires cv"));
        System.Threading.Monitor.Enter(cv.SyncObj);
        try { System.Threading.Monitor.Pulse(cv.SyncObj); }
        finally { System.Threading.Monitor.Exit(cv.SyncObj); }
        return T.Instance;
    }

    /// <summary>(bt:condition-broadcast cv): wake all waiters</summary>
    public static LispObject ConditionBroadcast(LispObject[] args)
    {
        if (args.Length < 1 || args[0] is not LispConditionVariable cv)
            throw new LispErrorException(new LispProgramError("CONDITION-BROADCAST: requires cv"));
        System.Threading.Monitor.Enter(cv.SyncObj);
        try { System.Threading.Monitor.PulseAll(cv.SyncObj); }
        finally { System.Threading.Monitor.Exit(cv.SyncObj); }
        return T.Instance;
    }

    // --- Semaphores ---

    /// <summary>A semaphore token count argument: an integer from MIN up to 2^64-1 as SBCL accepts
    /// (an unsigned-byte 64); anything else is a type error. A value that does not fit the
    /// semaphore's int is saturated to int.MaxValue.</summary>
    private static int SemaphoreTokens(LispObject v, long min, string who, string typeName)
    {
        if (v is Fixnum f && f.Value >= min)
            return f.Value > int.MaxValue ? int.MaxValue : (int)f.Value;
        if (v is Bignum b && b.Value.Sign > 0 && b.Value <= ulong.MaxValue)
            return int.MaxValue;
        throw new LispErrorException(new LispTypeError(
            $"{who}: count must be an integer of {(min == 0 ? "0" : "1")} to 2^64-1", v, Startup.Sym(typeName)));
    }

    /// <summary>(bt:make-semaphore &key name count) -> semaphore</summary>
    public static LispObject MakeSemaphore(LispObject[] args)
    {
        string name = "anonymous";
        int count = 0;
        bool nameSeen = false, countSeen = false;
        for (int i = 0; i + 1 < args.Length; i += 2)
        {
            if (args[i] is Symbol s)
            {
                if (!nameSeen && s.Name == "NAME")
                {
                    name = StringValueOrNull(args[i + 1]) ?? args[i + 1].ToString()!;
                    nameSeen = true;
                }
                else if (!countSeen && s.Name == "COUNT")
                {
                    count = SemaphoreTokens(args[i + 1], 0, "MAKE-SEMAPHORE", "UNSIGNED-BYTE");
                    countSeen = true;
                }
            }
        }
        if (count < 0)
            throw new LispErrorException(new LispProgramError("MAKE-SEMAPHORE: count must be non-negative"));
        return new LispSemaphore(name, count);
    }

    /// <summary>(bt:signal-semaphore sem &optional n): release N tokens (default 1)</summary>
    public static LispObject SignalSemaphore(LispObject[] args)
    {
        if (args.Length < 1 || args[0] is not LispSemaphore sem)
            throw new LispErrorException(new LispProgramError("SIGNAL-SEMAPHORE: requires a semaphore"));
        int n = 1;
        if (args.Length > 1)
        {
            // A positive integer, as SBCL: -1, 0 and 1.5 are type errors.
            n = SemaphoreTokens(args[1], 1, "SIGNAL-SEMAPHORE", "POSITIVE-INTEGER");
        }
        // A count that would pass int.MaxValue stays at int.MaxValue (a saturated count is "unbounded" in practice).
        int room = int.MaxValue - sem.Sem.CurrentCount;
        if (n > room) n = room;
        if (n > 0)
        {
            try { sem.Sem.Release(n); }
            catch (SemaphoreFullException) { }
        }
        return T.Instance;
    }

    /// <summary>(bt:wait-on-semaphore sem &key timeout): acquire 1 token, block if none</summary>
    public static LispObject WaitOnSemaphore(LispObject[] args)
    {
        if (args.Length < 1 || args[0] is not LispSemaphore sem)
            throw new LispErrorException(new LispProgramError("WAIT-ON-SEMAPHORE: requires a semaphore"));
        double? timeoutSec = null;
        bool timeoutSeen = false;
        for (int i = 1; i + 1 < args.Length; i += 2)
        {
            if (!timeoutSeen && args[i] is Symbol s && s.Name == "TIMEOUT")
            {
                var v = args[i + 1];
                timeoutSec = v switch
                {
                    Fixnum f => (double)f.Value,
                    SingleFloat sf => sf.Value,
                    DoubleFloat df => df.Value,
                    Ratio r => Arithmetic.RatioToDouble(r),
                    _ => (double?)null
                };
                timeoutSeen = true;
            }
        }
        bool got = true, interrupted = false;
        var self = EnterInterruptibleWait();
        try
        {
            if (timeoutSec.HasValue)
                got = sem.Sem.Wait(TimeSpan.FromSeconds(timeoutSec.Value));
            else
                sem.Sem.Wait();
        }
        catch (System.Threading.ThreadInterruptedException) { interrupted = true; }
        finally { LeaveInterruptibleWait(self); }
        if (interrupted)
        {
            if (!RunPendingInterrupts()) throw new System.Threading.ThreadInterruptedException();
            return Nil.Instance;   // woke without acquiring
        }
        return got ? T.Instance : Nil.Instance;
    }

    /// <summary>(dotcl:all-threads) -> list of all live LispThread objects</summary>
    public static LispObject AllThreads(LispObject[] args)
    {
        CurrentThread([]);  // Ensure main thread is registered
        PruneStoppedThreads();
        LispObject result = Nil.Instance;
        foreach (var lt in _threadRegistry.Values)
            if (lt.Thread.IsAlive)   // a finished thread may linger until its finally prunes
                result = new Cons(lt, result);
        return result;
    }

    /// <summary>(dotcl:lockp x) -> T if X is a lock (recursive or not).</summary>
    public static LispObject Lockp(LispObject[] args)
        => args.Length > 0 && args[0] is LispLock ? T.Instance : Nil.Instance;

    /// <summary>(dotcl:recursive-lock-p x) -> T if X is a recursive lock.</summary>
    public static LispObject RecursiveLockP(LispObject[] args)
        => args.Length > 0 && args[0] is LispLock { Recursive: true } ? T.Instance : Nil.Instance;

    internal static void RegisterThreadBuiltins()
    {
        Emitter.CilAssembler.RegisterFunction("%MAKE-THREAD",
            new LispFunction(Runtime.MakeThread, "%MAKE-THREAD"));
        Emitter.CilAssembler.RegisterFunction("%CURRENT-THREAD",
            new LispFunction(Runtime.CurrentThread, "%CURRENT-THREAD"));
        Emitter.CilAssembler.RegisterFunction("%THREAD-ALIVE-P",
            new LispFunction(Runtime.ThreadAliveP, "%THREAD-ALIVE-P"));
        Emitter.CilAssembler.RegisterFunction("%DESTROY-THREAD",
            new LispFunction(Runtime.DestroyThread, "%DESTROY-THREAD"));
        Emitter.CilAssembler.RegisterFunction("%THREAD-NAME",
            new LispFunction(Runtime.ThreadName, "%THREAD-NAME"));
        Emitter.CilAssembler.RegisterFunction("%THREADP",
            new LispFunction(Runtime.Threadp, "%THREADP"));
        Emitter.CilAssembler.RegisterFunction("%ALL-THREADS",
            new LispFunction(Runtime.AllThreads, "%ALL-THREADS"));
        Emitter.CilAssembler.RegisterFunction("%THREAD-REGISTRY-COUNT",
            new LispFunction(Runtime.ThreadRegistryCount, "%THREAD-REGISTRY-COUNT"));
        Emitter.CilAssembler.RegisterFunction("%LOCKP",
            new LispFunction(Runtime.Lockp, "%LOCKP"));
        Emitter.CilAssembler.RegisterFunction("%RECURSIVE-LOCK-P",
            new LispFunction(Runtime.RecursiveLockP, "%RECURSIVE-LOCK-P"));
        Emitter.CilAssembler.RegisterFunction("%MAKE-LOCK",
            new LispFunction(Runtime.MakeLock, "%MAKE-LOCK"));
        // The % variants are what compiled code calls; give them the same 1-arg
        // direct delegates as the DOTCL-package registrations in Startup.
        var pctAcquire = new LispFunction(Runtime.AcquireLock, "%ACQUIRE-LOCK");
        pctAcquire.SetDirectDelegate((Func<LispObject, LispObject>)Runtime.AcquireLock1);
        Emitter.CilAssembler.RegisterFunction("%ACQUIRE-LOCK", pctAcquire);
        var pctRelease = new LispFunction(Runtime.ReleaseLock, "%RELEASE-LOCK");
        pctRelease.SetDirectDelegate((Func<LispObject, LispObject>)Runtime.ReleaseLock1);
        Emitter.CilAssembler.RegisterFunction("%RELEASE-LOCK", pctRelease);
        Emitter.CilAssembler.RegisterFunction("%CAS-SYMBOL-VALUE",
            new LispFunction(Runtime.CasSymbolValue, "%CAS-SYMBOL-VALUE", 4));
        foreach (var (name4, fn4) in new (string, Func<LispObject, LispObject, LispObject, LispObject, LispObject>)[] {
                     ("%CAS-STRUCT-SLOT", Runtime.CasStructSlot), ("%ATOMIC-DELTA-STRUCT-SLOT", Runtime.AtomicDeltaStructSlot),
                     ("%CAS-SVREF", Runtime.CasSvref), ("%ATOMIC-DELTA-SVREF", Runtime.AtomicDeltaSvref) })
        {
            var f4 = fn4;
            var lf4 = new LispFunction(args => f4(args[0], args[1], args[2], args[3]), name4, 4);
            lf4.SetDirectDelegate(f4);
            Emitter.CilAssembler.RegisterFunction(name4, lf4);
        }
        Emitter.CilAssembler.RegisterFunction("%ATOMIC-DELTA-SYMBOL-VALUE",
            new LispFunction(Runtime.AtomicDeltaSymbolValue, "%ATOMIC-DELTA-SYMBOL-VALUE", 4));
        foreach (var (name, fn) in new (string, Func<LispObject, LispObject, LispObject, LispObject>)[] {
                     ("%CAS-CAR", Runtime.CasCar), ("%CAS-CDR", Runtime.CasCdr),
                     ("%ATOMIC-DELTA-CAR", Runtime.AtomicDeltaCar), ("%ATOMIC-DELTA-CDR", Runtime.AtomicDeltaCdr) })
        {
            var who = name;
            var lf = new LispFunction(args => Runtime.CasArgs(args, who, fn), name, 3);
            lf.SetDirectDelegate(fn);
            Emitter.CilAssembler.RegisterFunction(name, lf);
        }
        Emitter.CilAssembler.RegisterFunction("%THREAD-JOIN",
            new LispFunction(Runtime.ThreadJoin, "%THREAD-JOIN"));
        Emitter.CilAssembler.RegisterFunction("%THREAD-YIELD",
            new LispFunction(Runtime.ThreadYield, "%THREAD-YIELD"));
        Emitter.CilAssembler.RegisterFunction("%MAKE-RECURSIVE-LOCK",
            new LispFunction(Runtime.MakeRecursiveLock, "%MAKE-RECURSIVE-LOCK"));
        Emitter.CilAssembler.RegisterFunction("%MAKE-CONDITION-VARIABLE",
            new LispFunction(Runtime.MakeConditionVariable, "%MAKE-CONDITION-VARIABLE"));
        Emitter.CilAssembler.RegisterFunction("%CONDITION-WAIT",
            new LispFunction(Runtime.ConditionWait, "%CONDITION-WAIT"));
        Emitter.CilAssembler.RegisterFunction("%CONDITION-NOTIFY",
            new LispFunction(Runtime.ConditionNotify, "%CONDITION-NOTIFY"));
        Emitter.CilAssembler.RegisterFunction("%CONDITION-BROADCAST",
            new LispFunction(Runtime.ConditionBroadcast, "%CONDITION-BROADCAST"));
        Emitter.CilAssembler.RegisterFunction("%MAKE-SEMAPHORE",
            new LispFunction(Runtime.MakeSemaphore, "%MAKE-SEMAPHORE"));
        Emitter.CilAssembler.RegisterFunction("%SIGNAL-SEMAPHORE",
            new LispFunction(Runtime.SignalSemaphore, "%SIGNAL-SEMAPHORE"));
        Emitter.CilAssembler.RegisterFunction("%WAIT-ON-SEMAPHORE",
            new LispFunction(Runtime.WaitOnSemaphore, "%WAIT-ON-SEMAPHORE"));
    }
}

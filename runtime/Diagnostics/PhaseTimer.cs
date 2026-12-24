using System.Collections.Concurrent;
using System.Runtime.CompilerServices;

namespace DotCL.Diagnostics;

/// <summary>
/// Opt-in phase profiler for the compile pipeline. Accumulates elapsed time and
/// a call count per named phase. Enabled by env var DOTCL_PHASE_PROF=1.
///
/// The point is to answer "where does compiling a large file actually go?"
/// without touching the Lisp compiler: COMPILE-FILE's loop crosses the phase
/// boundaries in C# (read a form, compile it to an instruction list, maybe run
/// it at compile time, hand it to the fasl backend), so timing them here splits
/// the total without the direct-delegate problem that makes wrapping Lisp
/// functions unreliable.
///
/// Nesting is not modelled: each site measures its own span, and sites are
/// chosen so they do not contain one another. Sum of phases ~ wall time.
///
/// Usage from Lisp:
///   (dotcl:phase-report)          -> prints phases, slowest first
///   (dotcl:phase-report-reset)    -> zero all phases
///
/// When disabled (default) Time() runs the action with one branch of overhead.
/// </summary>
public static class PhaseTimer
{
    public static readonly bool Enabled =
        System.Environment.GetEnvironmentVariable("DOTCL_PHASE_PROF") == "1";

    private sealed class Bucket { public long Ticks; public long Count; }

    private static readonly ConcurrentDictionary<string, Bucket> _phases = new();

    /// <summary>Run ACTION, charging its elapsed time to PHASE.</summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static T Time<T>(string phase, System.Func<T> action)
    {
        if (!Enabled) return action();
        var start = System.Diagnostics.Stopwatch.GetTimestamp();
        try { return PassTimer.Time("cs:" + phase, action); }
        finally { Charge(phase, System.Diagnostics.Stopwatch.GetTimestamp() - start); }
    }

    /// <summary>Void form of <see cref="Time{T}"/>.</summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static void Time(string phase, System.Action action)
    {
        if (!Enabled) { action(); return; }
        var start = System.Diagnostics.Stopwatch.GetTimestamp();
        try { PassTimer.Time<int>("cs:" + phase, () => { action(); return 0; }); }
        finally { Charge(phase, System.Diagnostics.Stopwatch.GetTimestamp() - start); }
    }

    [MethodImpl(MethodImplOptions.NoInlining)]
    private static void Charge(string phase, long ticks)
    {
        var b = _phases.GetOrAdd(phase, _ => new Bucket());
        System.Threading.Interlocked.Add(ref b.Ticks, ticks);
        System.Threading.Interlocked.Increment(ref b.Count);
    }

    public static IReadOnlyList<(string Phase, double Seconds, long Count)> Snapshot()
    {
        var freq = (double)System.Diagnostics.Stopwatch.Frequency;
        var rows = new List<(string, double, long)>(_phases.Count);
        foreach (var kvp in _phases)
            rows.Add((kvp.Key, kvp.Value.Ticks / freq, kvp.Value.Count));
        rows.Sort((a, b) => b.Item2.CompareTo(a.Item2));
        return rows;
    }

    public static void Reset() => _phases.Clear();
}

/// <summary>
/// Opt-in profiler of the compiler's own stages, by exclusive time: a stage is charged the time
/// that passes while it is the innermost running stage, so nested stages (a LET form that
/// compiles its body, a macro expansion inside it) do not count twice and the rows add up to
/// the time inside the outermost stage. Per stage: calls, exclusive and inclusive time, and the
/// longest single inclusive run. Enabled by DOTCL_PHASE_PROF=1 like <see cref="PhaseTimer"/>;
/// the Lisp compiler asks %PASS-PROF-ENABLED-P once at load and only then wraps its stages, so
/// when it is off the cost is one test of a special variable per stage entry.
/// Print with (dotcl:phase-report).
/// </summary>
public static class PassTimer
{
    public static readonly bool Enabled = PhaseTimer.Enabled;

    private sealed class Row { public long Calls, Excl, Incl, Max; }
    private sealed class Frame { public string Name = ""; public long Start; public long Child; }

    private static readonly System.Collections.Generic.Dictionary<string, Row> _rows = new();
    private static readonly object _lock = new();
    [System.ThreadStatic] private static System.Collections.Generic.List<Frame>? t_stack;

    public static T Time<T>(string name, System.Func<T> action)
    {
        var stack = t_stack ??= new System.Collections.Generic.List<Frame>();
        var f = new Frame { Name = name, Start = System.Diagnostics.Stopwatch.GetTimestamp() };
        stack.Add(f);
        try { return action(); }
        finally
        {
            long now = System.Diagnostics.Stopwatch.GetTimestamp();
            stack.RemoveAt(stack.Count - 1);
            long incl = now - f.Start;
            if (stack.Count > 0) stack[stack.Count - 1].Child += incl;
            lock (_lock)
            {
                if (!_rows.TryGetValue(name, out var r)) _rows[name] = r = new Row();
                r.Calls++; r.Excl += incl - f.Child; r.Incl += incl;
                if (incl > r.Max) r.Max = incl;
            }
        }
    }

    public static System.Collections.Generic.IReadOnlyList<(string Name, long Calls, double Excl, double Incl, double Max)> Snapshot()
    {
        var freq = (double)System.Diagnostics.Stopwatch.Frequency;
        var rows = new System.Collections.Generic.List<(string, long, double, double, double)>();
        lock (_lock)
            foreach (var kv in _rows)
                rows.Add((kv.Key, kv.Value.Calls, kv.Value.Excl / freq, kv.Value.Incl / freq, kv.Value.Max / freq));
        rows.Sort((a, b) => b.Item3.CompareTo(a.Item3));
        return rows;
    }

    public static void Reset() { lock (_lock) _rows.Clear(); }
}

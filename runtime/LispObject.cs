namespace DotCL;

// DebuggerDisplay makes every Lisp value read as its printed form in the VS
// Locals/Watch/hover windows (e.g. (1 2 3), 42, "foo") instead of the boxed
// .NET type. ToString() on each subclass yields that form and is side-effect
// free and depth-guarded (see Cons). The debugger applies a base type's
// DebuggerDisplay to derived instances lacking their own.
[System.Diagnostics.DebuggerDisplay("{ToString(),nq}")]
public abstract class LispObject
{
    public abstract override string ToString();
}

// Debug-only representation of a boxed lexical variable (one that is both
// mutated and captured by a closure). In normal builds such a variable lives in
// a LispObject[1] heap cell; under DOTCL_EMIT_PDB the compiler emits this named
// class instead, so the VS Locals window shows the variable's value directly
// (via DebuggerDisplay) rather than a one-element array. It is purely a
// display/representation choice and is never mixed with LispObject[] boxes
// within a single (debug) compilation. Not a LispObject: it holds one.
[System.Diagnostics.DebuggerDisplay("{Value}")]
public sealed class LispBox
{
    public LispObject Value;
    public LispBox(LispObject value) { Value = value; }
}

/// <summary>The cell of a variable that a closure captures and assigns and that is
/// declared FIXNUM: it holds the value as a raw long, so an assignment stores no boxed
/// number and a read in the fixnum lane needs no unboxing. Not a LispObject.</summary>
public sealed class LongBox
{
    public long Value;
    public LongBox(long value) { Value = value; }
}

/// <summary>The value an (:ONCE ...) instruction computed, held by its
/// compilation unit (see CilAssembler.HandleOnce). Not a LispObject: it holds one.</summary>
public sealed class OnceCell
{
    public LispObject? Value;
}

public sealed class Cons : LispObject
{
    // Fields behind the properties so DOTCL:COMPARE-AND-SWAP can hand them to
    // Interlocked.CompareExchange by ref (Runtime.CasCar / CasCdr); C# cannot
    // take a ref to a property.
    internal LispObject _car = null!;
    internal LispObject _cdr = null!;

#if DEBUG
    public LispObject Car { get => _car; set { Runtime.AssertNotTableTNil(value); _car = value; } }
    public LispObject Cdr { get => _cdr; set { Runtime.AssertNotTableTNil(value); _cdr = value; } }
#else
    public LispObject Car { get => _car; set => _car = value; }
    public LispObject Cdr { get => _cdr; set => _cdr = value; }
#endif

    public Cons(LispObject car, LispObject cdr)
    {
        Car = car;
        Cdr = cdr;
        DotCL.Diagnostics.AllocCounter.Inc("Cons");
    }

    [ThreadStatic] private static int _printDepth;
    private const int MaxPrintDepth = 256;

    public override string ToString()
    {
        if (_printDepth >= MaxPrintDepth) return "(...)";
        _printDepth++;
        try
        {
            var parts = new List<string>();
            LispObject current = this;
            var visited = new HashSet<Cons>(ReferenceEqualityComparer.Instance);
            while (current is Cons c)
            {
                if (!visited.Add(c)) { parts.Add("..."); break; }
                parts.Add(c.Car.ToString());
                current = c.Cdr;
            }
            if (current is Nil || (current is Cons))
                return $"({string.Join(" ", parts)})";
            else
                return $"({string.Join(" ", parts)} . {current})";
        }
        finally { _printDepth--; }
    }
}

public sealed class Nil : LispObject
{
    public static readonly Nil Instance = new Nil();
    private Nil() { }
    public override string ToString() => "NIL";
}

public sealed class T : LispObject
{
    public static readonly T Instance = new T();
    private T() { }
    public override string ToString() => "T";
}

/// <summary>The value STANDARD-INSTANCE-ACCESS answers for a slot that is unbound
/// (AMOP's unbound marker), and the value that makes a slot unbound when written
/// there. One object; DOTCL-MOP:UNBOUND-SLOT-MARKER returns it.</summary>
public sealed class UnboundSlotMarker : LispObject
{
    public static readonly UnboundSlotMarker Instance = new();
    private UnboundSlotMarker() { }
    public override string ToString() => "#<unbound slot>";
}

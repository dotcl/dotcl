namespace DotCL;

// Type tests built once from a type specifier and reused.
//
// TYPEP interprets its specifier on every call: a symbol goes through a chain
// of class-table, deftype-table and built-in-name checks before the one that
// decides, and (OR NULL FOO) does that for each branch. Structure slot type
// checks and code that tests against a type known only at run time ask the
// same few specifiers over and over, so the decision is worked out once per
// specifier here and kept.
//
// The built tests only ever answer where every path of the general TYPEP
// provably arrives at the same answer; anything else, including every object
// kind with a class-based rule (instances, conditions, class metaobjects,
// .NET objects), is handed back to the general TYPEP. A test built for a
// symbol depends on the class and deftype tables and on the symbol's home
// package, and is rebuilt when any of those changes.
public static partial class Runtime
{
    internal abstract class TypeTest
    {
        internal abstract bool Test(LispObject obj);
    }

    /// <summary>The general TYPEP, for what the built tests do not cover.</summary>
    private sealed class GeneralTypeTest : TypeTest
    {
        private readonly LispObject _spec;
        internal GeneralTypeTest(LispObject spec) { _spec = spec; }
        internal override bool Test(LispObject obj) => TypepGeneral(obj, _spec) is not Nil;
    }

    private sealed class ConstTypeTest : TypeTest
    {
        internal static readonly ConstTypeTest True = new(true), False = new(false);
        private readonly bool _value;
        private ConstTypeTest(bool value) { _value = value; }
        internal override bool Test(LispObject obj) => _value;
    }

    /// <summary>A symbol leaf inside a compound specifier: asks TYPEP of the
    /// symbol at test time, so the compound test itself never goes stale.</summary>
    private sealed class SymbolLeafTypeTest : TypeTest
    {
        private readonly Symbol _sym;
        internal SymbolLeafTypeTest(Symbol sym) { _sym = sym; }
        internal override bool Test(LispObject obj)
        {
            var t = SymbolTypeTest(_sym);
            return t != null ? t.Test(obj) : TypepGeneral(obj, _sym) is not Nil;
        }
    }

    private sealed class OrTypeTest : TypeTest
    {
        private readonly TypeTest[] _parts;
        internal OrTypeTest(TypeTest[] parts) { _parts = parts; }
        internal override bool Test(LispObject obj)
        {
            foreach (var p in _parts) if (p.Test(obj)) return true;
            return false;
        }
    }

    private sealed class AndTypeTest : TypeTest
    {
        private readonly TypeTest[] _parts;
        internal AndTypeTest(TypeTest[] parts) { _parts = parts; }
        internal override bool Test(LispObject obj)
        {
            foreach (var p in _parts) if (!p.Test(obj)) return false;
            return true;
        }
    }

    private sealed class NotTypeTest : TypeTest
    {
        private readonly TypeTest _part;
        internal NotTypeTest(TypeTest part) { _part = part; }
        internal override bool Test(LispObject obj) => !_part.Test(obj);
    }

    private sealed class MemberTypeTest : TypeTest
    {
        private readonly LispObject[] _items;
        internal MemberTypeTest(LispObject[] items) { _items = items; }
        internal override bool Test(LispObject obj)
        {
            foreach (var x in _items) if (IsTrueEql(obj, x)) return true;
            return false;
        }
    }

    /// <summary>(INTEGER low high) with fixnum bounds; a non-fixnum object goes
    /// to the general TYPEP.</summary>
    private sealed class FixnumRangeTypeTest : TypeTest
    {
        private readonly long _lo, _hi;
        private readonly LispObject _spec;
        internal FixnumRangeTypeTest(long lo, long hi, LispObject spec) { _lo = lo; _hi = hi; _spec = spec; }
        internal override bool Test(LispObject obj)
            => obj is Fixnum f ? f.Value >= _lo && f.Value <= _hi
             // Only an integer can be in an integer range: another plain object or a structure is not, without
             // the general TYPEP (a bignum can be, when a bound is open).
             : obj is not Bignum && (IsPlainTypepObject(obj) || obj is LispInstance || LispStruct.TryAs(obj, out _)) ? false
             : TypepGeneral(obj, _spec) is not Nil;
    }

    /// <summary>(UNSIGNED-BYTE n) / (SIGNED-BYTE n): bounds in a long for a
    /// fixnum, in BigInteger for a bignum (null is unbounded).</summary>
    private sealed class IntegerBoundsTypeTest : TypeTest
    {
        private readonly long _lo, _hi;
        private readonly System.Numerics.BigInteger? _bigLo, _bigHi;
        private readonly LispObject _spec;
        internal IntegerBoundsTypeTest(System.Numerics.BigInteger? lo, System.Numerics.BigInteger? hi, LispObject spec)
        {
            _bigLo = lo; _bigHi = hi; _spec = spec;
            _lo = lo is { } l && l > long.MinValue ? (long)l : long.MinValue;
            _hi = hi is { } h && h < long.MaxValue ? (long)h : long.MaxValue;
        }
        internal override bool Test(LispObject obj)
        {
            if (obj is Fixnum f) return f.Value >= _lo && f.Value <= _hi;
            if (obj is Bignum b)
                return (_bigLo is not { } lo || b.Value >= lo) && (_bigHi is not { } hi || b.Value <= hi);
            return IsPlainTypepObject(obj) || LispStruct.TryAs(obj, out _) ? false : TypepGeneral(obj, _spec) is not Nil;
        }
    }

    /// <summary>Objects whose TYPEP against a symbol is decided by their .NET
    /// representation alone: no class precedence list, name match, or
    /// metaobject rule applies to them in the general TYPEP.</summary>
    private static bool IsPlainTypepObject(LispObject obj)
        => obj is Nil || obj is T || obj is Fixnum || obj is Cons || obj is Symbol
           || obj is LispString || obj is LispChar || obj is LispVector
           || obj is Bignum || obj is DoubleFloat || obj is SingleFloat || obj is Ratio;

    /// <summary>A COMMON-LISP type name whose general TYPEP answer is this
    /// predicate for plain objects and structures (a structure matches none of
    /// them but ATOM, unless it is itself named by the symbol).</summary>
    private sealed class ClNameTypeTest : TypeTest
    {
        private readonly Symbol _sym;
        private readonly System.Func<LispObject, bool> _pred;
        // An object the predicate accepts is of the type (FUNCTION, PACKAGE): no general TYPEP for it.
        private readonly bool _acceptSure;
        internal ClNameTypeTest(Symbol sym, System.Func<LispObject, bool> pred)
        { _sym = sym; _pred = pred; _acceptSure = sym.Name is "FUNCTION" or "PACKAGE" or "STREAM"; }
        internal override bool Test(LispObject obj)
        {
            if (_acceptSure && _pred(obj)) return true;
            if (LispStruct.TryAs(obj, out var st)) return ReferenceEquals(st.TypeName, _sym) || _pred(st);
            if (IsPlainTypepObject(obj)) return _pred(obj);
            return TypepGeneral(obj, _sym) is not Nil;
        }
    }

    private static System.Func<LispObject, bool>? ClNamePredicate(string name) => name switch
    {
        "*" => static _ => true,
        "NULL" => static o => o is Nil,
        "CONS" => static o => o is Cons,
        "LIST" => static o => o is Cons || o is Nil,
        "SYMBOL" => static o => o is Symbol || o is Nil || o is T,
        "ATOM" => static o => o is not Cons,
        "BOOLEAN" => static o => o is Nil || o is T,
        "KEYWORD" => static o => o is Symbol s && s.HomePackage?.Name == "KEYWORD",
        "FIXNUM" => static o => o is Fixnum,
        "INTEGER" => static o => o is Fixnum || o is Bignum,
        "UNSIGNED-BYTE" => static o => o is Fixnum f ? f.Value >= 0 : o is Bignum b && b.Value.Sign >= 0,
        "RATIO" => static o => o is Ratio,
        "RATIONAL" => static o => o is Fixnum || o is Bignum || o is Ratio,
        "FLOAT" => static o => o is SingleFloat || o is DoubleFloat,
        "SINGLE-FLOAT" or "SHORT-FLOAT" => static o => o is SingleFloat,
        "DOUBLE-FLOAT" or "LONG-FLOAT" => static o => o is DoubleFloat,
        "REAL" => static o => o is Fixnum || o is Bignum || o is Ratio || o is SingleFloat || o is DoubleFloat
                              || IsStructFloat(o),
        "NUMBER" => static o => o is Number || IsStructFloat(o),
        "CHARACTER" => static o => o is LispChar,
        "BASE-CHAR" => static o => o is LispChar bc && bc.Value < BaseCharCodeLimit,
        "STANDARD-CHAR" => static o => o is LispChar sc && IsStandardChar(sc.Value),
        "EXTENDED-CHAR" => static o => o is LispChar ec && ec.Value >= BaseCharCodeLimit,
        "STRING" => static o => o is LispString || (o is LispVector v && v.IsCharVector && v.Rank == 1),
        "SIMPLE-STRING" => static o => o is LispString || (o is LispVector v && v.IsCharVector && v.IsSimple && v.Rank == 1),
        "VECTOR" => static o => (o is LispVector v && v.Rank == 1) || o is LispString,
        "SIMPLE-VECTOR" => static o => o is LispVector v && v.Rank == 1 && !v.IsCharVector && !v.IsBitVector
                                       && v.IsSimple && v.ElementTypeName == "T",
        // Names a struct slot or a function argument is declared with: a plain object is none of them.
        "FUNCTION" => static o => o is LispFunction,
        "PACKAGE" => static o => o is Package,
        "STRUCTURE-OBJECT" => static o => LispStruct.TryAs(o, out _),
        "STREAM" => static o => o is LispStream,
        _ => null
    };

    /// <summary>A symbol naming a structure class (and nothing else: no DEFTYPE,
    /// not a built-in type name). A plain object is never of that type; a
    /// structure is decided by its class precedence list, as the general path
    /// does, except where that path matches by name.</summary>
    private sealed class StructClassTypeTest : TypeTest
    {
        private readonly Symbol _sym;
        private readonly LispClass _cls;
        internal StructClassTypeTest(Symbol sym, LispClass cls) { _sym = sym; _cls = cls; }
        internal override bool Test(LispObject obj)
        {
            if (LispStruct.TryAs(obj, out var st))
            {
                if (ReferenceEquals(st.TypeName, _sym)) return true;
                for (var p = st.TypeName.StructParent; p != null; p = p.StructParent)
                    if (ReferenceEquals(p, _sym)) return true;
                if (st.TypeName.Name != _sym.Name && FindClassOrNil(st.TypeName) is LispClass own)
                {
                    return ClassIncludes(own, _cls);
                }
                return TypepGeneral(obj, _sym) is not Nil;
            }
            if (IsPlainTypepObject(obj)) return false;
            return TypepGeneral(obj, _sym) is not Nil;
        }
    }

    /// <summary>A symbol naming an ordinary CLOS class (not a structure, not a .NET type, no
    /// custom metaclass). An instance of the class, or of a subclass, is answered from the
    /// instance's class and its class precedence list, read at test time so a changed
    /// hierarchy is seen; everything else goes to the general TYPEP, which is what answered
    /// every call before this test existed.</summary>
    private sealed class StandardClassTypeTest : TypeTest
    {
        private readonly Symbol _sym;
        private readonly LispClass _cls;
        internal StandardClassTypeTest(Symbol sym, LispClass cls) { _sym = sym; _cls = cls; }
        internal override bool Test(LispObject obj)
        {
            if (obj is LispInstance inst)
            {
                var ic = inst.Class;
                if (ReferenceEquals(ic, _cls)) return true;
                var cpl = ic.ClassPrecedenceList;
                for (int i = 0; i < cpl.Length; i++)
                    if (ReferenceEquals(cpl[i], _cls)) return true;
                // Not in the list: no. The general TYPEP still answers by name when a class of the
                // same name is in the list (a redefined class whose old object an instance still
                // holds), so only that case goes there.
                for (int i = 0; i < cpl.Length; i++)
                    if (ReferenceEquals(cpl[i].Name, _sym)) return TypepGeneral(obj, _sym) is not Nil;
                return false;
            }
            // A plain object, a structure or a built-in stream is no instance of an ordinary CLOS class.
            if (IsPlainTypepObject(obj) || obj is LispStream || LispStruct.TryAs(obj, out _)) return false;
            return TypepGeneral(obj, _sym) is not Nil;
        }
    }

    /// <summary>True when ANCESTOR is in OWN's class precedence list. A
    /// structure class has one superclass chain, so between two structure
    /// classes that is the one entry at ANCESTOR's depth.</summary>
    internal static bool ClassIncludes(LispClass own, LispClass ancestor)
    {
        var cpl = own.ClassPrecedenceList;
        int depth = ancestor.ClassPrecedenceList.Length;
        if (own.IsStructureClass && ancestor.IsStructureClass && depth > 0)
        {
            int i = cpl.Length - depth;
            return i >= 0 && ReferenceEquals(cpl[i], ancestor);
        }
        foreach (var c in cpl)
            if (ReferenceEquals(c, ancestor)) return true;
        return false;
    }

    private sealed class SatisfiesTypeTest : TypeTest
    {
        private readonly Symbol _pred;
        private readonly LispObject _spec;
        internal SatisfiesTypeTest(Symbol pred, LispObject spec) { _pred = pred; _spec = spec; }
        internal override bool Test(LispObject obj)
        {
            if (_pred.Function is not LispFunction f) return TypepGeneral(obj, _spec) is not Nil;
            var r = IsTruthy(f.Invoke1(obj));
            MultipleValues.Reset();
            return r;
        }
    }

    /// <summary>A DEFTYPE'd symbol outside COMMON-LISP that is not also a
    /// built-in type name: a plain object or a structure is tested against the
    /// expansion.</summary>
    private sealed class DeftypeTypeTest : TypeTest
    {
        private readonly Symbol _sym;
        private readonly TypeTest _expansion;
        internal DeftypeTypeTest(Symbol sym, TypeTest expansion) { _sym = sym; _expansion = expansion; }
        internal override bool Test(LispObject obj)
            => IsPlainTypepObject(obj) || obj is LispInstance || LispStruct.TryAs(obj, out _) ? _expansion.Test(obj) : TypepGeneral(obj, _sym) is not Nil;
    }

    /// <summary>(NAME arg...) for a DEFTYPE'd NAME outside COMMON-LISP. The
    /// general TYPEP calls the expander on every test; here the expansion's test
    /// is built once and rebuilt after any DEFTYPE or class table change.</summary>
    private sealed class CompoundDeftypeTypeTest : TypeTest
    {
        sealed class Built
        {
            internal readonly int ExpanderEpoch, ClassEpoch;
            internal readonly TypeTest? Test;
            internal Built(int ee, int ce, TypeTest? test) { ExpanderEpoch = ee; ClassEpoch = ce; Test = test; }
        }
        private readonly Symbol _head;
        private readonly Cons _spec;
        private readonly int _depth;
        private Built? _built;
        internal CompoundDeftypeTypeTest(Symbol head, Cons spec, int depth) { _head = head; _spec = spec; _depth = depth; }
        internal override bool Test(LispObject obj)
        {
            int ee = System.Threading.Volatile.Read(ref TypeExpanderEpoch);
            int ce = System.Threading.Volatile.Read(ref ClassRegistry.Epoch);
            var b = _built;
            if (b == null || b.ExpanderEpoch != ee || b.ClassEpoch != ce)
            {
                if (!TryGetTypeExpander(_head, out var expander))
                    return TypepGeneral(obj, _spec) is not Nil;
                TypeTest? test;
                try { test = BuildTypeTest(Funcall(expander, ToList(_spec.Cdr).ToArray()), _depth + 1); }
                catch (LispErrorException) { test = null; }
                _built = b = new Built(ee, ce, test);
            }
            return b.Test != null ? b.Test.Test(obj) : TypepGeneral(obj, _spec) is not Nil;
        }
    }

    /// <summary>(SIMPLE-ARRAY et (*)) or (SIMPLE-ARRAY et (n)). For a simple
    /// one-dimensional vector the answer depends only on its element type (and
    /// length), so the general TYPEP's answer is kept per element type name.</summary>
    private sealed class SimpleVectorTypeTest : TypeTest
    {
        sealed class Seen
        {
            internal readonly string Et; internal readonly bool Ok; internal readonly int Epoch;
            internal Seen(string et, bool ok, int epoch) { Et = et; Ok = ok; Epoch = epoch; }
        }
        readonly LispObject _spec;
        readonly int _length;
        Seen? _seen;
        readonly bool _simpleOnly;
        internal SimpleVectorTypeTest(LispObject spec, int length, bool simpleOnly = true)
        { _spec = spec; _length = length; _simpleOnly = simpleOnly; }
        internal override bool Test(LispObject obj)
        {
            if (obj is LispVector v && v._dimensions == null && (v.IsSimple || !_simpleOnly))
            {
                if (_length >= 0 && v.Length != _length) return false;
                var et = v.ElementTypeName;
                var seen = _seen;
                int epoch = System.Threading.Volatile.Read(ref TypeExpanderEpoch);
                if (seen != null && seen.Epoch == epoch && (ReferenceEquals(seen.Et, et) || seen.Et == et))
                    return seen.Ok;
                bool ok = TypepGeneral(obj, _spec) is not Nil;
                _seen = new Seen(et, ok, epoch);
                return ok;
            }
            if (obj is LispString str)
            {
                // A LispString is always a simple vector of CHARACTER, so the answer for
                // one string stands for every string of the same length.
                if (_length >= 0 && str.Length != _length) return false;
                var seen = _seen;
                int epoch = System.Threading.Volatile.Read(ref TypeExpanderEpoch);
                if (seen != null && seen.Epoch == epoch && seen.Et == StringElementKey)
                    return seen.Ok;
                bool ok = TypepGeneral(obj, _spec) is not Nil;
                _seen = new Seen(StringElementKey, ok, epoch);
                return ok;
            }
            return TypepGeneral(obj, _spec) is not Nil;
        }
        // Not the name of any element type a vector reports.
        const string StringElementKey = "LISPSTRING";
    }


    /// <summary>(SIMPLE-ARRAY et RANK) / (SIMPLE-ARRAY et (d1 d2 ...)) with RANK 2 or more. A simple multi-
    /// dimensional array answers from its rank, its dimensions and its element type; the element type's answer
    /// is kept per stored element type name (and per DEFTYPE epoch), as SimpleVectorTypeTest does.</summary>
    private sealed class SimpleArrayTypeTest : TypeTest
    {
        sealed class Seen
        {
            internal readonly string Et; internal readonly bool Ok; internal readonly int Epoch;
            internal Seen(string et, bool ok, int epoch) { Et = et; Ok = ok; Epoch = epoch; }
        }
        readonly LispObject _spec, _elem;
        readonly bool _anyElem;
        readonly int _rank;
        readonly int[]? _dims;
        Seen? _seen;
        internal SimpleArrayTypeTest(LispObject spec, LispObject elem, int rank, int[]? dims)
        {
            _spec = spec; _elem = elem; _rank = rank; _dims = dims;
            _anyElem = elem is Symbol { Name: "*" } w && w.HomePackage == Startup.CL;
        }
        internal override bool Test(LispObject obj)
        {
            if (obj is LispVector v)
            {
                var d = v._dimensions;
                if (d == null || !v.IsSimple || d.Length != _rank) return false;
                if (_dims != null)
                    for (int i = 0; i < _rank; i++)
                        if (_dims[i] >= 0 && _dims[i] != d[i]) return false;
                if (_anyElem) return true;
                var et = v.ElementTypeName;
                var seen = _seen;
                int epoch = System.Threading.Volatile.Read(ref TypeExpanderEpoch);
                if (seen != null && seen.Epoch == epoch && (ReferenceEquals(seen.Et, et) || seen.Et == et))
                    return seen.Ok;
                bool ok = ArrayElementTypeMatches(v, _elem);
                _seen = new Seen(et, ok, epoch);
                return ok;
            }
            if (obj is LispString || IsPlainTypepObject(obj)) return false;
            return TypepGeneral(obj, _spec) is not Nil;
        }
    }
    internal sealed class SymbolTypeTestMemo
    {
        internal readonly int ClassEpoch, ExpanderEpoch;
        internal readonly Package? Package;
        internal readonly TypeTest? Test;
        internal SymbolTypeTestMemo(int classEpoch, int expanderEpoch, Package? pkg, TypeTest? test)
        { ClassEpoch = classEpoch; ExpanderEpoch = expanderEpoch; Package = pkg; Test = test; }
    }

    /// <summary>OBJ is an integer in the inclusive range LO..HI that lies inside
    /// int64, the range test the compiler lowers (INTEGER lo hi) and its relatives
    /// to. Only fixnum objects can be in such a range.</summary>
    public static bool IsFixnumInRange(LispObject obj, long lo, long hi)
        => obj is Fixnum f && f.Value >= lo && f.Value <= hi;

    /// <summary>The built test for SYM as a type specifier, or null when only
    /// the general TYPEP can answer.</summary>
    internal static TypeTest? SymbolTypeTest(Symbol sym)
    {
        int ce = System.Threading.Volatile.Read(ref ClassRegistry.Epoch);
        int ee = System.Threading.Volatile.Read(ref TypeExpanderEpoch);
        var pkg = sym.HomePackage;
        var memo = sym.TypeTestMemo;
        if (memo != null && memo.ClassEpoch == ce && memo.ExpanderEpoch == ee
            && ReferenceEquals(memo.Package, pkg))
            return memo.Test;
        TypeTest? test;
        try { test = BuildSymbolTypeTest(sym, 0); }
        catch (LispErrorException) { test = null; }
        sym.TypeTestMemo = new SymbolTypeTestMemo(ce, ee, pkg, test);
        return test;
    }

    private static TypeTest? BuildSymbolTypeTest(Symbol sym, int depth)
    {
        var pkg = sym.HomePackage;
        if (pkg == Startup.CL)
        {
            var pred = ClNamePredicate(sym.Name);
            return pred != null ? new ClNameTypeTest(sym, pred) : null;
        }
        if (pkg == null || IsBuiltinTypeSymbol(sym) || sym.Name is "T" or "NIL" or "VALUES")
            return null;
        if (TryGetTypeExpander(sym, out var expander))
        {
            if (FindClassOrNil(sym) is LispClass || depth > 16) return null;
            var expansion = ExpandTypeSymbol(sym, expander);
            return new DeftypeTypeTest(sym, BuildTypeTest(expansion, depth + 1));
        }
        if (FindClassOrNil(sym) is LispClass cls && cls.IsStructureClass && ReferenceEquals(cls.Name, sym))
            return new StructClassTypeTest(sym, cls);
        if (FindClassOrNil(sym) is LispClass std && !std.IsStructureClass && ReferenceEquals(std.Name, sym)
            && std.Metaclass == null && std.DotNetType == null)
            return new StandardClassTypeTest(sym, std);
        return null;
    }

    /// <summary>A test for SPEC. Compound specifiers are built structurally
    /// from their COMMON-LISP operators; a symbol inside one is looked up at
    /// test time.</summary>
    internal static TypeTest BuildTypeTest(LispObject spec, int depth = 0)
    {
        if (spec is T) return ConstTypeTest.True;
        if (spec is Nil) return ConstTypeTest.False;
        if (depth > 32) return new GeneralTypeTest(spec);
        if (spec is Symbol sym) return new SymbolLeafTypeTest(sym);
        if (spec is Cons dc && dc.Car is Symbol dhead && dhead.HomePackage is Package dpkg
            && dpkg != Startup.CL && TryGetTypeExpander(dhead, out _))
            return new CompoundDeftypeTypeTest(dhead, dc, depth);
        if (spec is not Cons c || c.Car is not Symbol head || head.HomePackage != Startup.CL)
            return new GeneralTypeTest(spec);
        switch (head.Name)
        {
            case "OR":
            case "AND":
            {
                var parts = new System.Collections.Generic.List<TypeTest>();
                for (var cur = c.Cdr; cur is Cons pc; cur = pc.Cdr)
                    parts.Add(BuildTypeTest(pc.Car, depth + 1));
                return head.Name == "OR" ? new OrTypeTest(parts.ToArray()) : new AndTypeTest(parts.ToArray());
            }
            case "NOT":
                if (c.Cdr is Cons nc && nc.Cdr is Nil)
                    return new NotTypeTest(BuildTypeTest(nc.Car, depth + 1));
                break;
            case "MEMBER":
            {
                var items = new System.Collections.Generic.List<LispObject>();
                for (var cur = c.Cdr; cur is Cons mc; cur = mc.Cdr) items.Add(mc.Car);
                return new MemberTypeTest(items.ToArray());
            }
            case "SATISFIES":
                if (c.Cdr is Cons sc && sc.Cdr is Nil && sc.Car is Symbol pred)
                    return new SatisfiesTypeTest(pred, spec);
                break;
            case "EQL":
                if (c.Cdr is Cons ec && ec.Cdr is Nil)
                    return new MemberTypeTest(new[] { ec.Car });
                break;
            case "INTEGER":
                // More than a low and a high bound is no specifier: leave it to the general path.
                if (c.Cdr is Cons ix && ix.Cdr is Cons ix2 && ix2.Cdr is not Nil) break;
                if (IntegerRangeBound(c.Cdr is Cons lc ? lc.Car : null, true, out long lo)
                    && IntegerRangeBound(c.Cdr is Cons lc2 && lc2.Cdr is Cons hc ? hc.Car : null, false, out long hi))
                    return new FixnumRangeTypeTest(lo, hi, spec);
                break;
            case "SIMPLE-ARRAY":
                if (c.Cdr is Cons ac && ac.Cdr is Cons adc && adc.Cdr is Nil
                    && adc.Car is Cons d1 && d1.Cdr is Nil)
                {
                    if (d1.Car is Symbol ds && ds.Name == "*" && ds.HomePackage == Startup.CL)
                        return new SimpleVectorTypeTest(spec, -1);
                    if (d1.Car is Fixnum df && df.Value >= 0 && df.Value <= int.MaxValue)
                        return new SimpleVectorTypeTest(spec, (int)df.Value);
                }
                // (simple-array et 1): the rank form of the same one-dimensional type, any length.
                else if (c.Cdr is Cons rc && rc.Cdr is Cons rdc && rdc.Cdr is Nil
                         && rdc.Car is Fixnum rf && rf.Value == 1)
                    return new SimpleVectorTypeTest(spec, -1);
                // (simple-array et 2), (simple-array et (* *)), (simple-array et (3 4)): a simple array of
                // rank 2 or more, answered from its rank, dimensions and the element type kept per stored type.
                if (c.Cdr is Cons sac && sac.Cdr is Cons sadc && sadc.Cdr is Nil)
                {
                    var dd = sadc.Car;
                    if (dd is Fixnum rk && rk.Value >= 2 && rk.Value <= 64)
                        return new SimpleArrayTypeTest(spec, sac.Car, (int)rk.Value, null);
                    if (dd is Cons)
                    {
                        var dl = new System.Collections.Generic.List<int>();
                        var cur = dd; bool okDims = true;
                        for (; cur is Cons dcell; cur = dcell.Cdr)
                        {
                            if (dcell.Car is Symbol ws && ws.Name == "*" && ws.HomePackage == Startup.CL) dl.Add(-1);
                            else if (dcell.Car is Fixnum nn && nn.Value >= 0 && nn.Value <= int.MaxValue) dl.Add((int)nn.Value);
                            else { okDims = false; break; }
                        }
                        if (okDims && cur is Nil && dl.Count >= 2 && dl.Count <= 64)
                            return new SimpleArrayTypeTest(spec, sac.Car, dl.Count, dl.ToArray());
                    }
                }
                break;
            case "ARRAY":
            case "VECTOR":
            {
                // (ARRAY et), (ARRAY et *), (ARRAY et (*)), (ARRAY et 1), (VECTOR), (VECTOR et), (VECTOR et *):
                // for a one-dimensional vector the answer depends on its element type alone (not on its
                // length, fill pointer or adjustability), so it is kept per element type name as for
                // SIMPLE-ARRAY. Any other object, and any sized form, takes the general path.
                bool isArray = head.Name == "ARRAY";
                int nargs = 0; LispObject? dim = null;
                for (var cur = c.Cdr; cur is Cons ac2; cur = ac2.Cdr)
                {
                    if (nargs == 1) dim = ac2.Car;
                    nargs++;
                }
                if (nargs == 0 || nargs > 2) break;
                bool star = dim == null || (dim is Symbol sd && sd.Name == "*" && sd.HomePackage == Startup.CL);
                bool oneDim = isArray && ((dim is Cons dc1 && dc1.Cdr is Nil && dc1.Car is Symbol d1s
                                           && d1s.Name == "*" && d1s.HomePackage == Startup.CL)
                                          || (dim is Fixnum d1f && d1f.Value == 1));
                if (star || oneDim)
                    return new SimpleVectorTypeTest(spec, -1, false);
                break;
            }
            case "SIMPLE-VECTOR":
            case "SIMPLE-BIT-VECTOR":
                // (SIMPLE-VECTOR n) / (SIMPLE-BIT-VECTOR n): the same test as the
                // (SIMPLE-ARRAY et (n)) form, so a sized slot or argument check does
                // not go through the general TYPEP each time.
                if (c.Cdr is Cons sn && sn.Cdr is Nil && sn.Car is Fixnum nf
                    && nf.Value >= 0 && nf.Value <= int.MaxValue)
                    return new SimpleVectorTypeTest(spec, (int)nf.Value);
                break;
            case "MOD":
                // (mod n) is (integer 0 n-1): INDEX and the other array-limit deftypes land here.
                if (c.Cdr is Cons mdc && mdc.Cdr is Nil && mdc.Car is Fixnum mdn && mdn.Value > 0)
                    return new IntegerBoundsTypeTest(System.Numerics.BigInteger.Zero,
                                                     new System.Numerics.BigInteger(mdn.Value - 1), spec);
                break;
            case "UNSIGNED-BYTE":
            case "SIGNED-BYTE":
            {
                var w =c.Cdr is Cons wc ? wc.Car : Nil.Instance;
                if (c.Cdr is Cons wc2 && wc2.Cdr is not Nil) break;
                bool unsigned = head.Name == "UNSIGNED-BYTE";
                if (w is Nil || (w is Symbol ws && ws.Name == "*" && ws.HomePackage == Startup.CL))
                    return new IntegerBoundsTypeTest(unsigned ? System.Numerics.BigInteger.Zero : null, null, spec);
                if (w is Fixnum wf && wf.Value > 0 && wf.Value <= 4096)
                {
                    var one = System.Numerics.BigInteger.One;
                    return unsigned
                        ? new IntegerBoundsTypeTest(System.Numerics.BigInteger.Zero, (one << (int)wf.Value) - 1, spec)
                        : new IntegerBoundsTypeTest(-(one << (int)(wf.Value - 1)), (one << (int)(wf.Value - 1)) - 1, spec);
                }
                break;
            }
        }
        return new GeneralTypeTest(spec);
    }

    /// <summary>An (INTEGER low high) bound as an inclusive long, when it is
    /// absent, *, a fixnum, or a list of one fixnum (exclusive).</summary>
    private static bool IntegerRangeBound(LispObject? b, bool low, out long v)
    {
        v = low ? long.MinValue : long.MaxValue;
        if (b == null || b is Nil || (b is Symbol s && s.Name == "*" && s.HomePackage == Startup.CL)) return true;
        if (b is Fixnum f) { v = f.Value; return true; }
        if (b is Cons bc && bc.Cdr is Nil && bc.Car is Fixnum ef
            && ef.Value != long.MinValue && ef.Value != long.MaxValue)
        {
            v = low ? ef.Value + 1 : ef.Value - 1;
            return true;
        }
        return false;
    }
}

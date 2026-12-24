namespace DotCL;

public static partial class Runtime
{
    /// <summary>
    /// Return the primary value of an object: unwrap MvReturn to its first value,
    /// or pass through any non-MV object. Single-value consumers call this before
    /// type-checking so MvReturn can't leak into functions that want a specific type.
    /// </summary>
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static LispObject Primary(LispObject obj)
    {
        if (obj is MvReturn mv)
            return mv.PrimaryValue;
        return obj;
    }

#if DEBUG
    /// <summary>Debug builds: throw when the package-table entry for T or NIL
    /// (Startup.T_SYM / NIL_SYM) shows up as a Lisp value. Only T.Instance and
    /// Nil.Instance may be values.</summary>
    internal static void AssertNotTableTNil(LispObject? obj)
    {
        if (obj != null && (ReferenceEquals(obj, Startup.T_SYM) || ReferenceEquals(obj, Startup.NIL_SYM)))
            throw new InvalidOperationException(
                "The package-table symbol " + ((Symbol)obj).Name + " was observed as a value\n"
                + System.Environment.StackTrace);
    }
#endif

    // --- Equality ---

    /// <summary>
    /// Reference-level eq test. T and NIL have one object each as values, so this
    /// is identity. The arguments are single values: callers unwrap a values bundle first.
    /// </summary>
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static bool IsEqRef(LispObject a, LispObject b)
    {
#if DEBUG
        if (a is MvReturn || b is MvReturn) throw new InvalidOperationException("EQ: a values bundle as an argument");
        AssertNotTableTNil(a); AssertNotTableTNil(b);
#endif
        if (ReferenceEquals(a, b)) return true;
        // Fixnums are immediate in other implementations, so EQ compares them by value
        // here too (the boxes are cached only in a small range).
        return a is Fixnum fa && b is Fixnum fb && fa.Value == fb.Value;
    }

    /// <summary>EQ where one argument is a literal that is never a number: identity only.</summary>
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static LispObject EqRef(LispObject a, LispObject b) =>
        ReferenceEquals(a, b) ? T.Instance : Nil.Instance;

    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static LispObject Eq(LispObject a, LispObject b)
    {
        return IsEqRef(a, b) ? T.Instance : Nil.Instance;
    }

    public static LispObject Eql(LispObject a, LispObject b)
    {
        a = Primary(a); b = Primary(b);
        if (ReferenceEquals(a, b)) return T.Instance;
        if (a is Fixnum fa && b is Fixnum fb && fa.Value == fb.Value) return T.Instance;
        if (a is LispChar ca && b is LispChar cb && ca.Value == cb.Value) return T.Instance;
        if (a is LispSimdPack pa && b is LispSimdPack pb && pa.SameBits(pb)) return T.Instance;
        // eql compares floats by bit representation (CLHS): (eql 0.0 -0.0)=NIL, bit-identical
        // NaNs are eql=T. Value compare (==) would give NaN!=NaN, 0.0==-0.0; a mismatch.
        if (a is SingleFloat sa && b is SingleFloat sb
            && Compat.SingleToInt32Bits(sa.Value) == Compat.SingleToInt32Bits(sb.Value)) return T.Instance;
        if (a is DoubleFloat da && b is DoubleFloat db
            && BitConverter.DoubleToInt64Bits(da.Value) == BitConverter.DoubleToInt64Bits(db.Value)) return T.Instance;
        if (a is Bignum ba && b is Bignum bb && ba.Value == bb.Value) return T.Instance;
        if (a is Ratio ra && b is Ratio rb && ra.Numerator == rb.Numerator && ra.Denominator == rb.Denominator) return T.Instance;
        // Decimals are eql when representation-identical (value AND scale): (eql 1.0m0 1.0m0)=T
        // but (eql 1.0m0 1.00m0)=NIL, while = compares them equal via the rational value.
        if (a is LispDecimal lda && b is LispDecimal ldb && lda.Equals(ldb)) return T.Instance;
        if (a is LispComplex xa && b is LispComplex xb)
            return IsTrueEql(xa.Real, xb.Real) && IsTrueEql(xa.Imaginary, xb.Imaginary)
                ? T.Instance : Nil.Instance;
        return Nil.Instance;
    }

    /// <summary>EQUAL of two same-length bit vectors that both own packed
    /// storage, a word at a time; null when either does not.</summary>
    private static bool? PackedBitsEqual(LispVector a, LispVector b)
    {
        var wa = a._bitData; var wb = b._bitData;
        if (wa == null || wb == null || a._displacedTo != null || b._displacedTo != null)
            return null;
        int n = a.Length;
        int full = n >> 6;
        for (int w = 0; w < full; w++)
            if (wa[w] != wb[w]) return false;
        int tail = n & 63;
        if (tail != 0)
        {
            ulong mask = (1UL << tail) - 1;
            if (((wa[full] ^ wb[full]) & mask) != 0) return false;
        }
        return true;
    }

    /// <summary>EQUAL of two pathname versions, where NIL and :NEWEST are the
    /// same version: (pathname "a.txt") has NIL and (merge-pathnames "a.txt")
    /// gets :NEWEST from the default version, and the two name the same file
    /// (SBCL's EQUAL agrees).</summary>
    internal static bool PathnameVersionsEqual(LispObject? a, LispObject? b)
        => IsTruthy(Equal(NormalPathnameVersion(a), NormalPathnameVersion(b)));

    internal static LispObject NormalPathnameVersion(LispObject? v)
        => v == null || (v is Symbol s && s.Name == "NEWEST" && s.HomePackage?.Name == "KEYWORD")
            ? Nil.Instance : v;

    /// <summary>A nested structure is walked by recursion on the CAR (or the slots, or the
    /// elements), and a deep enough one used to take the process down with a native stack
    /// overflow. Every 128th call asks whether the stack is nearly used up, and signals the
    /// same STORAGE-CONDITION an over-deep Lisp function call does.</summary>
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    internal static void StackGuard(string who)
    {
        if ((++CallTls.StackCheck & 127) == 0) StackGuardSlow(who);
    }

    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
    private static void StackGuardSlow(string who)
    {
        if (!Compat.TryEnsureSufficientExecutionStackWithMargin())
            throw new LispErrorException(new LispStorageCondition($"Stack overflow in function {who}"));
    }

    public static LispObject Equal(LispObject a, LispObject b)
    {
        if (a is Symbol symA0 && b is Symbol symB0)
            return ReferenceEquals(symA0, symB0) ? T.Instance : Nil.Instance;
        a = Primary(a); b = Primary(b);
        // Loop (not recurse) along the cons spine so a long list can't overflow, and so the
        // dotted-pair tail re-runs the eql/string/... checks below: the tail of a cons must
        // be compared with EQUAL too, not eql, e.g. (equal (cons 1 "x") (cons 1 "x")) must be
        // T even though (eql "x" "x") is NIL. A plain mismatched atom falls through to
        // the final "return NIL", so this terminates.
        while (true)
        {
            // Symbols compare by identity, the common case for pattern atoms.
            if (a is Symbol symA && b is Symbol symB)
                return ReferenceEquals(symA, symB) ? T.Instance : Nil.Instance;
            // Two conses first: the common case of a list or a tree, which would otherwise run through
            // the string, pathname and bit-vector tests before reaching the cons branch below. The
            // elements are compared here when they are the same object or both fixnums.
            if (a is Cons ca0 && b is Cons cb0)
            {
                if (ReferenceEquals(ca0, cb0)) return T.Instance;
                var x = ca0.Car; var y = cb0.Car;
                if (!ReferenceEquals(x, y))
                {
                    if (x is Fixnum fx && y is Fixnum fy)
                    {
                        if (fx.Value != fy.Value) return Nil.Instance;
                    }
                    else
                    {
                        StackGuard("EQUAL");
                        if (!IsTruthy(Equal(x, y))) return Nil.Instance;
                    }
                }
                a = ca0.Cdr; b = cb0.Cdr;
                continue;
            }
            // Two strings first (the commonest EQUAL on atoms): compare the characters where they are,
            // without building a System.String of a char-array backed one.
            if (a is LispString ls1 && b is LispString ls2)
                return ReferenceEquals(ls1, ls2) || ls1.Chars.SequenceEqual(ls2.Chars) ? T.Instance : Nil.Instance;
            if (IsTrueEql(a, b)) return T.Instance;
            // String comparison: LispString or char-vector: compare by content
            bool aIsStr = a is LispString || (a is LispVector av && av.IsCharVector);
            bool bIsStr = b is LispString || (b is LispVector bv && bv.IsCharVector);
            if (aIsStr && bIsStr)
            {
                // The characters where they are: a string with a fill pointer is not copied into a System.String
                // to be compared.
                var sa = a is LispString las ? las.Chars : ((LispVector)a).CharSpan;
                var sb = b is LispString lbs ? lbs.Chars : ((LispVector)b).CharSpan;
                return sa.SequenceEqual(sb) ? T.Instance : Nil.Instance;
            }
            // Pathname: compare component-by-component per CLHS
            if (a is LispPathname pa && b is LispPathname pb)
            {
                return IsTruthy(Equal(pa.Host ?? Nil.Instance, pb.Host ?? Nil.Instance))
                    && IsTruthy(Equal(pa.Device ?? Nil.Instance, pb.Device ?? Nil.Instance))
                    && IsTruthy(Equal(pa.DirectoryComponent ?? Nil.Instance, pb.DirectoryComponent ?? Nil.Instance))
                    && IsTruthy(Equal(pa.NameComponent ?? Nil.Instance, pb.NameComponent ?? Nil.Instance))
                    && IsTruthy(Equal(pa.TypeComponent ?? Nil.Instance, pb.TypeComponent ?? Nil.Instance))
                    && PathnameVersionsEqual(pa.Version, pb.Version)
                    ? T.Instance : Nil.Instance;
            }
            // Bit-vector: compare element-by-element
            if (a is LispVector bva && bva.IsBitVector && b is LispVector bvb && bvb.IsBitVector)
            {
                if (bva.Length != bvb.Length) return Nil.Instance;
                if (PackedBitsEqual(bva, bvb) is bool packedEqual)
                    return packedEqual ? T.Instance : Nil.Instance;
                for (int i = 0; i < bva.Length; i++)
                    if (!IsTrueEql(bva.GetElement(i), bvb.GetElement(i))) return Nil.Instance;
                return T.Instance;
            }
            // Cons: compare CAR recursively, then advance to the CDR and loop (the CDR is then
            // compared with the same full EQUAL logic on the next iteration).
            if (a is Cons ca && b is Cons cb)
            {
                StackGuard("EQUAL");
                if (!IsTruthy(Equal(ca.Car, cb.Car))) return Nil.Instance;
                a = ca.Cdr; b = cb.Cdr;
                continue;
            }
            // Mismatched (one cons / one not) or two non-equal atoms -> not EQUAL.
            return Nil.Instance;
        }
    }

    public static bool IsTrueEqual(LispObject a, LispObject b) => Equal(a, b) is not Nil;

    public static LispObject Equalp(LispObject a, LispObject b)
        => LispHashTable.Equalp(a, b) ? T.Instance : Nil.Instance;

    public static bool IsTrueEqualp(LispObject a, LispObject b) => LispHashTable.Equalp(a, b);

    // --- Type predicates ---

    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static bool IsNilObj(LispObject obj)
    {
        obj = Primary(obj);
#if DEBUG
        AssertNotTableTNil(obj);
#endif
        // NIL has a private constructor and a single Instance, so identity IS the
        // type test: and a pointer compare, unlike `is Nil`, does not go through
        // CastHelpers.IsInstanceOfClass (which a profile of precompiled code shows
        // near the top).
        return ReferenceEquals(obj, Nil.Instance);
    }
    public static LispObject Null(LispObject obj) => IsNilObj(obj) ? T.Instance : Nil.Instance;
    public static LispObject Not(LispObject obj) => IsNilObj(obj) ? T.Instance : Nil.Instance;
    public static LispObject Atom(LispObject obj) => Primary(obj) is not Cons ? T.Instance : Nil.Instance;
    public static LispObject Consp(LispObject obj) => Primary(obj) is Cons ? T.Instance : Nil.Instance;

    public static LispObject Listp(LispObject obj)
    { obj = Primary(obj); return (obj is Cons || obj is Nil) ? T.Instance : Nil.Instance; }

    public static LispObject Numberp(LispObject obj) => Primary(obj) is Number ? T.Instance : Nil.Instance;
    public static LispObject Integerp(LispObject obj)
    { obj = Primary(obj); return (obj is Fixnum || obj is Bignum) ? T.Instance : Nil.Instance; }

    public static LispObject Rationalp(LispObject obj)
    { obj = Primary(obj); return (obj is Fixnum || obj is Bignum || obj is Ratio) ? T.Instance : Nil.Instance; }

    public static LispObject Floatp(LispObject obj)
    { obj = Primary(obj); return (obj is SingleFloat || obj is DoubleFloat) ? T.Instance : Nil.Instance; }

    // The direct tests of TYPEP against these numeric type names (the same classes as the table
    // of ClNamePredicate), for the compiler to call without the type-name lookup.
    public static LispObject Fixnump(LispObject obj) => Primary(obj) is Fixnum ? T.Instance : Nil.Instance;
    public static LispObject Bignump(LispObject obj) => Primary(obj) is Bignum ? T.Instance : Nil.Instance;
    public static LispObject Ratiop(LispObject obj) => Primary(obj) is Ratio ? T.Instance : Nil.Instance;
    public static LispObject SingleFloatp(LispObject obj) => Primary(obj) is SingleFloat ? T.Instance : Nil.Instance;
    public static LispObject DoubleFloatp(LispObject obj) => Primary(obj) is DoubleFloat ? T.Instance : Nil.Instance;
    public static bool IsTrueFixnump(LispObject obj) => Primary(obj) is Fixnum;
    public static bool IsTrueBignump(LispObject obj) => Primary(obj) is Bignum;
    public static bool IsTrueRatiop(LispObject obj) => Primary(obj) is Ratio;
    public static bool IsTrueSingleFloatp(LispObject obj) => Primary(obj) is SingleFloat;
    public static bool IsTrueDoubleFloatp(LispObject obj) => Primary(obj) is DoubleFloat;

    public static LispObject Complexp(LispObject obj) => Primary(obj) is LispComplex ? T.Instance : Nil.Instance;

    public static LispObject Complex(LispObject[] args)
    {
        if (args.Length < 1 || args.Length > 2)
            throw new LispErrorException(new LispProgramError("COMPLEX: requires 1 or 2 arguments"));
        var real = RealPartArg(args[0]);
        var imag = args.Length == 2 ? RealPartArg(args[1]) : Fixnum.Make(0);
        return Arithmetic.MakeComplexPublic(real, imag);
    }

    public static LispObject Realpart(LispObject obj) =>
        obj is LispComplex c ? c.Real : AsNumber(obj);

    public static LispObject Imagpart(LispObject obj)
    {
        if (obj is not Number)
            throw new LispErrorException(new LispTypeError("IMAGPART: argument is not a number", obj, Startup.Sym("NUMBER")));
        if (obj is LispComplex c) return c.Imaginary;
        // For a real x, imagpart is (* 0 x): a signed float zero (negative float -> -0.0).
        // A fixed +0.0 would make (eql (imagpart -1.5) (* 0 -1.5)) mismatch (IMAGPART.4).
        return obj switch
        {
            SingleFloat sf => new SingleFloat(ImagZero(0f * sf.Value)),
            DoubleFloat df => new DoubleFloat(ImagZero(0.0 * df.Value)),
            _ => Fixnum.Make(0)
        };
    }
    // (* 0 x) is NaN for an infinite or NaN x, which is no float zero: the imaginary part of a real is a zero of the format.
    private static float ImagZero(float z) => float.IsNaN(z) ? 0f : z;
    private static double ImagZero(double z) => double.IsNaN(z) ? 0.0 : z;
    public static LispObject Symbolp(LispObject obj)
    { obj = Primary(obj); return (obj is Symbol || obj is Nil || obj is T) ? T.Instance : Nil.Instance; }

    public static LispObject Stringp(LispObject obj)
    { obj = Primary(obj); return obj is LispString || (obj is LispVector v && v.IsCharVector && v.Rank == 1) ? T.Instance : Nil.Instance; }
    public static LispObject SimpleStringp(LispObject obj)
    { obj = Primary(obj); return obj is LispString || (obj is LispVector sv && sv.IsCharVector && sv.IsSimple && sv.Rank == 1) ? T.Instance : Nil.Instance; }
    public static LispObject Characterp(LispObject obj) => Primary(obj) is LispChar ? T.Instance : Nil.Instance;
    public static LispObject Functionp(LispObject obj) => Primary(obj) is LispFunction ? T.Instance : Nil.Instance;
    public static LispObject Packagep(LispObject obj) => Primary(obj) is Package ? T.Instance : Nil.Instance;

    // --- Bool-returning predicates (fused in compile-if) ---
    public static bool IsTrueConsp(LispObject obj) => Primary(obj) is Cons;
    public static bool IsTrueAtom(LispObject obj) => Primary(obj) is not Cons;
    public static bool IsTrueListp(LispObject obj) { obj = Primary(obj); return obj is Cons || obj is Nil; }
    public static bool IsTrueNumberp(LispObject obj) => Primary(obj) is Number;
    public static bool IsTrueIntegerp(LispObject obj) { obj = Primary(obj); return obj is Fixnum || obj is Bignum; }
    // For compiled code that unboxes with UNBOX-FIXNUM when this is true: the
    // same test that cast makes, so no Primary() here.
    public static bool IsFixnumObject(LispObject obj) => obj is Fixnum;
    // For compiled code testing a lexical variable, which never holds an MvReturn.
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static bool IsConsObject(LispObject obj) => obj is Cons;
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static bool IsAtomObject(LispObject obj) => obj is not Cons;
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static bool IsListObject(LispObject obj) => obj is Cons || obj is Nil;
    public static bool IsTrueSymbolp(LispObject obj) { obj = Primary(obj); return obj is Symbol || obj is T || obj is Nil; }
    public static bool IsTrueStringp(LispObject obj) { obj = Primary(obj); return obj is LispString || (obj is LispVector v && v.IsCharVector && v.Rank == 1); }
    public static bool IsTrueCharacterp(LispObject obj) => Primary(obj) is LispChar;
    public static bool IsTrueFunctionp(LispObject obj)
    {
        // Most values tested are fixnums, conses or NIL: say no without the class-hierarchy walk
        // that IS LispFunction (a class with subclasses) costs.
        if (obj is Fixnum || obj is Cons || obj is Nil) return false;
        return Primary(obj) is LispFunction;
    }
    /// <summary>(TYPEP OBJ 'SIMPLE-STRING), as CheckSimpleType answers it.</summary>
    public static bool IsTrueSimpleStringp(LispObject obj)
    {
        obj = Primary(obj);
        return obj is LispString || (obj is LispVector v && v.IsCharVector && v.IsSimple && v.Rank == 1);
    }
    /// <summary>(TYPEP OBJ '(SIMPLE-VECTOR N)), as Typep answers it: a one-dimensional simple vector of
    /// element type T whose dimension is N.</summary>
    public static bool IsSimpleVectorLength(LispObject obj, LispObject n)
    {
        obj = Primary(obj);
        return obj is LispVector sv && sv.Rank == 1 && !sv.IsCharVector && !sv.IsBitVector && sv.IsSimple
               && sv.ElementTypeName == "T" && n is Fixnum f && sv.Length == f.Value;
    }
    /// <summary>(TYPEP OBJ 'STRUCTURE-OBJECT): an instance of a DEFSTRUCT type.</summary>
    public static bool IsTrueStructureObjectp(LispObject obj) => LispStruct.TryAs(Primary(obj), out _);
    /// <summary>(TYPEP OBJ 'CONDITION): a condition object answers at once; anything else is
    /// left to the general TYPEP (an instance of a user class that is a condition).</summary>
    public static bool IsTrueConditionp(LispObject obj)
        => Primary(obj) is LispCondition || Typep(obj, Startup.Sym("CONDITION")) is not Nil;
    public static LispObject Vectorp(LispObject obj)
    { obj = Primary(obj); return (obj is LispVector vp && vp.Rank == 1) || obj is LispString ? T.Instance : Nil.Instance; }
    public static LispObject BitVectorp(LispObject obj) => Primary(obj) is LispVector v && v.IsBitVector && v.Rank == 1 ? T.Instance : Nil.Instance;
    public static bool IsTrueSimpleVectorp(LispObject obj) =>
        Primary(obj) is LispVector sv && sv.Rank == 1 && !sv.IsCharVector && !sv.IsBitVector && sv.IsSimple && sv.IsGeneralElement;
    /// <summary>(TYPEP OBJ (SIMPLE-ARRAY et (*))) for the element type name EN: a string is a simple vector
    /// of CHARACTER, any other vector must be simple, one-dimensional and report EN.</summary>
    public static LispObject SimpleArray1Typep(LispObject obj, string en)
    {
        if (obj is LispString) return en == "CHARACTER" ? T.Instance : Nil.Instance;
        if (obj is LispVector v && v._dimensions == null && v.IsSimple
            && (ReferenceEquals(v.ElementTypeName, en) || SameElementTypeName(v.ElementTypeName, en)))
            return T.Instance;
        return Nil.Instance;
    }

    public static LispObject SimpleVectorp(LispObject obj) =>
        Primary(obj) is LispVector sv && sv.Rank == 1 && !sv.IsCharVector && !sv.IsBitVector && sv.IsSimple && sv.IsGeneralElement ? T.Instance : Nil.Instance;
    public static LispObject SimpleBitVectorp(LispObject obj) =>
        Primary(obj) is LispVector sbv && sbv.IsBitVector && sbv.Rank == 1 && sbv.IsSimple ? T.Instance : Nil.Instance;
    /// <summary>(TYPEP x 'SEQUENCE): a list, or a one-dimensional vector or string.</summary>
    public static LispObject Sequencep(LispObject obj)
    { obj = Primary(obj); return obj is Cons || obj is Nil || (obj is LispVector sv && sv.Rank == 1) || obj is LispString ? T.Instance : Nil.Instance; }
    public static LispObject Arrayp(LispObject obj)
    { obj = Primary(obj); return obj is LispVector || obj is LispString ? T.Instance : Nil.Instance; }
    public static bool IsTrueHashTable(LispObject obj) => obj is LispHashTable;
    public static bool IsTrueVectorp(LispObject obj) => (obj is LispVector vv && vv.Rank == 1) || obj is LispString;
    public static bool IsTrueSequencep(LispObject obj) =>
        obj is Cons || obj is Nil || (obj is LispVector sv && sv.Rank == 1) || obj is LispString;
    public static bool IsTrueArrayp(LispObject obj) => obj is LispVector || obj is LispString;
    public static bool IsTrueBitVectorp(LispObject obj) => obj is LispVector bv && bv.IsBitVector && bv.Rank == 1;
    /// <summary>Compare the sum or difference of two int64 values with a third as
    /// the integers they are, however far the sum is out of int64: CODE is the
    /// comparison (0 &lt; 1 &lt;= 2 &gt; 3 &gt;= 4 = 5 /=) plus 8 when the second
    /// operand is subtracted. (&lt; (1+ i) end) with I the largest fixnum is false,
    /// not a wrapped true.</summary>
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static bool CmpSum(long a, long b, long c, int code)
    {
        long s;
        bool overflow;
        if ((code & 8) == 0) { s = unchecked(a + b); overflow = ((a ^ s) & (b ^ s)) < 0; }
        else { s = unchecked(a - b); overflow = ((a ^ b) & (a ^ s)) < 0; }
        int op = code & 7;
        if (overflow)
        {
            // The true value is beyond int64 on the side opposite to the sign of s.
            bool tooBig = s < 0;
            switch (op)
            {
                case 0: case 1: return !tooBig;
                case 2: case 3: return tooBig;
                case 4: return false;
                default: return true;
            }
        }
        switch (op)
        {
            case 0: return s < c;
            case 1: return s <= c;
            case 2: return s > c;
            case 3: return s >= c;
            case 4: return s == c;
            default: return s != c;
        }
    }

    public static LispObject Hash_table_p(LispObject obj) => Primary(obj) is LispHashTable ? T.Instance : Nil.Instance;
    public static LispObject Keywordp(LispObject obj) =>
        Primary(obj) is Symbol sym && sym.HomePackage != null && sym.HomePackage.Name == "KEYWORD"
            ? T.Instance : Nil.Instance;

    /// <summary>The type an array whose storage is named ET reports as its element
    /// type. Shared with UPGRADED-ARRAY-ELEMENT-TYPE, which has to answer with the
    /// same type an array built from the same specifier would report.</summary>
    // What ElementTypeNameToType answers, by storage name, with the pieces of a compound answer kept apart: ATOM is the
    // whole answer when HEAD is null (symbols and NIL are shared); otherwise the answer is the list (HEAD ATOM) or, for
    // a signed / unsigned byte type (N >= 0), (HEAD N), and a fresh list is made per call so a caller may change it.
    private static readonly System.Collections.Concurrent.ConcurrentDictionary<string, (LispObject Atom, Symbol? Head, long N)>
        s_elementTypeInfo = new();

    /// <summary>Counts the answers of ELEMENT-TYPE-NAME-TO-TYPE taken from the table; a test reads it.</summary>
    [ThreadStatic] public static long ElementTypeCacheHits;

    // A small direct-mapped front for the table, keyed by the identity of the name string (a vector keeps one
    // string for its whole life, and most share the name they were made with): a hit costs an identity hash and a
    // reference compare instead of hashing the characters.
    private sealed class ElementTypeSlot
    {
        public readonly string Name;
        public readonly (LispObject Atom, Symbol? Head, long N) Info;
        public ElementTypeSlot(string name, (LispObject, Symbol?, long) info) { Name = name; Info = info; }
    }
    private static readonly ElementTypeSlot?[] s_elementTypeFront = new ElementTypeSlot?[64];

    internal static LispObject ElementTypeNameToType(string et)
    {
        int h = System.Runtime.CompilerServices.RuntimeHelpers.GetHashCode(et) & 63;
        var slot = s_elementTypeFront[h];
        (LispObject Atom, Symbol? Head, long N) info;
        if (slot != null && ReferenceEquals(slot.Name, et)) { info = slot.Info; ElementTypeCacheHits++; }
        else
        {
            if (!s_elementTypeInfo.TryGetValue(et, out info))
            {
                info = ElementTypeInfo(et);
                s_elementTypeInfo[et] = info;
            }
            s_elementTypeFront[h] = new ElementTypeSlot(et, info);
        }
        if (info.Head == null) return info.Atom;
        return info.N >= 0
            ? new Cons(info.Head, new Cons(Fixnum.Make(info.N), Nil.Instance))
            : new Cons(info.Head, new Cons(info.Atom, Nil.Instance));
    }

    private static (LispObject Atom, Symbol? Head, long N) ElementTypeInfo(string et)
    {
        if (et == "NIL") return (Nil.Instance, null, 0);
        // Compound types stored as "UNSIGNED-BYTE-8", "SIGNED-BYTE-16", etc.;
        // reconstruct the list form (UNSIGNED-BYTE 8).
        if (et.StartsWith("UNSIGNED-BYTE-", System.StringComparison.Ordinal) || et.StartsWith("SIGNED-BYTE-", System.StringComparison.Ordinal))
        {
            int dash = et.LastIndexOf('-');
            if (int.TryParse(et.Substring(dash + 1), System.Globalization.NumberStyles.Integer, System.Globalization.CultureInfo.InvariantCulture, out int n))
                return (Nil.Instance, Startup.Sym(et[..dash]), n);
        }
        // (complex X) is stored as "COMPLEX-X". Only the two float part types
        // are reported as themselves, as SBCL does; every other complex element
        // type is general storage and reports T. Handing the stored name to
        // Startup.Sym made up a DOTCL-INTERNAL symbol that is not a type.
        if (et == "COMPLEX" || et.StartsWith("COMPLEX-", System.StringComparison.Ordinal))
            return ComplexElementPartClass(et) switch
            {
                'S' => (Startup.Sym("SINGLE-FLOAT"), Startup.Sym("COMPLEX"), -1),
                'D' => (Startup.Sym("DOUBLE-FLOAT"), Startup.Sym("COMPLEX"), -1),
                _ => (T.Instance, null, 0)
            };
        return (Startup.SymValue(et), null, 0);
    }

    /// <summary>Which complex array an element type name stands for: 'S' for
    /// (complex single-float), 'D' for (complex double-float), 'O' for any other
    /// complex element type (stored generally, like T).</summary>
    internal static char ComplexElementPartClass(string et) => et switch
    {
        "COMPLEX-SINGLE-FLOAT" or "COMPLEX-SHORT-FLOAT" => 'S',
        "COMPLEX-DOUBLE-FLOAT" or "COMPLEX-LONG-FLOAT" => 'D',
        _ => 'O'
    };

    public static LispObject ArrayElementType(LispObject array)
    {
        if (array is LispString) return Startup.Sym("CHARACTER");
        if (array is LispVector v) return ElementTypeNameToType(v.ElementTypeName);
        throw new LispErrorException(new LispTypeError("ARRAY-ELEMENT-TYPE", array, Startup.Sym("ARRAY")));
    }

    public static LispObject ArrayHasFillPointerP(LispObject array)
    {
        if (array is LispVector v) return v.HasFillPointer ? T.Instance : Nil.Instance;
        if (array is LispString) return Nil.Instance;
        throw new LispErrorException(new LispTypeError("ARRAY-HAS-FILL-POINTER-P: not an array", array));
    }

    public static LispObject AdjustableArrayP(LispObject array)
    {
        if (array is LispVector v) return v.IsAdjustable ? T.Instance : Nil.Instance;
        if (array is LispString) return Nil.Instance; // simple strings are not adjustable
        throw new LispErrorException(new LispTypeError("ADJUSTABLE-ARRAY-P: not an array", array));
    }

    public static LispObject ArrayDisplacement(LispObject array)
    {
        if (array is LispVector v)
        {
            if (v.IsDisplaced) return Values(DisplacementTargetObject(v.DisplacedTo!), Fixnum.Make(v.DisplacedOffset));
            return Values(Nil.Instance, Fixnum.Make(0));
        }
        if (array is LispString) return Values(Nil.Instance, Fixnum.Make(0));
        throw new LispErrorException(new LispTypeError("ARRAY-DISPLACEMENT: not an array", array));
    }

    internal static void RegisterPredicateBuiltins()
    {
        // Type predicates (inline-compiled but also needed as callable function objects)
        Startup.RegisterUnary("VECTORP", Runtime.Vectorp);
        Startup.RegisterUnary("BIT-VECTOR-P", Runtime.BitVectorp);
        Startup.RegisterUnary("SIMPLE-VECTOR-P", Runtime.SimpleVectorp);
        Startup.RegisterUnary("SIMPLE-BIT-VECTOR-P", Runtime.SimpleBitVectorp);
        Startup.RegisterUnary("ARRAYP", Runtime.Arrayp);
        Startup.RegisterUnary("ATOM", Runtime.Atom);
        Startup.RegisterUnary("CONSP", Runtime.Consp);
        Startup.RegisterUnary("LISTP", Runtime.Listp);
        Startup.RegisterUnary("NUMBERP", Runtime.Numberp);
        Startup.RegisterUnary("SYMBOLP", Runtime.Symbolp);
        Startup.RegisterUnary("STRINGP", Runtime.Stringp);
        Startup.RegisterUnary("SIMPLE-STRING-P", Runtime.SimpleStringp);
        Startup.RegisterUnary("CHARACTERP", Runtime.Characterp);
        Startup.RegisterUnary("CHARACTER", obj => obj switch {
            LispChar lc => lc,
            LispString s when s.Value.Length == 1 => LispChar.Make(s.Value[0]),
            // A string made by MAKE-ARRAY is a character vector, not a LispString.
            LispVector cv when cv.IsCharVector && cv.Rank == 1 && cv.Length == 1
                => LispChar.Make(cv.ToCharString()[0]),
            Symbol sym when sym.Name.Length == 1 => LispChar.Make(sym.Name[0]),
            T => LispChar.Make('T'),
            _ => throw new LispErrorException(new LispTypeError("CHARACTER: not a character designator", obj))
        });
        Startup.RegisterUnary("FUNCTIONP", Runtime.Functionp);
        Startup.RegisterUnary("INTEGERP", Runtime.Integerp);
        Startup.RegisterUnary("FLOATP", Runtime.Floatp);
        Startup.RegisterUnary("COMPILED-FUNCTION-P", obj => obj is LispFunction && obj is not GenericFunction ? T.Instance : Nil.Instance);
        Startup.RegisterUnary("NULL", Runtime.Null);
        Startup.RegisterUnary("NOT", Runtime.Not);
        Startup.RegisterUnary("PACKAGEP", Runtime.Packagep);

        // Character: CHAR-CODE, CODE-CHAR
        Startup.RegisterUnary("CHAR-CODE", Runtime.CharCode);
        Startup.RegisterUnary("CODE-CHAR", Runtime.CodeChar);

        // Type/coercion: COERCE, TYPE-OF, RATIONALP
        Startup.RegisterBinary("COERCE", Runtime.Coerce);
        Startup.RegisterUnary("TYPE-OF", Runtime.TypeOf);
        Startup.RegisterUnary("RATIONALP", Runtime.Rationalp);

        // dotcl:decimalp: non-standard predicate for the first-class CLR decimal
        // (LispDecimal). Exported from DOTCL but NOT imported into CL-USER: like the
        // dotnet:/dotcl: interop surface, a non-standard extension stays qualified rather
        // than contaminating CL-USER. Callers write dotcl:decimalp (or (use-package :dotcl)).
        {
            var decimalpSym = Startup.SymInPkg("DECIMALP", "DOTCL");
            Func<LispObject, LispObject> decimalp =
                o => Runtime.Primary(o) is LispDecimal ? T.Instance : Nil.Instance;
            var fn = new LispFunction(a => {
                if (a.Length != 1)
                    throw new LispErrorException(new LispProgramError("DECIMALP: wrong number of arguments"));
                return decimalp(a[0]);
            }, "DECIMALP");
            fn.SetDirectDelegate(decimalp);
            decimalpSym.Function = fn;
            Startup.DotclPkg.Export(decimalpSym);
            // Export the DOTCL:DECIMAL type name too. typep matches by name so
            // (typep x 'decimal) still answers for any DECIMAL-named spec, but the
            // compiler's native-decimal path keys strictly on dotcl:decimal.
            Startup.DotclPkg.Export(Startup.SymInPkg("DECIMAL", "DOTCL"));
        }

        // Equality: EQ, EQL, EQUAL, EQUALP
        Startup.RegisterBinary("EQ", Runtime.Eq);
        Startup.RegisterBinary("EQL", Runtime.Eql);
        Startup.RegisterBinary("EQUAL", Runtime.Equal);
        Startup.RegisterBinary("EQUALP", (a, b) => LispHashTable.Equalp(a, b) ? T.Instance : Nil.Instance);

        // TYPEP accepts optional 3rd env arg (ignored)
        var typepFn = new LispFunction(args => {
                if (args.Length < 2) throw new LispErrorException(new LispProgramError("TYPEP: too few arguments"));
                return Runtime.Typep(args[0], args[1]);
            });
        // Two arguments, the common call, without an argument array.
        typepFn.SetDirectDelegate((Func<LispObject, LispObject, LispObject>)Runtime.Typep);
        Emitter.CilAssembler.RegisterFunction("TYPEP", typepFn);

        // TYPEXPAND-1: one step of deftype expansion, returns (expanded-type . expanded?)
        Emitter.CilAssembler.RegisterFunction("TYPEXPAND-1", new LispFunction(Runtime.TypeExpand1));

        // DIGIT-CHAR: (digit-char weight &optional radix) -> char or nil
        Emitter.CilAssembler.RegisterFunction("DIGIT-CHAR", new LispFunction(args => {
            Runtime.CheckArityMin("DIGIT-CHAR", args, 1);
            Runtime.CheckArityMax("DIGIT-CHAR", args, 2);
            // CLHS: the weight is a non-negative integer (a weight past the radix gives NIL).
            bool bigWeight = args[0] is Bignum { Value.Sign: >= 0 };
            if (!bigWeight && args[0] is not Fixnum { Value: >= 0 })
                throw new LispErrorException(new LispTypeError("DIGIT-CHAR: the weight is not a non-negative integer", args[0],
                    Startup.Sym("UNSIGNED-BYTE")));
            int weight = bigWeight ? int.MaxValue : (int)Math.Min(((Fixnum)args[0]).Value, int.MaxValue);
            if (args.Length >= 2 && args[1] is not Fixnum)
                throw new LispErrorException(new LispTypeError("DIGIT-CHAR: radix is not an integer in 2..36", args[1],
                    Runtime.List(Startup.Sym("INTEGER"), Fixnum.Make(2), Fixnum.Make(36))));
            int radix = args.Length >= 2 && args[1] is Fixnum rf ? (int)rf.Value : 10;
            if (radix < 2 || radix > 36) throw new LispErrorException(new LispTypeError("DIGIT-CHAR: radix out of range", args.Length >= 2 ? args[1] : Nil.Instance,
                Runtime.List(Startup.Sym("INTEGER"), Fixnum.Make(2), Fixnum.Make(36))));
            if (weight < 0 || weight >= radix) return Nil.Instance;
            char c = weight < 10 ? (char)('0' + weight) : (char)('A' + weight - 10);
            return LispChar.Make(c);
        }));

        // CHAR-INT: like char-code (implementation-defined conversion)
        Startup.RegisterUnary("CHAR-INT", obj => obj is LispChar lc ? (LispObject)Fixnum.Make(lc.Value) :
            throw new LispErrorException(new LispTypeError("CHAR-INT: not a character", obj)));

        // PATHNAMEP as callable function
        Startup.RegisterUnary("PATHNAMEP", obj => obj is LispPathname ? T.Instance : Nil.Instance);

        // Character predicates
        Startup.RegisterUnary("UPPER-CASE-P", Runtime.UpperCaseP);
        Startup.RegisterUnary("LOWER-CASE-P", Runtime.LowerCaseP);
        Startup.RegisterUnary("ALPHA-CHAR-P", Runtime.AlphaCharP);
        Startup.RegisterUnary("ALPHANUMERICP", Runtime.Alphanumericp);
        Startup.RegisterUnary("GRAPHIC-CHAR-P", Runtime.GraphicCharP);
        Startup.RegisterUnary("BOTH-CASE-P", Runtime.BothCaseP);
        var digitCharPFn = new LispFunction(args => {
            Runtime.CheckArityMin("DIGIT-CHAR-P", args, 1);
            Runtime.CheckArityMax("DIGIT-CHAR-P", args, 2);
            var radix = args.Length > 1 ? args[1] : Fixnum.Make(10);
            return Runtime.DigitCharP(args[0], radix);
        });
        // FIND-IF / POSITION-IF / COUNT-IF pass this shape; InvokeSlow built an
        // argument array for every element without the entry.
        digitCharPFn.SetDirectDelegate((Func<LispObject, LispObject>)
            (ch => Runtime.DigitCharP(ch, Fixnum.Make(10))));
        Emitter.CilAssembler.RegisterFunction("DIGIT-CHAR-P", digitCharPFn);
        Startup.RegisterUnary("CHAR-UPCASE", Runtime.CharUpcase);
        Startup.RegisterUnary("CHAR-DOWNCASE", Runtime.CharDowncase);
        Startup.RegisterUnary("STANDARD-CHAR-P", obj => {
            if (obj is not LispChar lc) throw new LispErrorException(new LispTypeError("STANDARD-CHAR-P: not a character", obj, Startup.Sym("CHARACTER")));
            char c2 = lc.Value;
            // Standard chars: space, newline, and printable ASCII 33-126
            return (c2 == ' ' || c2 == '\n' || (c2 >= '!' && c2 <= '~')) ? T.Instance : Nil.Instance;
        });
        // CHAR-NAME: returns the name of a character (e.g. #\Space -> "Space")
        Startup.RegisterUnary("CHAR-NAME", obj => {
            if (obj is not LispChar lc) throw new LispErrorException(new LispTypeError("CHAR-NAME: not a character", obj));
            return Runtime.CharName(lc.Value) is string n ? (LispObject)new LispString(n) : Nil.Instance;
        });
        // NAME-CHAR: returns the character with the given name (case-insensitive)
        Startup.RegisterUnary("NAME-CHAR", obj => {
            string s;
            if (obj is LispString ls) s = ls.Value;
            else if (obj is Nil) s = "NIL";
            else if (obj is T) s = "T";
            else if (obj is Symbol sym) s = sym.Name;
            else if (obj is LispChar lc) s = new string(lc.Value, 1);
            else if (obj is LispVector vec && vec.IsCharVector)
                s = vec.ToCharString();
            else throw new LispErrorException(new LispTypeError("NAME-CHAR: not a string designator", obj));
            return Runtime.NameChar(s) is char c2 ? (LispObject)LispChar.Make(c2) : Nil.Instance;
        });
    }

}

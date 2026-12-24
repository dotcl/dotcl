namespace DotCL;

public static partial class Runtime
{
    // --- Bit array operations ---
    //
    // The word loops run over a Vector<ulong> view of the packed data rather than
    // over the ulong[] directly. These operations are pure bandwidth -- one read
    // of each input word, one write of the output word, no dependencies -- and
    // RyuJIT does not widen the scalar loop on its own. Over the same 1,000,000
    // bit vectors the vector view measured about twice the scalar rate (17.3 ->
    // 34.9 GB/s), which is where the JVM was already running.
    //
    // One op per struct, dispatched as a generic type argument: the JIT compiles a
    // separate copy of the loop for each, so the operation is inlined into the
    // loop body and nothing is called through an interface at run time.

    private interface IBitWordOp
    {
        System.Numerics.Vector<ulong> Apply(System.Numerics.Vector<ulong> a,
                                            System.Numerics.Vector<ulong> b,
                                            System.Numerics.Vector<ulong> ones);
        ulong Apply(ulong a, ulong b);
    }

    // Complement is written as XOR with an all-ones vector: Vector.OnesComplement
    // postdates the netstandard2.0 surface this runtime also builds against. The
    // ones vector is passed in rather than read from a static field, so the loop
    // keeps it in a register instead of reloading it every iteration (reloading
    // it cost more than the vectorization saved).

    private readonly struct WAnd : IBitWordOp
    {
        public System.Numerics.Vector<ulong> Apply(System.Numerics.Vector<ulong> a, System.Numerics.Vector<ulong> b, System.Numerics.Vector<ulong> ones) => a & b;
        public ulong Apply(ulong a, ulong b) => a & b;
    }
    private readonly struct WIor : IBitWordOp
    {
        public System.Numerics.Vector<ulong> Apply(System.Numerics.Vector<ulong> a, System.Numerics.Vector<ulong> b, System.Numerics.Vector<ulong> ones) => a | b;
        public ulong Apply(ulong a, ulong b) => a | b;
    }
    private readonly struct WXor : IBitWordOp
    {
        public System.Numerics.Vector<ulong> Apply(System.Numerics.Vector<ulong> a, System.Numerics.Vector<ulong> b, System.Numerics.Vector<ulong> ones) => a ^ b;
        public ulong Apply(ulong a, ulong b) => a ^ b;
    }
    private readonly struct WNand : IBitWordOp
    {
        public System.Numerics.Vector<ulong> Apply(System.Numerics.Vector<ulong> a, System.Numerics.Vector<ulong> b, System.Numerics.Vector<ulong> ones) => (a & b) ^ ones;
        public ulong Apply(ulong a, ulong b) => ~(a & b);
    }
    private readonly struct WNor : IBitWordOp
    {
        public System.Numerics.Vector<ulong> Apply(System.Numerics.Vector<ulong> a, System.Numerics.Vector<ulong> b, System.Numerics.Vector<ulong> ones) => (a | b) ^ ones;
        public ulong Apply(ulong a, ulong b) => ~(a | b);
    }
    private readonly struct WEqv : IBitWordOp
    {
        public System.Numerics.Vector<ulong> Apply(System.Numerics.Vector<ulong> a, System.Numerics.Vector<ulong> b, System.Numerics.Vector<ulong> ones) => (a ^ b) ^ ones;
        public ulong Apply(ulong a, ulong b) => ~(a ^ b);
    }
    private readonly struct WAndc1 : IBitWordOp
    {
        public System.Numerics.Vector<ulong> Apply(System.Numerics.Vector<ulong> a, System.Numerics.Vector<ulong> b, System.Numerics.Vector<ulong> ones) => (a ^ ones) & b;
        public ulong Apply(ulong a, ulong b) => ~a & b;
    }
    private readonly struct WAndc2 : IBitWordOp
    {
        public System.Numerics.Vector<ulong> Apply(System.Numerics.Vector<ulong> a, System.Numerics.Vector<ulong> b, System.Numerics.Vector<ulong> ones) => a & (b ^ ones);
        public ulong Apply(ulong a, ulong b) => a & ~b;
    }
    private readonly struct WOrc1 : IBitWordOp
    {
        public System.Numerics.Vector<ulong> Apply(System.Numerics.Vector<ulong> a, System.Numerics.Vector<ulong> b, System.Numerics.Vector<ulong> ones) => (a ^ ones) | b;
        public ulong Apply(ulong a, ulong b) => ~a | b;
    }
    private readonly struct WOrc2 : IBitWordOp
    {
        public System.Numerics.Vector<ulong> Apply(System.Numerics.Vector<ulong> a, System.Numerics.Vector<ulong> b, System.Numerics.Vector<ulong> ones) => a | (b ^ ones);
        public ulong Apply(ulong a, ulong b) => a | ~b;
    }

    /// <summary>
    /// WORDS words of A op B into R. The three arrays may be the same object:
    /// each lane reads its own index before writing it, so an in-place result
    /// (the (bit-and x y t) form) is safe.
    /// </summary>
    private static void ApplyWords<TOp>(LispVector a, LispVector b, LispVector r, int words)
        where TOp : struct, IBitWordOp
    {
        var op = default(TOp);
        ulong[] wa = a._bitData!, wb = b._bitData!, wr = r._bitData!;
        var va = System.Runtime.InteropServices.MemoryMarshal
                     .Cast<ulong, System.Numerics.Vector<ulong>>(wa.AsSpan(0, words));
        var vb = System.Runtime.InteropServices.MemoryMarshal
                     .Cast<ulong, System.Numerics.Vector<ulong>>(wb.AsSpan(0, words));
        var vr = System.Runtime.InteropServices.MemoryMarshal
                     .Cast<ulong, System.Numerics.Vector<ulong>>(wr.AsSpan(0, words));
        var ones = new System.Numerics.Vector<ulong>(ulong.MaxValue);
        // Walking by reference rather than by index: three bounds checks an
        // iteration is 16% of a loop this tight (40.5 -> 46.9 GB/s measured).
        // Unrolling was tried and is slower.
        ref var pa = ref System.Runtime.InteropServices.MemoryMarshal.GetReference(va);
        ref var pb = ref System.Runtime.InteropServices.MemoryMarshal.GetReference(vb);
        ref var pr = ref System.Runtime.InteropServices.MemoryMarshal.GetReference(vr);
        int vn = vr.Length;
        for (int i = 0; i < vn; i++)
            System.Runtime.CompilerServices.Unsafe.Add(ref pr, i) =
                op.Apply(System.Runtime.CompilerServices.Unsafe.Add(ref pa, i),
                         System.Runtime.CompilerServices.Unsafe.Add(ref pb, i), ones);
        // The words the vector view could not cover (a partial last group).
        for (int w = vn * System.Numerics.Vector<ulong>.Count; w < words; w++)
            wr[w] = op.Apply(wa[w], wb[w]);
    }

    private static LispVector GetBitArray(LispObject obj, string fname)
    {
        if (obj is LispVector v && v.IsBitVector) return v;
        throw new LispErrorException(new LispTypeError($"{fname}: not a bit-array", obj));
    }

    /// <summary>The type a second bit array or a result array must have next to A: (ARRAY BIT (d1 d2 ...)).</summary>
    private static LispObject BitArrayTypeLike(LispVector a)
    {
        var dims = new LispObject[a.Rank];
        var d = a.Dimensions;
        for (int i = 0; i < dims.Length; i++) dims[i] = Fixnum.Make(d[i]);
        return List(Startup.Sym("ARRAY"), Startup.Sym("BIT"), List(dims));
    }

    private static bool SameBitDimensions(LispVector x, LispVector y)
    {
        if (x.Rank != y.Rank) return false;
        if (x._dimensions == null || y._dimensions == null) return x.Capacity == y.Capacity;
        for (int i = 0; i < x._dimensions.Length; i++)
            if (x._dimensions[i] != y._dimensions[i]) return false;
        return true;
    }

    public static LispVector BitOp(LispObject[] args, string fname, Func<int, int, int> op)
    {
        if (args.Length < 2) throw new LispErrorException(new LispProgramError($"{fname}: too few arguments"));
        if (args.Length > 3) throw new LispErrorException(new LispProgramError($"{fname}: too many arguments"));
        var a1 = GetBitArray(args[0], fname);
        var a2 = GetBitArray(args[1], fname);
        int size = a1.Capacity;
        if (a2.Capacity != size || !SameBitDimensions(a1, a2))
            throw new LispErrorException(new LispTypeError($"{fname}: arrays must have the same dimensions", args[1], BitArrayTypeLike(a1)));
        LispVector result;
        if (args.Length >= 3 && args[2] is LispVector rv && rv.IsBitVector)
        {
            // The result array has the dimensions of the arguments (CLHS bit-and).
            if (rv.Capacity != size || !SameBitDimensions(rv, a1))
                throw new LispErrorException(new LispTypeError($"{fname}: the result array has other dimensions than the arguments", rv, BitArrayTypeLike(a1)));
            result = rv;
        }
        else if (args.Length >= 3 && args[2] is T)
            result = a1;
        else if (args.Length >= 3 && args[2] is not Nil)
            throw new LispErrorException(new LispTypeError($"{fname}: the result argument is not a bit array, T or NIL", args[2],
                Startup.Sym("BIT-VECTOR")));
        else
        {
            if (a1.Rank != 1)
            {
                var items = new LispObject[size];
                Compat.Fill(items, Fixnum.Make(0));
                result = new LispVector(items, a1.Dimensions, "BIT");
            }
            else
                result = new LispVector(size, Fixnum.Make(0), "BIT");
        }

        // Fast path: all three have packed bit data -> operate on ulong[] directly
        if (a1._bitData != null && a2._bitData != null && result._bitData != null)
        {
            int words = a1._bitData.Length;
            // Encode truth table as 4-bit code to select direct operation
            int code = ((op(1, 1) & 1) << 3) | ((op(1, 0) & 1) << 2) | ((op(0, 1) & 1) << 1) | (op(0, 0) & 1);
            switch (code)
            {
                case 0b1000: ApplyWords<WAnd>  (a1, a2, result, words); break; // AND
                case 0b1110: ApplyWords<WIor>  (a1, a2, result, words); break; // IOR
                case 0b0110: ApplyWords<WXor>  (a1, a2, result, words); break; // XOR
                case 0b0111: ApplyWords<WNand> (a1, a2, result, words); break; // NAND
                case 0b0001: ApplyWords<WNor>  (a1, a2, result, words); break; // NOR
                case 0b1001: ApplyWords<WEqv>  (a1, a2, result, words); break; // EQV
                case 0b0010: ApplyWords<WAndc1>(a1, a2, result, words); break; // ~a1 & a2
                case 0b0100: ApplyWords<WAndc2>(a1, a2, result, words); break; // a1 & ~a2
                case 0b1011: ApplyWords<WOrc1> (a1, a2, result, words); break; // ~a1 | a2
                case 0b1101: ApplyWords<WOrc2> (a1, a2, result, words); break; // a1 | ~a2
                default: // Arbitrary truth table: no CL operator produces one.
                    for (int w = 0; w < words; w++)
                    {
                        ulong v1 = a1._bitData[w], v2 = a2._bitData[w];
                        ulong r = 0;
                        if ((code & 1) != 0) r |= ~v1 & ~v2;
                        if ((code & 2) != 0) r |= ~v1 & v2;
                        if ((code & 4) != 0) r |= v1 & ~v2;
                        if ((code & 8) != 0) r |= v1 & v2;
                        result._bitData[w] = r;
                    }
                    break;
            }
            return result;
        }

        // Slow path: element-by-element (displaced arrays, etc.)
        for (int i = 0; i < size; i++)
        {
            int b1 = a1.GetElement(i) is Fixnum f1 ? (int)f1.Value : 0;
            int b2 = a2.GetElement(i) is Fixnum f2 ? (int)f2.Value : 0;
            result.SetElement(i, Fixnum.Make(op(b1, b2) & 1));
        }
        return result;
    }

    public static LispVector BitOpUnary(LispObject[] args, string fname, Func<int, int> op)
    {
        if (args.Length < 1) throw new LispErrorException(new LispProgramError($"{fname}: too few arguments"));
        if (args.Length > 2) throw new LispErrorException(new LispProgramError($"{fname}: too many arguments"));
        var a1 = GetBitArray(args[0], fname);
        int size = a1.Capacity;
        LispVector result;
        if (args.Length >= 2 && args[1] is LispVector rv && rv.IsBitVector)
        {
            if (rv.Capacity != size || !SameBitDimensions(rv, a1))
                throw new LispErrorException(new LispTypeError($"{fname}: the result array has other dimensions than the argument", rv, BitArrayTypeLike(a1)));
            result = rv;
        }
        else if (args.Length >= 2 && args[1] is T)
            result = a1;
        else if (args.Length >= 2 && args[1] is not Nil)
            throw new LispErrorException(new LispTypeError($"{fname}: the result argument is not a bit array, T or NIL", args[1],
                Startup.Sym("BIT-VECTOR")));
        else
        {
            if (a1.Rank != 1)
            {
                var items = new LispObject[size];
                Compat.Fill(items, Fixnum.Make(0));
                result = new LispVector(items, a1.Dimensions, "BIT");
            }
            else
                result = new LispVector(size, Fixnum.Make(0), "BIT");
        }

        // Fast path: packed bit data
        if (a1._bitData != null && result._bitData != null)
        {
            int words = a1._bitData.Length;
            int test1 = op(1);
            int test0 = op(0);
            for (int w = 0; w < words; w++)
            {
                ulong v1 = a1._bitData[w];
                ulong r = 0;
                if ((test0 & 1) != 0) r |= ~v1;
                if ((test1 & 1) != 0) r |= v1;
                result._bitData[w] = r;
            }
            return result;
        }

        // Slow path
        for (int i = 0; i < size; i++)
        {
            int b1 = a1.GetElement(i) is Fixnum f1 ? (int)f1.Value : 0;
            result.SetElement(i, Fixnum.Make(op(b1) & 1));
        }
        return result;
    }

    // Character access and comparison
    // CHAR is like AREF - it ignores the fill pointer and accesses raw elements
    public static LispObject CharAccess(LispObject str, LispObject index)
    {
        // CHAR/SCHAR address the whole string, fill pointer or not, so the limit
        // is the storage size. A non-integer index used to become -1 and index
        // the char[] with it.
        int idx = IntArg("CHAR", "index", index);
        if (str is LispString s)
        {
            if ((uint)idx >= (uint)s.Length) throw IndexError("CHAR", idx, s.Length, "string");
            return LispChar.Make(s[idx]);
        }
        if (str is LispVector v && v.IsCharVector)
        {
            if ((uint)idx >= (uint)v.Capacity) throw IndexError("CHAR", idx, v.Capacity, "string");
            return v.GetElement(idx) is LispChar lc ? (LispObject)lc : LispChar.Make('\0');
        }
        throw new LispErrorException(new LispTypeError("CHAR: invalid arguments", str, Startup.Sym("STRING")));
    }

    /// <summary>
    /// (CHAR-CODE (SCHAR s i)) -- and the CHAR spelling of it -- as a raw int64.
    /// The typed entry for a string scan, the counterpart of ArefNumL for a
    /// numeric array: no boxed index on the way in and no LispChar on the way
    /// out, which is the whole cost of the loop when the body does nothing but
    /// accumulate codes. Scanning 1 MB allocated 983,042 Fixnums (one per index
    /// past the small-integer cache) before this existed.
    ///
    /// Anything the fast path does not recognise -- an adjustable string, an
    /// index out of range, a non-string -- falls through to CHAR itself, so the
    /// error a caller sees is the one CHAR signals rather than a .NET cast.
    ///
    /// The backing is selected once and the bound is read off the object that
    /// is about to be indexed. Written the obvious way -- test LENGTH, then
    /// index -- the copy-on-write question is asked twice per character and
    /// the bound is checked twice, once here against LENGTH and once by the
    /// element load itself. The JIT keeps all of that in the loop: on a 1 MB
    /// scan the obvious spelling ran 5.0x a C# string walk and this one runs
    /// 2.1x, with the character load unchanged. What is left is the type test,
    /// which is re-done per character because the argument is a LispObject.
    ///
    /// A string has two runtime representations and both take the fast path.
    /// MAKE-STRING and the reader build a LispString; MAKE-ARRAY with
    /// :element-type CHARACTER builds a LispVector whose character storage is
    /// the char[] of backing kind 7, and VECTOR-PUSH-EXTEND into an adjustable
    /// character vector is that one. They answer the same SIMPLE-STRING-P and
    /// the same TYPE-OF, so a caller cannot tell them apart, and gating only on
    /// LispString left the second reading one boxed index and one character
    /// object per element -- 11.1 ns a character against 0.80, a 14x gap on the
    /// same declaration. The vector arm requires rank 1 and no displacement:
    /// a displaced vector's elements are not its own, and a multidimensional
    /// one keeps the linear-index behaviour CHAR already has.
    /// </summary>
    [System.Runtime.CompilerServices.MethodImpl(
        System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static long CharCodeAtL(LispObject str, long index)
    {
        if (str is LispString s)
        {
            char[]? c = s.CharsOrNull;
            if (c != null)
            {
                if ((ulong)index < (ulong)c.Length) return c[(int)index];
            }
            else
            {
                string t = s.StrOrNull!;
                if ((ulong)index < (ulong)t.Length) return t[(int)index];
            }
        }

        return CharCodeAtOther(str, index);
    }

    /// <summary>
    /// Everything CharCodeAtL's inlined body does not handle. Kept out of line
    /// on purpose: CharCodeAtL is AggressiveInlining and its whole value is
    /// being small enough to inline into a scan loop, and folding these two
    /// arms into it cost the LispString path 17 percent even though that path
    /// never reaches them. The vector arm pays one static call per character
    /// and is still several times cheaper than the boxed route below it.
    /// </summary>
    [System.Runtime.CompilerServices.MethodImpl(
        System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
    private static long CharCodeAtOther(LispObject str, long index)
    {
        if (str is LispVector v && v._numKind == 7 && v._displacedTo == null
            && v._dimensions == null && v._numData is char[] cv
            && (ulong)index < (ulong)cv.Length)
            return cv[(int)index];
        return ((Fixnum)CharCode(CharAccess(str, Fixnum.Make(index)))).Value;
    }

    /// <summary>
    /// (SCHAR s i) -- and the CHAR spelling of it -- with a raw int64 index.
    /// The value-position counterpart of CharCodeAtL: the character object is
    /// still what comes out, but the subscript never becomes a Fixnum on the
    /// way in and the call reaches the element read directly instead of going
    /// through a symbol lookup and a virtual Invoke.
    ///
    /// Anything the fast path does not recognise falls through to CHAR itself,
    /// so the error a caller sees is the one CHAR signals: an index out of
    /// range and a non-string. The adjustable or fill-pointered string is a
    /// LispVector, and its character storage now takes the fast path too
    /// (see CharCodeAtL); what still falls through is a displaced or
    /// multidimensional one, whose elements are not the ones a direct read
    /// against its own buffer would return.
    /// </summary>
    [System.Runtime.CompilerServices.MethodImpl(
        System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static LispObject CharAtL(LispObject str, long index)
    {
        if (str is LispString s)
        {
            char[]? c = s.CharsOrNull;
            if (c != null)
            {
                if ((ulong)index < (ulong)c.Length) return LispChar.Make(c[(int)index]);
            }
            else
            {
                string t = s.StrOrNull!;
                if ((ulong)index < (ulong)t.Length) return LispChar.Make(t[(int)index]);
            }
        }

        return CharAtOther(str, index);
    }

    /// <summary>The out-of-line half of CharAtL, for the same reason
    /// CharCodeAtOther is out of line.</summary>
    [System.Runtime.CompilerServices.MethodImpl(
        System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
    private static LispObject CharAtOther(LispObject str, long index)
    {
        if (str is LispVector v && v._numKind == 7 && v._displacedTo == null
            && v._dimensions == null && v._numData is char[] cv
            && (ulong)index < (ulong)cv.Length)
            return LispChar.Make(cv[(int)index]);
        return CharAccess(str, Fixnum.Make(index));
    }

    /// <summary>
    /// CHAR-CODE as a raw int64, for a value the compiler already believes is a
    /// character (a local declared CHARACTER). Comparing two characters is
    /// comparing their codes, so the comparison operators lower to this and an
    /// integer compare rather than building a boolean object and testing it.
    ///
    /// A violated declaration signals the TYPE-ERROR CHAR-CODE would, not a .NET
    /// cast failure: the declaration is the writer's, and being wrong about it
    /// has to read as a type error.
    /// </summary>
    [System.Runtime.CompilerServices.MethodImpl(
        System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static long CharCodeOfL(LispObject c)
    {
        if (c is LispChar lc) return lc.Value;
        return ((Fixnum)CharCode(c)).Value;
    }

    public static LispObject CharSet(LispObject str, LispObject index, LispObject value)
    {
        if (value is LispChar c)
        {
            int idx = IntArg("(SETF CHAR)", "index", index);
            if (str is LispString s)
            {
                if ((uint)idx >= (uint)s.Length)
                    throw IndexError("(SETF CHAR)", idx, s.Length, "string");
                s[idx] = c.Value;
                return value;
            }
            if (str is LispVector v && v.IsCharVector)
            {
                if ((uint)idx >= (uint)v.Capacity)
                    throw IndexError("(SETF CHAR)", idx, v.Capacity, "string");
                v.SetElement(idx, c);
                return value;
            }
        }
        // The value is the datum when it is not a character; otherwise the string is the one at fault.
        if (value is not LispChar)
            throw new LispErrorException(new LispTypeError("(SETF CHAR): not a character", value, Startup.Sym("CHARACTER")));
        throw new LispErrorException(new LispTypeError("(SETF CHAR): not a string", str, Startup.Sym("STRING")));
    }

    /// <summary>The code of the character VALUE, or -1 when it is no character: what a store into a
    /// hoisted char[] buffer tests before it stores (a code above 65535 or -1 takes the helper).</summary>
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static long CharCodeOrMinus1(LispObject value) => value is LispChar c ? c.Value : -1;

    /// <summary>(SETF CHAR) with the subscript already an int64. A simple string
    /// within bounds and a character value is written directly; every other
    /// case, errors included, is CharSet's, so the answers and the conditions
    /// are the ones CharSet gives.</summary>
    [System.Runtime.CompilerServices.MethodImpl(
        System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static LispObject CharSetL(LispObject str, long index, LispObject value)
    {
        if (value is LispChar c && str is LispString s)
        {
            var arr = s.CharsOrNull;
            if (arr != null)
            {
                if ((ulong)index < (ulong)arr.Length)
                {
                    arr[(int)index] = c.Value;
                    return value;
                }
            }
            else if ((ulong)index < (ulong)s.Length)
            {
                s[(int)index] = c.Value;
                return value;
            }
        }
        else if (value is LispChar && str is LispVector v && (ulong)index < (ulong)v.Length && v.IsCharVector)
        {
            // A MAKE-ARRAY :ELEMENT-TYPE CHARACTER vector: no Fixnum is built for the subscript.
            v.SetElement((int)index, value);
            return value;
        }
        return CharSet(str, Fixnum.Make(index), value);
    }

    /// <summary>(SETF (CHAR STR INDEX) (CODE-CHAR CODE)) with both numbers raw: the
    /// character is never built for a simple string and a code below 65536;
    /// anything else is CharSetL of the character CODE-CHAR makes.</summary>
    public static LispObject CharSetCodeL(LispObject str, long index, long code)
    {
        if ((ulong)code <= char.MaxValue && str is LispString s && CharStoreFast(s, index, (char)code))
            return LispChar.Make((char)code);
        return CharSetL(str, index, CodeCharL(code));
    }

    /// <summary>CharSetCodeL for a caller that drops the value.</summary>
    public static void CharSetCodeVoidL(LispObject str, long index, long code)
    {
        if ((ulong)code <= char.MaxValue && str is LispString s && CharStoreFast(s, index, (char)code))
            return;
        CharSetL(str, index, CodeCharL(code));
    }

    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    private static bool CharStoreFast(LispString s, long index, char c)
    {
        var arr = s.CharsOrNull;
        if (arr != null)
        {
            if ((ulong)index >= (ulong)arr.Length) return false;
            arr[(int)index] = c;
            return true;
        }
        if ((ulong)index >= (ulong)s.Length) return false;
        s[(int)index] = c;
        return true;
    }

    /// <summary>(SETF (CHAR STR INDEX) (CODE-CHAR CODE)) with CODE any object: the same fast store
    /// for a fixnum code below 65536, otherwise CHAR-SET of what CODE-CHAR answers (its error included).</summary>
    public static LispObject CharSetCodeObjL(LispObject str, long index, LispObject code)
    {
        if (code is Fixnum f && (ulong)f.Value <= char.MaxValue && str is LispString s && CharStoreFast(s, index, (char)f.Value))
            return LispChar.Make((char)f.Value);
        return CharSetL(str, index, CodeChar(code));
    }

    /// <summary>CharSetCodeObjL for a caller that drops the value.</summary>
    public static void CharSetCodeObjVoidL(LispObject str, long index, LispObject code)
    {
        if (code is Fixnum f && (ulong)f.Value <= char.MaxValue && str is LispString s && CharStoreFast(s, index, (char)f.Value))
            return;
        CharSetL(str, index, CodeChar(code));
    }

    /// <summary>CODE-CHAR of an int64: the character for a code in range, NIL
    /// from char-code-limit up, and CodeChar's error for a negative code.</summary>
    [System.Runtime.CompilerServices.MethodImpl(
        System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static LispObject CodeCharL(long code)
    {
        if ((ulong)code <= char.MaxValue) return LispChar.Make((char)code);
        return CodeChar(Fixnum.Make(code));
    }

    public static LispObject FillPointer(LispObject vec)
    {
        if (vec is LispVector v && v.HasFillPointer) return Fixnum.Make(v.Length);
        throw new LispErrorException(new LispTypeError("FILL-POINTER: not a vector with fill-pointer", vec));
    }

    public static LispObject ArrayRank1(LispObject obj) => obj switch
    {
        LispVector v => Fixnum.Make(v.Rank),
        LispString => Fixnum.Make(1),
        LispDotNetObject { Value: System.Array a } => Fixnum.Make(a.Rank),
        _ => throw new LispErrorException(new LispTypeError("ARRAY-RANK: not an array", obj))
    };

    public static LispObject ArrayTotalSize1(LispObject obj) => obj switch
    {
        LispVector v => Fixnum.Make(v.Capacity),
        LispString s => Fixnum.Make(s.Length),
        LispDotNetObject { Value: System.Array a } => Fixnum.Make(a.Length),
        _ => throw new LispErrorException(new LispTypeError("ARRAY-TOTAL-SIZE: not an array", obj))
    };

    public static LispObject ArrayDimension2(LispObject arr, LispObject axisObj)
    {
        // The axis number is an integer, whatever the array: 'bad, 1.0, NIL and a bignum are not.
        if (axisObj is not Fixnum && axisObj is not Bignum)
            throw new LispErrorException(new LispTypeError("ARRAY-DIMENSION: axis number must be an integer",
                axisObj, Startup.Sym("INTEGER")));
        int axis = axisObj is Fixnum fa && fa.Value >= int.MinValue && fa.Value <= int.MaxValue
            ? (int)fa.Value : -1;
        if (arr is LispVector v) {
            int rank = v.Rank;
            if (axis < 0 || axis >= rank)
                throw new LispErrorException(new LispProgramError($"ARRAY-DIMENSION: axis {axis} out of range for rank-{rank} array"));
            return Fixnum.Make(v.Dimension(axis));
        }
        if (arr is LispString s) {
            if (axis != 0) throw new LispErrorException(new LispProgramError("ARRAY-DIMENSION: axis out of range"));
            return Fixnum.Make(s.Length);
        }
        if (TryDotNetArray(arr, out var da)) {
            int rank = da.Rank;
            if (axis < 0 || axis >= rank)
                throw new LispErrorException(new LispProgramError($"ARRAY-DIMENSION: axis {axis} out of range for rank-{rank} array"));
            return Fixnum.Make(da.GetLength(axis));
        }
        throw new LispErrorException(new LispTypeError("ARRAY-DIMENSION: not an array", arr));
    }

    /// <summary>VECTOR-POP: the fill pointer goes down by one and the element there is the value.</summary>
    /// <summary>The type a vector must have for VECTOR-POP, VECTOR-PUSH, FILL-POINTER and friends:
    /// the EXPECTED-TYPE of the TYPE-ERROR they signal for a vector without a fill pointer.</summary>
    internal static LispObject FillPointerVectorType() =>
        List(Startup.Sym("AND"), Startup.Sym("VECTOR"),
             List(Startup.Sym("SATISFIES"), Startup.Sym("ARRAY-HAS-FILL-POINTER-P")));

    public static LispObject VectorPop1(LispObject array)
    {
        if (array is not LispVector vec)
            throw new LispErrorException(new LispTypeError("VECTOR-POP: not a vector with fill pointer", array, FillPointerVectorType()));
        if (!vec.HasFillPointer)
            throw new LispErrorException(new LispTypeError("VECTOR-POP: vector has no fill pointer", array, FillPointerVectorType()));
        if (vec.Length == 0)
            throw new LispErrorException(new LispError("VECTOR-POP: vector is empty"));
        int newLen = vec.Length - 1;
        vec.SetFillPointer(newLen);
        return vec.GetElement(newLen);
    }

    public static LispObject SetFillPointer(LispObject vec, LispObject fp)
    {
        if (vec is LispVector v && v.HasFillPointer && fp is Fixnum f)
        {
            // A fill pointer may sit anywhere from 0 to the total size, the last
            // position meaning "full". Past that it used to be stored as-is and
            // blow up later in whatever read the vector next.
            if (f.Value < 0 || f.Value > v.Capacity)
                throw new LispErrorException(new LispTypeError(
                    $"(SETF FILL-POINTER): {f.Value} out of range for vector of size {v.Capacity}",
                    fp, List(Startup.Sym("INTEGER"), Fixnum.Make(0), Fixnum.Make(v.Capacity))));
            v.SetFillPointer((int)f.Value);
            return fp;
        }
        // The new value is what is wrong when the vector has a fill pointer; otherwise the vector is.
        if (vec is LispVector { HasFillPointer: true })
            throw new LispErrorException(new LispTypeError("(SETF FILL-POINTER): the new fill pointer is not an integer", fp, Startup.Sym("UNSIGNED-BYTE")));
        throw new LispErrorException(new LispTypeError("(SETF FILL-POINTER): invalid arguments", vec,
            List(Startup.Sym("AND"), Startup.Sym("VECTOR"), List(Startup.Sym("SATISFIES"), Startup.Sym("ARRAY-HAS-FILL-POINTER-P")))));
    }

    // The first non-character among the two arguments, named with its value.
    private static LispErrorException CharCmpError(string fn, LispObject a, LispObject b)
    {
        var bad = a is LispChar ? b : a;
        return new LispErrorException(new LispTypeError(
            $"{fn}: not a character: {FormatObject(bad, true)}", bad, Startup.Sym("CHARACTER")));
    }

    public static LispObject CharEqual(LispObject a, LispObject b)
    {
        if (a is LispChar ca && b is LispChar cb)
            return ca.Value == cb.Value ? T.Instance : Nil.Instance;
        throw CharCmpError("CHAR=", a, b);
    }

    public static LispObject CharLt(LispObject a, LispObject b) =>
        a is LispChar ca && b is LispChar cb
            ? (ca.Value < cb.Value ? T.Instance : Nil.Instance)
            : throw CharCmpError("CHAR<", a, b);
    public static LispObject CharGt(LispObject a, LispObject b) =>
        a is LispChar ca && b is LispChar cb
            ? (ca.Value > cb.Value ? T.Instance : Nil.Instance)
            : throw CharCmpError("CHAR>", a, b);
    public static LispObject CharLe(LispObject a, LispObject b) =>
        a is LispChar ca && b is LispChar cb
            ? (ca.Value <= cb.Value ? T.Instance : Nil.Instance)
            : throw CharCmpError("CHAR<=", a, b);
    public static LispObject CharGe(LispObject a, LispObject b) =>
        a is LispChar ca && b is LispChar cb
            ? (ca.Value >= cb.Value ? T.Instance : Nil.Instance)
            : throw CharCmpError("CHAR>=", a, b);
    public static LispObject CharNotEqual(LispObject a, LispObject b) =>
        a is LispChar ca && b is LispChar cb
            ? (ca.Value != cb.Value ? T.Instance : Nil.Instance)
            : throw CharCmpError("CHAR/=", a, b);

    // Case-insensitive character comparisons
    public static char CharFoldCase(LispChar c) => CharCase.Fold(c.Value);
    public static LispObject CharEqualCI(LispObject a, LispObject b) =>
        a is LispChar ca && b is LispChar cb
            ? (CharFoldCase(ca) == CharFoldCase(cb) ? T.Instance : Nil.Instance)
            : throw CharCmpError("CHAR-EQUAL", a, b);
    public static LispObject CharNotEqualCI(LispObject a, LispObject b) =>
        a is LispChar ca && b is LispChar cb
            ? (CharFoldCase(ca) != CharFoldCase(cb) ? T.Instance : Nil.Instance)
            : throw CharCmpError("CHAR-NOT-EQUAL", a, b);
    public static LispObject CharLesspCI(LispObject a, LispObject b) =>
        a is LispChar ca && b is LispChar cb
            ? (CharFoldCase(ca) < CharFoldCase(cb) ? T.Instance : Nil.Instance)
            : throw CharCmpError("CHAR-LESSP", a, b);
    public static LispObject CharGreaterpCI(LispObject a, LispObject b) =>
        a is LispChar ca && b is LispChar cb
            ? (CharFoldCase(ca) > CharFoldCase(cb) ? T.Instance : Nil.Instance)
            : throw CharCmpError("CHAR-GREATERP", a, b);
    public static LispObject CharNotLesspCI(LispObject a, LispObject b) =>
        a is LispChar ca && b is LispChar cb
            ? (CharFoldCase(ca) >= CharFoldCase(cb) ? T.Instance : Nil.Instance)
            : throw CharCmpError("CHAR-NOT-LESSP", a, b);
    public static LispObject CharNotGreaterpCI(LispObject a, LispObject b) =>
        a is LispChar ca && b is LispChar cb
            ? (CharFoldCase(ca) <= CharFoldCase(cb) ? T.Instance : Nil.Instance)
            : throw CharCmpError("CHAR-NOT-GREATERP", a, b);

    // Character predicates
    public static LispObject UpperCaseP(LispObject obj) =>
        obj is LispChar c ? (CharCase.IsUpper(c.Value) ? T.Instance : Nil.Instance)
            : throw new LispErrorException(new LispTypeError("UPPER-CASE-P: not a character", obj));
    public static LispObject LowerCaseP(LispObject obj) =>
        obj is LispChar c ? (CharCase.IsLower(c.Value) ? T.Instance : Nil.Instance)
            : throw new LispErrorException(new LispTypeError("LOWER-CASE-P: not a character", obj));
    public static LispObject AlphaCharP(LispObject obj) =>
        obj is LispChar c ? (char.IsLetter(c.Value) ? T.Instance : Nil.Instance)
            : throw new LispErrorException(new LispTypeError("ALPHA-CHAR-P: not a character", obj));
    public static LispObject Alphanumericp(LispObject obj) =>
        obj is LispChar c ? (char.IsLetter(c.Value) || (c.Value >= '0' && c.Value <= '9') ? T.Instance : Nil.Instance)
            : throw new LispErrorException(new LispTypeError("ALPHANUMERICP: not a character", obj));
    // Bool-returning forms of the predicates above, which compile-if fuses into a branch
    // (no T / NIL object and no unwrap of a values bundle in between).
    // CHAR=, CHAR/= and (EQL x #\c) as bool calls for compile-if to fuse into a branch.
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static bool IsTrueCharEq(LispObject a, LispObject b)
        => a is LispChar ca && b is LispChar cb ? ca.Value == cb.Value : IsTrueCharEqSlow(a, b);
    private static bool IsTrueCharEqSlow(LispObject a, LispObject b)
    {
        a = Primary(a); b = Primary(b);
        if (a is LispChar ca && b is LispChar cb) return ca.Value == cb.Value;
        throw CharCmpError("CHAR=", a, b);
    }
    public static bool IsTrueCharNe(LispObject a, LispObject b)
    {
        a = Primary(a); b = Primary(b);
        if (a is LispChar ca && b is LispChar cb) return ca.Value != cb.Value;
        throw CharCmpError("CHAR/=", a, b);
    }
    // The codes of a character comparison the compiler makes without building the characters: the case fold
    // CHAR-EQUAL uses, and the CHAR-UPCASE / CHAR-DOWNCASE maps, on a raw code.
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static long FoldCodeL(long code) => CharCase.Fold((char)code);
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static long UpcaseCodeL(long code) => CharCase.Upcase((char)code);
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static long DowncaseCodeL(long code) => CharCase.Downcase((char)code);
    // CHAR-EQUAL / CHAR-NOT-EQUAL (two arguments) as bool calls: the same fold as CharEqualCI.
    public static bool IsTrueCharEqualCI(LispObject a, LispObject b)
    {
        a = Primary(a); b = Primary(b);
        if (a is LispChar ca && b is LispChar cb) return CharCase.Fold(ca.Value) == CharCase.Fold(cb.Value);
        throw CharCmpError("CHAR-EQUAL", a, b);
    }
    public static bool IsTrueCharNotEqualCI(LispObject a, LispObject b)
    {
        a = Primary(a); b = Primary(b);
        if (a is LispChar ca && b is LispChar cb) return CharCase.Fold(ca.Value) != CharCase.Fold(cb.Value);
        throw CharCmpError("CHAR-NOT-EQUAL", a, b);
    }
    // CHAR< CHAR> CHAR<= CHAR>= (two arguments) and the chained forms of three arguments, as bool calls
    // for compile-if to fuse into a branch. The three-argument forms check all three arguments first,
    // as the variadic entry does, then compare in pairs: (char<= #\0 c #\9) is the usual one.
    public static bool IsTrueCharLt(LispObject a, LispObject b)
    { a = Primary(a); b = Primary(b); if (a is LispChar x && b is LispChar y) return x.Value < y.Value; throw CharCmpError("CHAR<", a, b); }
    public static bool IsTrueCharGt(LispObject a, LispObject b)
    { a = Primary(a); b = Primary(b); if (a is LispChar x && b is LispChar y) return x.Value > y.Value; throw CharCmpError("CHAR>", a, b); }
    public static bool IsTrueCharLe(LispObject a, LispObject b)
    { a = Primary(a); b = Primary(b); if (a is LispChar x && b is LispChar y) return x.Value <= y.Value; throw CharCmpError("CHAR<=", a, b); }
    public static bool IsTrueCharGe(LispObject a, LispObject b)
    { a = Primary(a); b = Primary(b); if (a is LispChar x && b is LispChar y) return x.Value >= y.Value; throw CharCmpError("CHAR>=", a, b); }

    // (CHAR<= lo x hi) with character literals at both ends: one test of the code against the range.
    // LO and HI are the codes of the inclusive range (the caller has already turned CHAR< into it).
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static bool IsTrueCharBetweenCode(LispObject a, int lo, int hi)
        => a is LispChar c ? (uint)(c.Value - lo) <= (uint)(hi - lo) : IsTrueCharBetweenSlow(a, lo, hi);
    private static bool IsTrueCharBetweenSlow(LispObject a, int lo, int hi)
    {
        a = Primary(a);
        if (a is LispChar c) return (uint)(c.Value - lo) <= (uint)(hi - lo);
        throw CharChainError("CHAR<=", a);
    }
    // The same test for a code the compiler already has as an integer.
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static bool CodeBetween(long code, int lo, int hi) => (ulong)(code - lo) <= (ulong)(long)(hi - lo);

    // CHAR< CHAR> CHAR<= CHAR>= of an operand and a character literal (the literal as its code).
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static bool IsTrueCharLtCode(LispObject a, int code) => a is LispChar c ? c.Value < code : IsTrueCharCmpCodeSlow(a, code, 0);
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static bool IsTrueCharGtCode(LispObject a, int code) => a is LispChar c ? c.Value > code : IsTrueCharCmpCodeSlow(a, code, 1);
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static bool IsTrueCharLeCode(LispObject a, int code) => a is LispChar c ? c.Value <= code : IsTrueCharCmpCodeSlow(a, code, 2);
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static bool IsTrueCharGeCode(LispObject a, int code) => a is LispChar c ? c.Value >= code : IsTrueCharCmpCodeSlow(a, code, 3);
    private static bool IsTrueCharCmpCodeSlow(LispObject a, int code, int kind)
    {
        a = Primary(a);
        if (a is LispChar c)
            return kind switch { 0 => c.Value < code, 1 => c.Value > code, 2 => c.Value <= code, _ => c.Value >= code };
        throw CharCmpError(kind switch { 0 => "CHAR<", 1 => "CHAR>", 2 => "CHAR<=", _ => "CHAR>=" }, a, LispChar.Make((char)code));
    }
    // The literal first: (CHAR< lit x) and so on; an error names the operator as written and the operands in order.
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static bool IsTrueCharCodeLt(LispObject a, int code) => a is LispChar c ? code < c.Value : IsTrueCharCodeCmpSlow(code, a, 0);
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static bool IsTrueCharCodeGt(LispObject a, int code) => a is LispChar c ? code > c.Value : IsTrueCharCodeCmpSlow(code, a, 1);
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static bool IsTrueCharCodeLe(LispObject a, int code) => a is LispChar c ? code <= c.Value : IsTrueCharCodeCmpSlow(code, a, 2);
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static bool IsTrueCharCodeGe(LispObject a, int code) => a is LispChar c ? code >= c.Value : IsTrueCharCodeCmpSlow(code, a, 3);
    private static bool IsTrueCharCodeCmpSlow(int code, LispObject a, int kind)
    {
        a = Primary(a);
        if (a is LispChar c)
            return kind switch { 0 => code < c.Value, 1 => code > c.Value, 2 => code <= c.Value, _ => code >= c.Value };
        throw CharCmpError(kind switch { 0 => "CHAR<", 1 => "CHAR>", 2 => "CHAR<=", _ => "CHAR>=" }, LispChar.Make((char)code), a);
    }

    private static void CharChainCheck(string op, LispObject a, LispObject b, LispObject c)
    {
        if (a is not LispChar) throw CharChainError(op, a);
        if (b is not LispChar) throw CharChainError(op, b);
        if (c is not LispChar) throw CharChainError(op, c);
    }
    private static LispErrorException CharChainError(string op, LispObject o)
        => new LispErrorException(new LispTypeError($"{op}: not a character", o, Startup.Sym("CHARACTER")));
    public static bool IsTrueCharEq3(LispObject a, LispObject b, LispObject c)
    { if (a is LispChar fa && b is LispChar fb && c is LispChar fc) return fa.Value == fb.Value && fb.Value == fc.Value;
      a = Primary(a); b = Primary(b); c = Primary(c); CharChainCheck("CHAR=", a, b, c);
      char x = ((LispChar)a).Value, y = ((LispChar)b).Value, z = ((LispChar)c).Value; return x == y && y == z; }
    public static bool IsTrueCharLt3(LispObject a, LispObject b, LispObject c)
    { if (a is LispChar fa && b is LispChar fb && c is LispChar fc) return fa.Value < fb.Value && fb.Value < fc.Value;
      a = Primary(a); b = Primary(b); c = Primary(c); CharChainCheck("CHAR<", a, b, c);
      char x = ((LispChar)a).Value, y = ((LispChar)b).Value, z = ((LispChar)c).Value; return x < y && y < z; }
    public static bool IsTrueCharGt3(LispObject a, LispObject b, LispObject c)
    { if (a is LispChar fa && b is LispChar fb && c is LispChar fc) return fa.Value > fb.Value && fb.Value > fc.Value;
      a = Primary(a); b = Primary(b); c = Primary(c); CharChainCheck("CHAR>", a, b, c);
      char x = ((LispChar)a).Value, y = ((LispChar)b).Value, z = ((LispChar)c).Value; return x > y && y > z; }
    public static bool IsTrueCharLe3(LispObject a, LispObject b, LispObject c)
    { if (a is LispChar fa && b is LispChar fb && c is LispChar fc) return fa.Value <= fb.Value && fb.Value <= fc.Value;
      a = Primary(a); b = Primary(b); c = Primary(c); CharChainCheck("CHAR<=", a, b, c);
      char x = ((LispChar)a).Value, y = ((LispChar)b).Value, z = ((LispChar)c).Value; return x <= y && y <= z; }
    public static bool IsTrueCharGe3(LispObject a, LispObject b, LispObject c)
    { if (a is LispChar fa && b is LispChar fb && c is LispChar fc) return fa.Value >= fb.Value && fb.Value >= fc.Value;
      a = Primary(a); b = Primary(b); c = Primary(c); CharChainCheck("CHAR>=", a, b, c);
      char x = ((LispChar)a).Value, y = ((LispChar)b).Value, z = ((LispChar)c).Value; return x >= y && y >= z; }
    // The three-operand chains where the answer is the object: T or NIL.
    public static LispObject CharEq3(LispObject a, LispObject b, LispObject c) => IsTrueCharEq3(a, b, c) ? T.Instance : Nil.Instance;
    public static LispObject CharLt3(LispObject a, LispObject b, LispObject c) => IsTrueCharLt3(a, b, c) ? T.Instance : Nil.Instance;
    public static LispObject CharGt3(LispObject a, LispObject b, LispObject c) => IsTrueCharGt3(a, b, c) ? T.Instance : Nil.Instance;
    public static LispObject CharLe3(LispObject a, LispObject b, LispObject c) => IsTrueCharLe3(a, b, c) ? T.Instance : Nil.Instance;
    public static LispObject CharGe3(LispObject a, LispObject b, LispObject c) => IsTrueCharGe3(a, b, c) ? T.Instance : Nil.Instance;

    // The same tests against a character literal, whose code is an immediate.
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static bool IsTrueEqlCode(LispObject a, int code)
        => a is LispChar fc ? fc.Value == code : IsTrueEqlCodeSlow(a, code);
    private static bool IsTrueEqlCodeSlow(LispObject a, int code) => Primary(a) is LispChar c && c.Value == code;
    // EQL against a fixnum literal that fits an int: the literal is an immediate, no second object.
    public static bool IsTrueEqlInt(LispObject a, int v) => Primary(a) is Fixnum f && f.Value == v;
    // The character test is inline; a value that is not a character (a multiple-values return to unwrap, or
    // an error) takes the out-of-line arm.
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static bool IsTrueCharEqCode(LispObject a, int code)
        => a is LispChar fc ? fc.Value == code : IsTrueCharEqCodeSlow(a, code);
    private static bool IsTrueCharEqCodeSlow(LispObject a, int code)
    {
        a = Primary(a);
        if (a is LispChar c) return c.Value == code;
        throw CharCmpError("CHAR=", a, LispChar.Make((char)code));
    }
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static bool IsTrueCharNeCode(LispObject a, int code)
        => a is LispChar fc ? fc.Value != code : IsTrueCharNeCodeSlow(a, code);
    private static bool IsTrueCharNeCodeSlow(LispObject a, int code)
    {
        a = Primary(a);
        if (a is LispChar c) return c.Value != code;
        throw CharCmpError("CHAR/=", a, LispChar.Make((char)code));
    }
    public static bool IsTrueAlphaCharP(LispObject obj) =>
        Primary(obj) is LispChar c ? char.IsLetter(c.Value) : throw CharPredicateError("ALPHA-CHAR-P", obj);
    public static bool IsTrueUpperCaseP(LispObject obj) =>
        Primary(obj) is LispChar c ? CharCase.IsUpper(c.Value) : throw CharPredicateError("UPPER-CASE-P", obj);
    public static bool IsTrueLowerCaseP(LispObject obj) =>
        Primary(obj) is LispChar c ? CharCase.IsLower(c.Value) : throw CharPredicateError("LOWER-CASE-P", obj);
    public static bool IsTrueAlphanumericp(LispObject obj) =>
        Primary(obj) is LispChar c ? (char.IsLetter(c.Value) || (c.Value >= '0' && c.Value <= '9'))
            : throw CharPredicateError("ALPHANUMERICP", obj);
    private static LispErrorException CharPredicateError(string name, LispObject obj) =>
        new LispErrorException(new LispTypeError(name + ": not a character", Primary(obj)));
    public static LispObject GraphicCharP(LispObject obj) =>
        obj is LispChar c ? (IsGraphicChar(c.Value) ? T.Instance : Nil.Instance)
            : throw new LispErrorException(new LispTypeError("GRAPHIC-CHAR-P: not a character", obj));
    internal static bool IsGraphicChar(char ch) =>
        !char.IsControl(ch) && ch != '\x7F'
        && char.GetUnicodeCategory(ch) != System.Globalization.UnicodeCategory.Format
        && char.GetUnicodeCategory(ch) != System.Globalization.UnicodeCategory.Surrogate
        && char.GetUnicodeCategory(ch) != System.Globalization.UnicodeCategory.PrivateUse
        && char.GetUnicodeCategory(ch) != System.Globalization.UnicodeCategory.OtherNotAssigned;
    public static LispObject BothCaseP(LispObject obj) =>
        obj is LispChar c ? (CharCase.HasCase(c.Value) ? T.Instance : Nil.Instance)
            : throw new LispErrorException(new LispTypeError("BOTH-CASE-P: not a character", obj));
    public static LispObject CharUpcase(LispObject obj) =>
        obj is LispChar c ? LispChar.Make(CharCase.Upcase(c.Value))
            : throw new LispErrorException(new LispTypeError("CHAR-UPCASE: not a character", obj));
    public static LispObject CharDowncase(LispObject obj) =>
        obj is LispChar c ? LispChar.Make(CharCase.Downcase(c.Value))
            : throw new LispErrorException(new LispTypeError("CHAR-DOWNCASE: not a character", obj));

    // Hash table iteration
    public static LispObject Maphash(LispObject fn, LispObject table)
    {
        // A function designator: a function, or a symbol naming one (as MAPCAR and SORT take).
        if (fn is not LispFunction func)
        {
            if (fn is not Symbol)
                throw new LispErrorException(new LispTypeError("MAPHASH: not a function", fn, Startup.Sym("FUNCTION")));
            func = CoerceToFunction(fn);
        }
        if (table is not LispHashTable ht)
            throw new LispErrorException(new LispTypeError("MAPHASH: not a hash table", table, Startup.Sym("HASH-TABLE")));
        ht.ForEachLisp(func);
        return MultipleValues.Alone(Nil.Instance);
    }

    // MAPHASH opened into a loop by the compiler (a literal lambda that leaves
    // the walk with RETURN-FROM or GO): begin, step, read, and end in the
    // cleanup of an UNWIND-PROTECT. The entries are the snapshot MAPHASH walks.
    public static LispObject HashWalkBegin(LispObject table)
    {
        if (table is not LispHashTable ht)
            throw new LispErrorException(new LispTypeError("MAPHASH: not a hash table", table, Startup.Sym("HASH-TABLE")));
        return new HashTableWalk(ht);
    }

    public static LispObject HashWalkNext(LispObject walk)
        => ((HashTableWalk)walk).MoveNext() ? T.Instance : Nil.Instance;

    // The same step, as the bool a branch on it wants (no T / NIL to make and test).
    public static bool IsTrueHashWalkNext(LispObject walk) => ((HashTableWalk)walk).MoveNext();

    public static LispObject HashWalkKey(LispObject walk) => ((HashTableWalk)walk).Key;

    public static LispObject HashWalkValue(LispObject walk) => ((HashTableWalk)walk).Value;

    public static LispObject HashWalkEnd(LispObject walk)
    {
        ((HashTableWalk)walk).End();
        return Nil.Instance;
    }

    // CL spec: type-of returns the most specific type.
    // For integers: return (INTEGER n n) so it's a subtype of all appropriate numeric types.
    // For chars: return STANDARD-CHAR/BASE-CHAR/CHARACTER based on code point.
    private static LispObject IntegerSingletonType(LispObject nObj)
        => new Cons(Startup.Sym("INTEGER"), new Cons(nObj, new Cons(nObj, Nil.Instance)));

    private static bool IsStandardChar(char c)
        => c == '\n' || (c >= ' ' && c <= '~');

    internal const int BaseCharCodeLimit = 128;

    /// <summary>Counts the (MAKE-STRING n :ELEMENT-TYPE 'CHARACTER / 'BASE-CHAR) calls taken by the three-argument
    /// direct entry; a test reads it.</summary>
    [ThreadStatic] public static long MakeStringElementTypeHits;

    private sealed class MakeStringAliasEntry
    {
        internal readonly Symbol Alias; internal readonly int Epoch; internal readonly int Kind;
        internal MakeStringAliasEntry(Symbol alias, int epoch, int kind) { Alias = alias; Epoch = epoch; Kind = kind; }
    }
    private static readonly MakeStringAliasEntry?[] s_makeStringAlias = new MakeStringAliasEntry?[32];

    /// <summary>For a symbol outside COMMON-LISP used as MAKE-STRING's :ELEMENT-TYPE: 1 when it names a type that is
    /// CHARACTER, 2 when it is BASE-CHAR, 0 for anything else (the general path then checks it and signals). Kept per
    /// symbol and DEFTYPE epoch, so a redefined alias is looked at again.</summary>
    internal static int MakeStringAliasKind(Symbol alias)
    {
        int epoch = System.Threading.Volatile.Read(ref TypeExpanderEpoch);
        int slot = System.Runtime.CompilerServices.RuntimeHelpers.GetHashCode(alias) & 31;
        var e = System.Threading.Volatile.Read(ref s_makeStringAlias[slot]);
        if (e != null && ReferenceEquals(e.Alias, alias) && e.Epoch == epoch) return e.Kind;
        int kind = 0;
        try
        {
            if (SubtypepClean(alias, Startup.Sym("CHARACTER")) is not Nil)
                kind = ParseElementTypeName(alias) == "BASE-CHAR" ? 2 : 1;
        }
        catch (LispErrorException) { kind = 0; }
        System.Threading.Volatile.Write(ref s_makeStringAlias[slot], new MakeStringAliasEntry(alias, epoch, kind));
        return kind;
    }

    /// <summary>Base strings made by MakeBaseString in one block (read by a test).</summary>
    [ThreadStatic] public static long BaseStringBulkCopies;

    internal static LispVector MakeBaseString(string chars)
    {
        var v = new LispVector(chars.Length, Nil.Instance, "BASE-CHAR");
        // The characters are checked in one pass and copied as a block; the first one that is not a base character
        // is reported exactly as the character-at-a-time loop below does.
        if (v._numKind == 7 && v._numData is char[] dst && dst.Length == chars.Length)
        {
            int bad = FirstNonBaseChar(chars);
            if (bad < 0)
            {
                chars.CopyTo(0, dst, 0, chars.Length);
                BaseStringBulkCopies++;
                return v;
            }
            CheckBaseChar(chars[bad]);
        }
        for (int i = 0; i < chars.Length; i++)
            v.CharSet(i, CheckBaseChar(chars[i]));
        return v;
    }

    private static int FirstNonBaseChar(string s)
    {
#if NETSTANDARD2_0
        for (int i = 0; i < s.Length; i++) if (s[i] >= BaseCharCodeLimit) return i;
        return -1;
#else
        return s.AsSpan().IndexOfAnyExceptInRange((char)0, (char)(BaseCharCodeLimit - 1));
#endif
    }

    internal static char CheckBaseChar(char c)
    {
        if (c >= BaseCharCodeLimit)
            throw new LispErrorException(new LispTypeError(
                "not a BASE-CHAR", LispChar.Make(c), Startup.Sym("BASE-CHAR")));
        return c;
    }

    /// <summary>A new simple base string with the characters of a list or vector,
    /// or null when SEQ is neither.</summary>
    internal static LispVector? BaseStringFromSequence(LispObject seq)
    {
        static char Elt(LispObject e) => e is LispChar c
            ? CheckBaseChar(c.Value)
            : throw new LispErrorException(new LispTypeError("COERCE: element not a character", e, Startup.Sym("BASE-CHAR")));
        switch (seq)
        {
            case Nil:
                return new LispVector(0, Nil.Instance, "BASE-CHAR");
            case Cons:
            {
                int n = 0;
                for (var p = seq; p is Cons pc; p = pc.Cdr) n++;
                var v = new LispVector(n, Nil.Instance, "BASE-CHAR");
                int i = 0;
                for (var p = seq; p is Cons pc; p = pc.Cdr) v.CharSet(i++, Elt(pc.Car));
                return v;
            }
            case LispString str:
            {
                var v = new LispVector(str.Length, Nil.Instance, "BASE-CHAR");
                for (int i = 0; i < str.Length; i++) v.CharSet(i, CheckBaseChar(str[i]));
                return v;
            }
            case LispVector { Rank: 1 } vec:
            {
                var v = new LispVector(vec.Length, Nil.Instance, "BASE-CHAR");
                for (int i = 0; i < vec.Length; i++) v.CharSet(i, Elt(vec.ElementAt(i)));
                return v;
            }
            default:
                return null;
        }
    }

    public static LispObject TypeOf(LispObject obj)
    {
#if DEBUG
        AssertNotTableTNil(obj);
#endif
        return CanonicalValue(TypeOfCore(obj));
    }

    private static LispObject TypeOfCore(LispObject obj) => obj switch
    {
        Nil => Startup.Sym("NULL"),
        T => Startup.Sym("BOOLEAN"),
        Fixnum f => IntegerSingletonType(f),
        Bignum b => IntegerSingletonType(b),
        Ratio => Startup.Sym("RATIO"),
        SingleFloat => Startup.Sym("SINGLE-FLOAT"),
        DoubleFloat => Startup.Sym("DOUBLE-FLOAT"),
        LispComplex => Startup.Sym("COMPLEX"),
        Cons => Startup.Sym("CONS"),
        Symbol sym2 when sym2.HomePackage?.Name == "KEYWORD" => Startup.Sym("KEYWORD"),
        Symbol => Startup.Sym("SYMBOL"),
        LispString ls => Runtime.List(Startup.Sym("SIMPLE-ARRAY"), Startup.Sym("CHARACTER"), Runtime.List(Fixnum.Make(ls.Length))),
        LispChar c when IsStandardChar(c.Value) => Startup.Sym("STANDARD-CHAR"),
        LispChar c when c.Value < BaseCharCodeLimit => Startup.Sym("BASE-CHAR"),
        LispChar => Startup.Sym("EXTENDED-CHAR"),
        MethodCombinationObject => Startup.Sym("METHOD-COMBINATION"),
        EqlSpecializer => Startup.Sym("EQL-SPECIALIZER"),
        LispRestart => Startup.Sym("RESTART"),
        GenericFunction gf when gf.StoredClass != null => gf.StoredClass.Name,
        GenericFunction => Startup.Sym("STANDARD-GENERIC-FUNCTION"),
        LispFunction => Startup.Sym("COMPILED-FUNCTION"),
        // The vector types carry the length, as SBCL's do: (SIMPLE-VECTOR 3) is
        // the more specific answer, and code compares TYPE-OF against it.
        LispVector v when v.IsBitVector && v.IsSimple && v.Rank == 1 => Runtime.List(Startup.Sym("SIMPLE-BIT-VECTOR"), Fixnum.Make(v.Dimensions[0])),
        LispVector v when v.IsBitVector && v.Rank == 1 => Runtime.List(Startup.Sym("BIT-VECTOR"), Fixnum.Make(v.Dimensions[0])),
        LispVector v when v.IsBaseCharVector && v.Rank == 1 => Runtime.List(Startup.Sym(v.IsSimple ? "SIMPLE-BASE-STRING" : "BASE-STRING"), Fixnum.Make(v.Dimensions[0])),
        LispVector v when v.ElementTypeName == "CHARACTER" && v.IsSimple && v.Rank == 1 => Runtime.List(Startup.Sym("SIMPLE-ARRAY"), Startup.Sym("CHARACTER"), Runtime.List(Fixnum.Make(v.Dimensions[0]))),
        LispVector v when v.ElementTypeName == "CHARACTER" && v.Rank == 1 => Runtime.List(Startup.Sym("VECTOR"), Startup.Sym("CHARACTER"), Fixnum.Make(v.Dimensions[0])),
        LispVector v when v.IsCharVector && v.ElementTypeName == "NIL" => VectorTypeOf(v),
        LispVector v when !v.IsCharVector && !v.IsBitVector && v.IsSimple && v.ElementTypeName == "T" && v.Rank == 1 => Runtime.List(Startup.Sym("SIMPLE-VECTOR"), Fixnum.Make(v.Dimensions[0])),
        LispVector v when v.Rank == 1 && v.IsSimple => VectorTypeOf(v), // (SIMPLE-ARRAY et (n))
        LispVector v when v.Rank == 1 && !v.IsCharVector && !v.IsBitVector && v.ElementTypeName == "T" => Runtime.List(Startup.Sym("VECTOR"), T.Instance, Fixnum.Make(v.Dimensions[0])),
        LispVector v when v.Rank == 1 => Runtime.List(Startup.Sym("VECTOR"), ElemTypeSpecifier(v.ElementTypeName), Fixnum.Make(v.Dimensions[0])),
        LispVector v => VectorTypeOf(v),
        LispReadtable => Startup.Sym("READTABLE"),
        LispRandomState => Startup.Sym("RANDOM-STATE"),
        LispSimdPack sp => Startup.SymInPkg(SimdInfo.Name(sp.Kind), "DOTCL-SIMD"),
        LispWeakPointer => Startup.Sym("WEAK-POINTER"),
        LispPprintDispatchTable => Startup.Sym("PPRINT-DISPATCH-TABLE"),
        LispMethod lmeta when lmeta.MetaClass != null => lmeta.MetaClass.Name,
        LispMethod => Startup.Sym("STANDARD-METHOD"),
        LispHashTable => Startup.Sym("HASH-TABLE"),
        Package => Startup.Sym("PACKAGE"),
        LispStream s2 when s2.StreamTypeName != null => Startup.Sym(s2.StreamTypeName),
        LispStream => Startup.Sym("STREAM"),
        LispInstanceCondition lic => TypeOf(lic.Instance),
        LispCondition cond => Startup.Sym(cond.ConditionTypeName),
        LispLogicalPathname => Startup.Sym("LOGICAL-PATHNAME"),
        LispPathname => Startup.Sym("PATHNAME"),
        LispStruct s => s.TypeName,
        LispInstance inst => !inst.Class.NameCleared && inst.Class.Name is Symbol name && Runtime.FindClassOrNil(name) is LispClass foundClass && ReferenceEquals(foundClass, inst.Class) ? name : (LispObject)inst.Class,
        // A class metaobject's type is its metaclass -- STANDARD-CLASS for an
        // ordinary class, BUILT-IN-CLASS for INTEGER, whatever :metaclass said
        // otherwise. CLASS-OF already works that out, so ask it. Falling through
        // to T was not false, merely the least useful true answer, and it made
        // TYPE-OF disagree with CLASS-OF about the same object. An anonymous
        // metaclass has no name to give back, so the metaclass itself stands in,
        // the way the LispInstance branch above does.
        LispClass cls => Runtime.ClassOf(cls) is LispClass meta
            ? (!meta.NameCleared && meta.Name is Symbol metaName ? metaName : (LispObject)meta)
            : T.Instance,
        // A slot-definition metaobject: its class is STANDARD-DIRECT- or
        // STANDARD-EFFECTIVE-SLOT-DEFINITION, or whatever DIRECT-/EFFECTIVE-
        // SLOT-DEFINITION-CLASS returned. Same shape as the class branch above.
        SlotDefinition => Runtime.ClassOf(obj) is LispClass sdc
            ? (!sdc.NameCleared && sdc.Name is Symbol sdcName ? sdcName : (LispObject)sdc)
            : T.Instance,
        LispDotNetObject dn => Runtime.EnsureDotNetTypeClass(dn.Type).Name,
        _ => T.Instance
    };

    // Convert a stored ElementTypeName string to a proper Lisp element-type specifier
    private static LispObject ElemTypeSpecifier(string elemTypeName)
    {
        if (elemTypeName.StartsWith("UNSIGNED-BYTE-", StringComparison.Ordinal) &&
            long.TryParse(elemTypeName.Substring(14), System.Globalization.NumberStyles.Integer, System.Globalization.CultureInfo.InvariantCulture, out long ubits))
            return new Cons(Startup.Sym("UNSIGNED-BYTE"), new Cons(Fixnum.Make(ubits), Nil.Instance));
        if (elemTypeName.StartsWith("SIGNED-BYTE-", StringComparison.Ordinal) &&
            long.TryParse(elemTypeName.Substring(12), System.Globalization.NumberStyles.Integer, System.Globalization.CultureInfo.InvariantCulture, out long sbits))
            return new Cons(Startup.Sym("SIGNED-BYTE"), new Cons(Fixnum.Make(sbits), Nil.Instance));
        // Same answer ARRAY-ELEMENT-TYPE gives for a complex element type.
        if (elemTypeName == "COMPLEX" || elemTypeName.StartsWith("COMPLEX-", StringComparison.Ordinal))
            return Runtime.ElementTypeNameToType(elemTypeName);
        return Startup.SymValue(elemTypeName);
    }

    // Returns compound type specifier (SIMPLE-ARRAY elem dims) for multi-dim/0-dim arrays
    private static LispObject VectorTypeOf(LispVector v)
    {
        bool isSimple = v.IsSimple;
        string elemTypeName = v.IsBaseCharVector ? "BASE-CHAR"
            : (v.IsCharVector && v.ElementTypeName != "NIL") ? "CHARACTER" : v.IsBitVector ? "BIT" : (v.ElementTypeName ?? "T");
        var head = isSimple ? Startup.Sym("SIMPLE-ARRAY") : Startup.Sym("ARRAY");
        var elem = ElemTypeSpecifier(elemTypeName);
        LispObject dimList;
        if (v.Rank == 0)
        {
            dimList = Nil.Instance; // NIL = () = rank-0
        }
        else
        {
            var dims = v.Dimensions;
            LispObject cur = Nil.Instance;
            for (int i = dims.Length - 1; i >= 0; i--)
                cur = new Cons(new Fixnum(dims[i]), cur);
            dimList = cur;
        }
        return new Cons(head, new Cons(elem, new Cons(dimList, Nil.Instance)));
    }

    // --- List operations ---

    // Same treatment as CDR below, which it did not have: the error message was
    // built in the method body, which makes the method too large for the JIT to
    // inline and so put a real call on the fast path of the most-used accessor
    // in the language.
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static LispObject Car(LispObject obj)
    {
        if (obj is Cons c) return c.Car;
        // Identity, not a type test: NIL is a singleton, and `is Nil` costs a
        // CastHelpers.IsInstanceOfClass call on this (very hot) path.
        if (ReferenceEquals(obj, Nil.Instance)) return Nil.Instance;
        throw new LispErrorException(new LispTypeError(CarTypeErrorMessage(obj), obj, Startup.Sym("LIST")));
    }

    /// <summary>Built outside CAR so the inlined fast path stays small.</summary>
    private static string CarTypeErrorMessage(LispObject obj)
    {
        // TYPE-OF, not the .NET class name: the reader of this message writes
        // Lisp, and "Fixnum" / "LispString" name nothing they can look up.
        //
        // The value and its type, and nothing else. This report used to append
        // eight .NET frames ("at: .toplevel -> CilAssembler.AssembleAndRun ->
        // ..."), added while bringing up the SBCL cross-compile and never taken
        // out: it named runtime internals rather than the caller, cost a stack
        // capture on every occurrence, and rode along in every princ of the
        // condition. A Lisp-level backtrace is what answers "where", and the
        // debugger already offers one.
        return $"CAR: not a list: {ConsTypeErrorDetail(obj)}";
    }

    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static LispObject Cdr(LispObject obj)
    {
        if (obj is Cons c) return c.Cdr;
        if (ReferenceEquals(obj, Nil.Instance)) return Nil.Instance;
        throw new LispErrorException(new LispTypeError(CdrTypeErrorMessage(obj), obj, Startup.Sym("LIST")));
    }

    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static bool IsTrueEndp(LispObject obj)
    {
        if (obj is Cons) return false;
        if (ReferenceEquals(obj, Nil.Instance)) return true;
        // Only a throw, so that past a false answer OBJ is known to be a cons
        // and the CAR / CDR that follow need no type test of their own.
        throw EndpTypeError(obj);
    }

    private static LispErrorException EndpTypeError(LispObject obj)
        => TypedEntryTypeError(obj, Startup.Sym("LIST"));

    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static LispObject Endp(LispObject obj) => IsTrueEndp(obj) ? T.Instance : Nil.Instance;

    /// <summary>Built outside CDR so the inlined fast path stays small.</summary>
    private static string CdrTypeErrorMessage(LispObject obj)
    {
        return $"CDR: not a list: {ConsTypeErrorDetail(obj)}";
    }

    /// <summary>The offending value, cut off before a huge object turns the
    /// report into a dump. Printed READABLY so "ab" and AB stay distinct; the
    /// type is not spelled out because TYPE-OF answers things like (INTEGER 7 7)
    /// and the condition carries the datum for anyone who wants more.</summary>
    private static string ConsTypeErrorDetail(LispObject? obj)
    {
        if (obj == null) return "null";
        var objStr = obj.ToString() ?? "null";
        return objStr.Length > 80 ? objStr[..80] + "..." : objStr;
    }

    public static LispObject MakeCons(LispObject car, LispObject cdr) => new Cons(car, cdr);

    public static void CheckUnaryArity(string name, LispObject[] args)
    {
        if (args.Length != 1)
        {
            throw new LispErrorException(new LispProgramError($"{name}: wrong number of arguments: {args.Length} (expected 1)"));
        }
    }

    public static void CheckBinaryArity(string name, LispObject[] args)
    {
        if (args.Length != 2)
            throw new LispErrorException(new LispProgramError($"{name}: wrong number of arguments: {args.Length} (expected 2)"));
    }

    /// <summary>Signal a PROGRAM-ERROR with the given message (callable from CIL).</summary>
    public static LispObject ProgramError(string message)
    {
        throw new LispErrorException(new LispProgramError(message));
    }

    public static void CheckArityExact(string name, LispObject[] args, int n)
    {
        if (args.Length != n)
        {
            // Debug: log details for the "3 expected 5" pattern
            throw new LispErrorException(new LispProgramError($"{name}: wrong number of arguments: {args.Length} (expected {n})"));
        }
    }

    /// <summary>Signal the PROGRAM-ERROR for a call with NARGS arguments to a
    /// function that takes MIN to MAX (MAX &lt; 0: no upper bound).</summary>
    public static void ThrowArgCount(string name, int nargs, int min, int max)
    {
        string expected = max < 0 ? $"at least {min}" : min == max ? $"{min}" : $"{min}-{max}";
        string what = nargs < min ? "too few" : "too many";
        if (string.IsNullOrEmpty(name)) name = "lambda";
        throw new LispErrorException(new LispProgramError($"{name}: {what} arguments: {nargs} (expected {expected})"));
    }

    public static void CheckArgCount(string name, LispObject[] args, int min, int max)
    {
        if (args.Length < min || (max >= 0 && args.Length > max))
            ThrowArgCount(name, args.Length, min, max);
    }

    public static void CheckArityMin(string name, LispObject[] args, int min)
    {
        if (args.Length < min)
            throw new LispErrorException(new LispProgramError($"{(string.IsNullOrEmpty(name) ? "lambda" : name)}: too few arguments: {args.Length} (expected at least {min})"));
    }

    public static void CheckArityMax(string name, LispObject[] args, int max)
    {
        if (args.Length > max)
            throw new LispErrorException(new LispProgramError($"{(string.IsNullOrEmpty(name) ? "lambda" : name)}: too many arguments: {args.Length} (expected at most {max})"));
    }

    public static void CheckKeywordArgs(string name, LispObject[] args, int keyStart, string[] validKeys, bool allowOtherKeys)
    {
        if (string.IsNullOrEmpty(name)) name = "lambda";
        if (!allowOtherKeys) { CheckNoUnknownKeys2(name, args, keyStart, validKeys, null); return; }
        if (args.Length > keyStart && (args.Length - keyStart) % 2 != 0)
            throw new LispErrorException(new LispProgramError($"{name}: odd number of keyword arguments"));
    }

    public static void CheckNoUnknownKeys(string name, LispObject[] args, int keyStart, string[] validKeys)
    {
        CheckNoUnknownKeys2(name, args, keyStart, validKeys, null);
    }

    public static void CheckNoUnknownKeys2(string name, LispObject[] args, int keyStart, string[] validKeys, string[]? validKeyPackages)
    {
        if (string.IsNullOrEmpty(name)) name = "lambda";
        // If fewer args than keyStart, no keyword args were passed: nothing to check
        if (args.Length <= keyStart) return;
        // Check for odd number of keyword arguments
        if ((args.Length - keyStart) % 2 != 0)
            throw new LispErrorException(new LispProgramError($"{name}: odd number of keyword arguments"));
        // No valid-key table: the lambda list has &ALLOW-OTHER-KEYS, so only the odd count is checked.
        if (validKeys == null) return;
        // First-wins: find the first :allow-other-keys occurrence to determine if unknown keys are suppressed
        bool allowOtherKeys = false;
        for (int i = keyStart; i + 1 < args.Length; i += 2)
        {
            if (args[i] is Symbol sym2 &&
                string.Equals(sym2.Name, "ALLOW-OTHER-KEYS", StringComparison.OrdinalIgnoreCase))
            {
                allowOtherKeys = args[i + 1] != Nil.Instance;
                break; // first wins
            }
        }
        if (allowOtherKeys) return;
        // Check each keyword argument
        for (int i = keyStart; i < args.Length; i += 2)
        {
            // The usual case: a keyword whose (interned) name is one of the function's
            // keys. No package constraint applies without VALIDKEYPACKAGES.
            if (validKeyPackages == null && args[i] is Symbol fast && ReferenceEquals(fast.HomePackage, Startup.KeywordPkg))
            {
                var fname = fast.Name;
                int jf = 0;
                for (; jf < validKeys.Length; jf++)
                    if (ReferenceEquals(fname, validKeys[jf])) break;
                if (jf < validKeys.Length) continue;
            }
            string? kname = null;
            string? kpkg = null;
            if (args[i] is Symbol sym)
            {
                kname = sym.Name;
                kpkg = sym.HomePackage?.Name;
            }
            else if (args[i] is LispString ls)
                kname = ls.Value;
            if (kname == null)
                throw new LispErrorException(new LispProgramError($"{name}: keyword argument must be a symbol, got {args[i]}"));
            // :allow-other-keys is always valid
            if (string.Equals(kname, "ALLOW-OTHER-KEYS", StringComparison.OrdinalIgnoreCase))
                continue;
            bool found = false;
            for (int j = 0; j < validKeys.Length; j++)
            {
                if (string.Equals(kname, validKeys[j], StringComparison.Ordinal))
                {
                    // If package info available, check package too
                    if (validKeyPackages != null && validKeyPackages[j] != null)
                    {
                        string expectedPkg = validKeyPackages[j];
                        if (expectedPkg == "" ? kpkg == null : string.Equals(kpkg, expectedPkg, StringComparison.Ordinal))
                        { found = true; break; }
                    }
                    else
                    {
                        // No package constraint: match by name only (legacy behavior for normal &key)
                        if (kpkg == "KEYWORD") { found = true; break; }
                    }
                }
            }
            if (!found)
                throw new LispErrorException(new LispProgramError($"{name}: unrecognized keyword argument :{kname}"));
        }
    }

    public static LispObject List(params LispObject[] args)
    {
        LispObject result = Nil.Instance;
        for (int i = args.Length - 1; i >= 0; i--)
            result = new Cons(args[i], result);
        return result;
    }

    public static LispObject ListStar(params LispObject[] args)
    {
        if (args.Length == 0) throw new ArgumentException("LIST* requires at least one argument");
        if (args.Length == 1) return args[0];
        LispObject result = args[^1];
        for (int i = args.Length - 2; i >= 0; i--)
            result = new Cons(args[i], result);
        return result;
    }

    /// <summary>
    /// APPEND of two lists: copy A's spine, share B as the tail.
    /// Iterative on purpose. Recursing once per element used one stack frame per
    /// cons, so appending a few million elements exhausted the stack: and a .NET
    /// StackOverflowException cannot be caught, so the whole process died with no
    /// Lisp-level error. The compiler builds instruction lists with APPEND, so a
    /// large enough (but legal) source form took the compiler down with it.
    /// </summary>
    public static LispObject Append(LispObject a, LispObject b)
    {
        if (a is Nil) return b;
        if (a is not Cons ca) throw new LispErrorException(new LispTypeError("APPEND: not a list", a));
        // Counted separately under DOTCL_ALLOC_PROF: APPEND copies its first
        // argument, so "how much of the cons traffic is copying" is the question
        // that tells a quadratic list build from an inherent one.
        Diagnostics.AllocCounter.Inc("Cons/append-copy");
        var head = new Cons(ca.Car, Nil.Instance);
        var tail = head;
        var cur = ca.Cdr;
        while (true)
        {
            if (cur is Nil) { tail.Cdr = b; return head; }
            // A dotted first argument is an error, and it is the offending tail
            // (not the whole list) that the recursive version reported.
            if (cur is not Cons c)
                throw new LispErrorException(new LispTypeError("APPEND: not a list", cur));
            Diagnostics.AllocCounter.Inc("Cons/append-copy");
            var node = new Cons(c.Car, Nil.Instance);
            tail.Cdr = node;
            tail = node;
            cur = c.Cdr;
        }
    }

    public static int ListLength(LispObject obj)
    {
        int len = 0;
        while (obj is Cons c) { len++; obj = c.Cdr; }
        return len;
    }

    /// <summary>The length of OBJ as a raw int64, for code that wants a count: the same answers and errors as
    /// Length, without building the Fixnum to be unboxed again.</summary>
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static long LengthL(LispObject obj)
        => obj is LispString s ? s.Length : LengthLSlow(obj);
    private static long LengthLSlow(LispObject obj) => ((Fixnum)Length(obj)).Value;

    public static LispObject Length(LispObject obj)
    {
        if (obj is Nil) return Fixnum.Make(0);
        if (obj is Cons)
        {
            int len = 0;
            var cur = obj;
            // Brent's cycle test: the marker jumps ahead at powers of two, so a circular list
            // is found within a few turns of the loop and a proper one pays one compare per cell.
            var marker = cur; int next = 1, sinceMarker = 0;
            while (cur is Cons c)
            {
                len++; cur = c.Cdr;
                if (ReferenceEquals(cur, marker))
                    throw new LispErrorException(new LispTypeError("LENGTH: not a proper sequence (circular list)", obj, Startup.Sym("LIST")));
                if (++sinceMarker == next) { marker = cur; next <<= 1; sinceMarker = 0; }
            }
            if (cur is not Nil)
                throw new LispErrorException(new LispTypeError("LENGTH: not a proper sequence", cur, Startup.Sym("LIST")));
            return Fixnum.Make(len);
        }
        if (obj is LispString s) return Fixnum.Make(s.Length);
        if (obj is LispVector v)
        {
            if (v.Rank != 1) throw new LispErrorException(new LispTypeError("LENGTH: not a sequence", obj, Startup.Sym("SEQUENCE")));
            return Fixnum.Make(v.Length);
        }
        // A .NET array or collection is counted where it is, not copied into a vector first (a 55 MB byte[] was
        // 2.9 GB of boxes for one LENGTH).
        if (DotNetSequenceLength(obj) is int dlen) return Fixnum.Make(dlen);
        if (TryDotNetSequence(obj, out var dsnap)) return Fixnum.Make(dsnap.Length);
        throw new LispErrorException(new LispTypeError("LENGTH: not a sequence", obj));
    }

    // --- Symbol operations ---

    // NIL and T are not Symbols in this object model, so they need their own
    // shared name strings (see Symbol.NameString for why sharing is correct).
    private static readonly LispString NilNameString = new LispString("NIL");
    private static readonly LispString TNameString = new LispString("T");

    public static LispObject SymbolName(LispObject obj)
    {
        obj = Primary(obj);
        if (obj is Symbol sym) return sym.NameString;
        if (obj is Nil) return NilNameString;
        if (obj is T) return TNameString;
        throw new LispErrorException(new LispTypeError(
            $"SYMBOL-NAME: {obj} is not of type SYMBOL", obj, Startup.Sym("SYMBOL")));
    }

    public static LispObject SymbolPackage(LispObject obj)
    {
        obj = Primary(obj);
        if (obj is Symbol sym) return sym.HomePackage ?? (LispObject)Nil.Instance;
        if (obj is Nil) return Startup.CL;
        if (obj is T) return Startup.CL;
        throw new LispErrorException(new LispTypeError(
            $"SYMBOL-PACKAGE: {obj} is not of type SYMBOL", obj, Startup.Sym("SYMBOL")));
    }

    public static LispObject SetSymbolValue(LispObject sym, LispObject value)
    {
        var s = GetSymbol(sym, "SET");
        if (s.IsConstant || s.HomePackage?.Name == "KEYWORD") throw ConstantAssignmentError(s, "SET");
        if (s.DeclaredType != null) CheckDeclaredSpecialValue(s, value);
        DynamicBindings.Set(s, value);
        return value;
    }

    /// <summary>SET without the check of a proclaimed type (regression tests that need a wrongly typed value).</summary>
    public static LispObject SetSymbolValueUnchecked(LispObject sym, LispObject value)
    {
        var s = GetSymbol(sym, "SET");
        if (s.IsConstant || s.HomePackage?.Name == "KEYWORD") throw ConstantAssignmentError(s, "SET");
        DynamicBindings.Set(s, value);
        return value;
    }

    /// <summary>The value S is given must be of the type proclaimed for it (a TYPE-ERROR otherwise). A type the
    /// type system cannot decide (not defined yet) is not a reason to fail.</summary>
    internal static void CheckDeclaredSpecialValue(Symbol s, LispObject value)
    {
        var ty = s.DeclaredType;
        if (ty == null || ReferenceEquals(value, DynamicBindings.Unbound)) return;
        // A (FUNCTION ...) type in a proclaimed type tests as FUNCTION only (as SBCL does);
        // TYPEP refuses the compound, and its error is signalled where it is made, so a
        // handler around the DEFVAR / DEFPARAMETER would see it.
        if (MentionsFunctionType(ty))
        {
            ty = ReduceFunctionTypes(ty);
            if (ty == null) return;
        }
        bool ok;
        try { ok = Typep(value, ty) is not Nil; }
        catch (LispErrorException) { ok = true; }
        if (!ok)
            throw new LispErrorException(new LispTypeError(
                $"The value {FormatObject(value, true)} is not of the type {FormatObject(ty, true)} proclaimed for {FormatObject(s, true)}", value, ty));
    }

    // The DEFTYPE steps of TY, so a type that expands to a function type is seen as one.
    private static LispObject ExpandDeftypes(LispObject ty)
    {
        for (int i = 0; i < 64; i++)
        {
            var next = TypeExpandStep(ty, out bool expanded);
            if (!expanded) return ty;
            ty = next;
        }
        return ty;
    }

    private static bool MentionsFunctionType(LispObject ty)
    {
        ty = ExpandDeftypes(ty);
        if (ty is not Cons { Car: Symbol head } c) return false;
        switch (head.Name)
        {
            case "FUNCTION": return c.Cdr is not Nil;
            case "VALUES": return true;
            case "OR": case "AND": case "NOT":
                for (var p = c.Cdr; p is Cons pc; p = pc.Cdr)
                    if (MentionsFunctionType(pc.Car)) return true;
                return false;
            default: return false;
        }
    }

    // The type with each (FUNCTION ...) read as FUNCTION; null when nothing can be tested
    // (VALUES, or a function type under NOT).
    private static LispObject? ReduceFunctionTypes(LispObject ty)
    {
        if (!MentionsFunctionType(ty)) return ty;
        ty = ExpandDeftypes(ty);
        var c = (Cons)ty;
        var head = (Symbol)c.Car;
        switch (head.Name)
        {
            case "FUNCTION": return Startup.Sym("FUNCTION");
            case "NOT": case "VALUES": return null;
            default:
                var items = new List<LispObject>();
                for (var p = c.Cdr; p is Cons pc; p = pc.Cdr)
                {
                    var r = ReduceFunctionTypes(pc.Car);
                    if (r == null) return null;
                    items.Add(r);
                }
                LispObject res = Nil.Instance;
                for (int i = items.Count - 1; i >= 0; i--) res = new Cons(items[i], res);
                return new Cons(head, res);
        }
    }

    /// <summary>The initial value of DEFVAR / DEFPARAMETER: checked against a proclaimed type, then set.</summary>
    public static LispObject DefvarSet(Symbol s, LispObject value)
    {
        if (s.DeclaredType != null) CheckDeclaredSpecialValue(s, value);
        return DynamicBindings.Set(s, value);
    }

    public static LispObject Boundp(LispObject obj)
    {
        var sym = GetSymbol(obj, "BOUNDP");
        return DynamicBindings.TryGet(sym, out _) ? (LispObject)T.Instance : Nil.Instance;
    }

    public static LispObject SymbolValue(LispObject obj)
    {
        var sym = GetSymbol(obj, "SYMBOL-VALUE");
        if (DynamicBindings.TryGet(sym, out var val))
            return val;
        return Runtime.UnboundVariableError(sym);
    }

    public static LispObject Getenv(LispObject name)
    {
        var s = AsStringDesignator(name, "GETENV");
        var val = NativeEnv.Get(s);
        return val != null ? new LispString(val) : Nil.Instance;
    }

    // --- Property list operations ---

    internal static Symbol GetSymbol(LispObject obj, string fn)
    {
        if (obj is Symbol sym) return sym;
        if (obj is Nil) return Startup.NIL_SYM;
        if (obj is T) return Startup.T_SYM;
        throw new LispErrorException(new LispTypeError($"{fn}: not a symbol", obj));
    }

    public static LispObject GetProp(LispObject symbol, LispObject indicator, LispObject defaultValue)
    {
        var sym = GetSymbol(symbol, "GET");
        var plist = sym.Plist;
        while (plist is Cons c)
        {
            if (IsTrueEq(c.Car, indicator))
            {
                if (c.Cdr is Cons valCons) return MultipleValues.Primary(valCons.Car);
                return MultipleValues.Primary(defaultValue);
            }
            plist = c.Cdr is Cons rest ? rest.Cdr : Nil.Instance;
        }
        return MultipleValues.Primary(defaultValue);
    }

    public static LispObject PutProp(LispObject symbol, LispObject indicator, LispObject value)
    {
        var sym = GetSymbol(symbol, "SETF GET");
        var plist = sym.Plist;
        var current = plist;
        while (current is Cons c)
        {
            if (IsTrueEq(c.Car, indicator))
            {
                if (c.Cdr is Cons valCons) { valCons.Car = value; return value; }
            }
            current = c.Cdr is Cons rest ? rest.Cdr : Nil.Instance;
        }
        // Not found: prepend indicator + value
        sym.Plist = new Cons(indicator, new Cons(value, sym.Plist));
        return value;
    }

    public static LispObject Remprop(LispObject symbol, LispObject indicator)
    {
        var sym = GetSymbol(symbol, "REMPROP");
        var plist = sym.Plist;
        if (plist is Nil) return Nil.Instance;
        // Check first pair
        if (plist is Cons first && IsTrueEq(first.Car, indicator))
        {
            sym.Plist = first.Cdr is Cons rest ? rest.Cdr : Nil.Instance;
            return DotCL.T.Instance;
        }
        // Check rest
        var prev = plist;
        while (prev is Cons pc && pc.Cdr is Cons valCons && valCons.Cdr is Cons next)
        {
            if (IsTrueEq(next.Car, indicator))
            {
                valCons.Cdr = next.Cdr is Cons nv ? nv.Cdr : Nil.Instance;
                return DotCL.T.Instance;
            }
            prev = next;
        }
        return Nil.Instance;
    }

    public static LispObject CopySymbol(LispObject obj) => CopySymbolFull(obj, Nil.Instance);
    public static LispObject CopySymbolFull(LispObject obj, LispObject copyProperties)
    {
        var sym = GetSymbol(obj, "COPY-SYMBOL");
        var newSym = new Symbol(sym.Name);
        if (IsTruthy(copyProperties))
        {
            if (sym.IsBound) newSym.Value = sym.Value;
            if (sym.Function != null) newSym.Function = sym.Function;
            if (sym.SetfFunction != null) newSym.SetfFunction = sym.SetfFunction;
            newSym.Plist = CopyList(sym.Plist);
        }
        return newSym;
    }

    // --- String operations ---

    // Parse :start/:end/:allow-other-keys for string case functions; validate keyword args.
    // Returns (obj, start, end). Throws program-error on bad args.
    private static (LispObject obj, int start, int end) ParseStringCaseArgs(LispObject[] args, string fname)
    {
        if (args.Length == 0)
            throw new LispErrorException(new LispProgramError($"{fname}: wrong number of arguments: 0"));
        var obj = args[0];
        int strLen = ToStringSpan(obj, fname).Length;
        int start = 0, end = strLen;
        if ((args.Length - 1) % 2 != 0)
            throw new LispErrorException(new LispProgramError($"{fname}: odd number of keyword arguments"));
        bool? allowOtherKeys = null;
        bool hasUnknown = false;
        bool startSeen = false, endSeen = false;
        for (int i = 1; i < args.Length; i += 2)
        {
            if (args[i] is not Symbol kwSym)
                throw new LispErrorException(new LispProgramError($"{fname}: not a keyword: {args[i]}"));
            var kwName = kwSym.Name;
            var val = args[i + 1];
            switch (kwName)
            {
                case "START":
                    if (!startSeen)
                    {
                        start = val is Fixnum fs ? Runtime.ClampIndex(fs.Value) : val is Nil ? 0 : throw new LispErrorException(new LispTypeError($"{fname}: :start must be an integer", val, Startup.Sym("UNSIGNED-BYTE")));
                        startSeen = true;
                    }
                    break;
                case "END":
                    if (!endSeen)
                    {
                        end = val is Fixnum fe ? Runtime.ClampIndex(fe.Value) : val is Nil ? strLen : throw new LispErrorException(new LispTypeError($"{fname}: :end must be an integer or nil", val, List(Startup.Sym("OR"), Startup.Sym("NULL"), Startup.Sym("UNSIGNED-BYTE"))));
                        endSeen = true;
                    }
                    break;
                case "ALLOW-OTHER-KEYS":
                    if (allowOtherKeys == null) allowOtherKeys = IsTruthy(val);
                    break;
                default:
                    hasUnknown = true;
                    break;
            }
        }
        if (hasUnknown && allowOtherKeys != true)
            throw new LispErrorException(new LispProgramError($"{fname}: unknown keyword argument"));
        CheckBoundingIndices(start, end, strLen, fname);
        return (obj, start, end);
    }

    private static bool ApplyCaseBound(LispObject key, LispObject val, int len,
                                       ref bool seenStart, ref bool seenEnd,
                                       ref int start, ref int end)
    {
        if (key is not Symbol kw) return false;
        string name = kw.Name;
        if (name != "START" && name != "END") return false;
        int value;
        if (val is Nil) value = name == "START" ? 0 : len;
        else if (val is Fixnum f) value = Runtime.ClampIndex(f.Value);
        else return false;
        if (name == "START") { if (!seenStart) { start = value; seenStart = true; } }
        else { if (!seenEnd) { end = value; seenEnd = true; } }
        return true;
    }

    private static bool TryCaseBounds(LispObject k1, LispObject v1, LispObject? k2, LispObject? v2,
                                      int len, out int start, out int end)
    {
        start = 0;
        end = len;
        bool seenStart = false, seenEnd = false;
        if (!ApplyCaseBound(k1, v1, len, ref seenStart, ref seenEnd, ref start, ref end))
            return false;
        if (k2 is not null && !ApplyCaseBound(k2, v2!, len, ref seenStart, ref seenEnd, ref start, ref end))
            return false;
        return start >= 0 && start <= len && end >= 0 && end <= len && start <= end;
    }

    private static char[] CopyStringChars(LispObject obj, string fname)
    {
        if (obj is LispString s) return s.Chars.ToArray();
        if (obj is LispVector v && v.IsCharVector) return v.CharSpan.ToArray();
        return ToStringDesignator(obj, fname).ToCharArray();
    }

    private static LispObject UpcaseChars(char[] chars, int start, int end)
    {
#if !NETSTANDARD2_0
        var range = chars.AsSpan(start, end - start);
        if (System.Text.Ascii.IsValid(range))
        {
            System.Text.Ascii.ToUpperInPlace(range, out _);
            return new LispString(chars);
        }
#endif
        for (int i = start; i < end; i++)
        {
            char c = chars[i];
            chars[i] = c >= 'a' && c <= 'z' ? (char)(c - 32) : c < 128 ? c : CharCase.Upcase(c);
        }
        return new LispString(chars);
    }

    private static LispObject DowncaseChars(char[] chars, int start, int end)
    {
#if !NETSTANDARD2_0
        var range = chars.AsSpan(start, end - start);
        if (System.Text.Ascii.IsValid(range))
        {
            System.Text.Ascii.ToLowerInPlace(range, out _);
            return new LispString(chars);
        }
#endif
        for (int i = start; i < end; i++)
        {
            char c = chars[i];
            chars[i] = c >= 'A' && c <= 'Z' ? (char)(c + 32) : c < 128 ? c : CharCase.Downcase(c);
        }
        return new LispString(chars);
    }

    private static LispObject CapitalizeChars(char[] chars, int start, int end)
    {
        bool wordBoundary = true;
        for (int i = start; i < end; i++)
        {
            char c = chars[i];
            if (char.IsLetter(c))
            {
                chars[i] = wordBoundary ? CharCase.Upcase(c) : CharCase.Downcase(c);
                wordBoundary = false;
            }
            else if (char.IsDigit(c)) wordBoundary = false;
            else wordBoundary = true;
        }
        return new LispString(chars);
    }

    public static LispObject StringUpcase(LispObject[] args)
    {
        var (obj, start, end) = ParseStringCaseArgs(args, "STRING-UPCASE");
        return UpcaseChars(CopyStringChars(obj, "STRING-UPCASE"), start, end);
    }

    // One-argument entries: the dominant call shape, without the args array.
    public static LispObject StringUpcase1(LispObject obj)
    {
        var src = ToStringSpan(obj, "STRING-UPCASE");
        return UpcaseChars(src.ToArray(), 0, src.Length);
    }

    public static LispObject StringUpcase3(LispObject obj, LispObject k, LispObject v)
    {
        int len = ToStringSpan(obj, "STRING-UPCASE").Length;
        return TryCaseBounds(k, v, null, null, len, out var start, out var end)
            ? UpcaseChars(CopyStringChars(obj, "STRING-UPCASE"), start, end)
            : StringUpcase(new[] { obj, k, v });
    }

    public static LispObject StringUpcase5(LispObject obj, LispObject k1, LispObject v1,
                                           LispObject k2, LispObject v2)
    {
        int len = ToStringSpan(obj, "STRING-UPCASE").Length;
        return TryCaseBounds(k1, v1, k2, v2, len, out var start, out var end)
            ? UpcaseChars(CopyStringChars(obj, "STRING-UPCASE"), start, end)
            : StringUpcase(new[] { obj, k1, v1, k2, v2 });
    }

    public static LispObject StringDowncase1(LispObject obj)
    {
        var src = ToStringSpan(obj, "STRING-DOWNCASE");
        return DowncaseChars(src.ToArray(), 0, src.Length);
    }

    public static LispObject StringDowncase(LispObject[] args)
    {
        var (obj, start, end) = ParseStringCaseArgs(args, "STRING-DOWNCASE");
        return DowncaseChars(CopyStringChars(obj, "STRING-DOWNCASE"), start, end);
    }

    public static LispObject StringDowncase3(LispObject obj, LispObject k, LispObject v)
    {
        int len = ToStringSpan(obj, "STRING-DOWNCASE").Length;
        return TryCaseBounds(k, v, null, null, len, out var start, out var end)
            ? DowncaseChars(CopyStringChars(obj, "STRING-DOWNCASE"), start, end)
            : StringDowncase(new[] { obj, k, v });
    }

    public static LispObject StringDowncase5(LispObject obj, LispObject k1, LispObject v1,
                                             LispObject k2, LispObject v2)
    {
        int len = ToStringSpan(obj, "STRING-DOWNCASE").Length;
        return TryCaseBounds(k1, v1, k2, v2, len, out var start, out var end)
            ? DowncaseChars(CopyStringChars(obj, "STRING-DOWNCASE"), start, end)
            : StringDowncase(new[] { obj, k1, v1, k2, v2 });
    }

    public static LispObject StringCapitalize(LispObject[] args)
    {
        var (obj, start, end) = ParseStringCaseArgs(args, "STRING-CAPITALIZE");
        return CapitalizeChars(CopyStringChars(obj, "STRING-CAPITALIZE"), start, end);
    }

    public static LispObject StringCapitalize1(LispObject obj)
    {
        var src = ToStringSpan(obj, "STRING-CAPITALIZE");
        return CapitalizeChars(src.ToArray(), 0, src.Length);
    }

    public static LispObject StringCapitalize3(LispObject obj, LispObject k, LispObject v)
    {
        int len = ToStringSpan(obj, "STRING-CAPITALIZE").Length;
        return TryCaseBounds(k, v, null, null, len, out var start, out var end)
            ? CapitalizeChars(CopyStringChars(obj, "STRING-CAPITALIZE"), start, end)
            : StringCapitalize(new[] { obj, k, v });
    }

    public static LispObject StringCapitalize5(LispObject obj, LispObject k1, LispObject v1,
                                               LispObject k2, LispObject v2)
    {
        int len = ToStringSpan(obj, "STRING-CAPITALIZE").Length;
        return TryCaseBounds(k1, v1, k2, v2, len, out var start, out var end)
            ? CapitalizeChars(CopyStringChars(obj, "STRING-CAPITALIZE"), start, end)
            : StringCapitalize(new[] { obj, k1, v1, k2, v2 });
    }

    // Destructive in-place string case functions (NSTRING-*)
    private static (int start, int end) ParseStartEnd(LispObject[] args, int strLen)
    {
        int start = 0, end = strLen;
        for (int i = 1; i < args.Length - 1; i += 2)
        {
            if (args[i] is Symbol kw)
            {
                switch (kw.Name)
                {
                    case "START": if (args[i+1] is Fixnum fs) start = Runtime.ClampIndex(fs.Value); break;
                    case "END": if (args[i+1] is Fixnum fe) end = Runtime.ClampIndex(fe.Value); break;
                }
            }
        }
        return (start, end);
    }

    private static LispObject NStringUpcaseRange(LispObject obj, int start, int end)
    {
        if (obj is LispString str) { str.ToUpperInPlace(start, end); return str; }
        if (obj is LispVector vec && vec.IsCharVector) { vec.ToUpperInPlace(start, end); return vec; }
        throw new LispErrorException(new LispTypeError("NSTRING-UPCASE: not a string", obj));
    }

    public static LispObject NStringUpcase(LispObject[] args)
    {
        var (obj, start, end) = ParseStringCaseArgs(args, "NSTRING-UPCASE");
        return NStringUpcaseRange(obj, start, end);
    }

    public static LispObject NStringUpcase1(LispObject obj)
        => NStringUpcaseRange(obj, 0, ToStringSpan(obj, "NSTRING-UPCASE").Length);

    public static LispObject NStringUpcase3(LispObject obj, LispObject k, LispObject v)
    {
        int len = ToStringSpan(obj, "NSTRING-UPCASE").Length;
        return TryCaseBounds(k, v, null, null, len, out var start, out var end)
            ? NStringUpcaseRange(obj, start, end)
            : NStringUpcase(new[] { obj, k, v });
    }

    public static LispObject NStringUpcase5(LispObject obj, LispObject k1, LispObject v1,
                                            LispObject k2, LispObject v2)
    {
        int len = ToStringSpan(obj, "NSTRING-UPCASE").Length;
        return TryCaseBounds(k1, v1, k2, v2, len, out var start, out var end)
            ? NStringUpcaseRange(obj, start, end)
            : NStringUpcase(new[] { obj, k1, v1, k2, v2 });
    }

    private static LispObject NStringDowncaseRange(LispObject obj, int start, int end)
    {
        if (obj is LispString str) { str.ToLowerInPlace(start, end); return str; }
        if (obj is LispVector vec && vec.IsCharVector) { vec.ToLowerInPlace(start, end); return vec; }
        throw new LispErrorException(new LispTypeError("NSTRING-DOWNCASE: not a string", obj));
    }

    public static LispObject NStringDowncase(LispObject[] args)
    {
        var (obj, start, end) = ParseStringCaseArgs(args, "NSTRING-DOWNCASE");
        return NStringDowncaseRange(obj, start, end);
    }

    public static LispObject NStringDowncase1(LispObject obj)
        => NStringDowncaseRange(obj, 0, ToStringSpan(obj, "NSTRING-DOWNCASE").Length);

    public static LispObject NStringDowncase3(LispObject obj, LispObject k, LispObject v)
    {
        int len = ToStringSpan(obj, "NSTRING-DOWNCASE").Length;
        return TryCaseBounds(k, v, null, null, len, out var start, out var end)
            ? NStringDowncaseRange(obj, start, end)
            : NStringDowncase(new[] { obj, k, v });
    }

    public static LispObject NStringDowncase5(LispObject obj, LispObject k1, LispObject v1,
                                              LispObject k2, LispObject v2)
    {
        int len = ToStringSpan(obj, "NSTRING-DOWNCASE").Length;
        return TryCaseBounds(k1, v1, k2, v2, len, out var start, out var end)
            ? NStringDowncaseRange(obj, start, end)
            : NStringDowncase(new[] { obj, k1, v1, k2, v2 });
    }

    private static LispObject NStringCapitalizeRange(LispObject obj, int start, int end)
    {
        if (obj is LispString str) { str.ToCapitalizeInPlace(start, end); return str; }
        if (obj is LispVector vec && vec.IsCharVector) { vec.ToCapitalizeInPlace(start, end); return vec; }
        throw new LispErrorException(new LispTypeError("NSTRING-CAPITALIZE: not a string", obj));
    }

    public static LispObject NStringCapitalize(LispObject[] args)
    {
        var (obj, start, end) = ParseStringCaseArgs(args, "NSTRING-CAPITALIZE");
        return NStringCapitalizeRange(obj, start, end);
    }

    public static LispObject NStringCapitalize1(LispObject obj)
        => NStringCapitalizeRange(obj, 0, ToStringSpan(obj, "NSTRING-CAPITALIZE").Length);

    public static LispObject NStringCapitalize3(LispObject obj, LispObject k, LispObject v)
    {
        int len = ToStringSpan(obj, "NSTRING-CAPITALIZE").Length;
        return TryCaseBounds(k, v, null, null, len, out var start, out var end)
            ? NStringCapitalizeRange(obj, start, end)
            : NStringCapitalize(new[] { obj, k, v });
    }

    public static LispObject NStringCapitalize5(LispObject obj, LispObject k1, LispObject v1,
                                                LispObject k2, LispObject v2)
    {
        int len = ToStringSpan(obj, "NSTRING-CAPITALIZE").Length;
        return TryCaseBounds(k1, v1, k2, v2, len, out var start, out var end)
            ? NStringCapitalizeRange(obj, start, end)
            : NStringCapitalize(new[] { obj, k1, v1, k2, v2 });
    }

    private static string ToStringDesignator(LispObject obj, string fname)
    {
        if (obj is LispString s) return s.Value;
        if (obj is LispVector v && v.IsCharVector) return v.ToCharString();
        if (obj is Symbol sym) return sym.Name;
        if (obj is Nil) return "NIL";   // NIL is a symbol with name "NIL"
        if (obj is T) return "T";       // T is a symbol with name "T"
        if (obj is LispChar c) return c.Value.ToString();
        throw new LispErrorException(new LispTypeError($"{fname}: not a string designator", obj));
    }

    // The comparison entries take the characters, not a System.String: a
    // char[]-backed LispString (one that has been written to, or passed to a
    // function that materialized it) builds a fresh string on every VALUE read,
    // so going through the designator made each STRING= allocate.
    private static ReadOnlySpan<char> ToStringSpan(LispObject obj, string fname)
    {
        if (obj is LispString s) return s.Chars;
        if (obj is LispVector v && v.IsCharVector) return v.CharSpan;
        if (obj is Symbol sym) return sym.Name.AsSpan();
        return ToStringDesignator(obj, fname).AsSpan();
    }

    public static LispObject StringTrim(LispObject charBag, LispObject obj)
        => TrimString(charBag, obj, true, true, "STRING-TRIM");

    public static LispObject StringLeftTrim(LispObject charBag, LispObject obj)
        => TrimString(charBag, obj, true, false, "STRING-LEFT-TRIM");

    public static LispObject StringRightTrim(LispObject charBag, LispObject obj)
        => TrimString(charBag, obj, false, true, "STRING-RIGHT-TRIM");

    private static LispObject TrimString(LispObject charBag, LispObject obj,
                                         bool left, bool right, string fname)
    {
        CheckTrimBag(charBag, fname);
        var chars = ToStringSpan(obj, fname);
        int start = 0, end = chars.Length;
        if (charBag is LispString bagStr)
        {
            // The usual bag: a string, scanned as one span.
            var bag = bagStr.Chars;
            if (left)
                while (start < end && bag.IndexOf(chars[start]) >= 0) start++;
            if (right)
                while (end > start && bag.IndexOf(chars[end - 1]) >= 0) end--;
        }
        else
        {
            if (left)
                while (start < end && TrimBagContains(charBag, chars[start])) start++;
            if (right)
                while (end > start && TrimBagContains(charBag, chars[end - 1])) end--;
        }
        if (start == 0 && end == chars.Length) return TrimStringResult(obj, chars);
        return new LispString(chars.Slice(start, end - start).ToString());
    }

    // Validated once so a malformed bag signals even when trimming stops early.
    private static void CheckTrimBag(LispObject charBag, string fname)
    {
        if (charBag is LispString) return;
        if (charBag is LispVector vec)
        {
            for (int i = 0; i < vec.Length; i++)
                if (vec[i] is not LispChar)
                    throw new LispErrorException(new LispTypeError(
                        $"{fname}: the character bag holds a non-character", vec[i],
                        Startup.Sym("CHARACTER")));
            return;
        }
        if (charBag is not (Cons or Nil))
            throw new LispErrorException(new LispTypeError(
                $"{fname}: the character bag is not a sequence", charBag,
                Startup.Sym("SEQUENCE")));
        var cur = charBag;
        while (cur is Cons cc)
        {
            if (cc.Car is not LispChar)
                throw new LispErrorException(new LispTypeError(
                    $"{fname}: the character bag holds a non-character", cc.Car,
                    Startup.Sym("CHARACTER")));
            cur = cc.Cdr;
        }
        if (cur is not Nil)
            throw new LispErrorException(new LispTypeError(
                $"{fname}: the character bag is a dotted list", charBag,
                Startup.Sym("LIST")));
    }

    private static bool TrimBagContains(LispObject charBag, char c)
    {
        if (charBag is LispString s) return s.Chars.IndexOf(c) >= 0;
        if (charBag is LispVector vec)
        {
            for (int i = 0; i < vec.Length; i++)
                if (vec[i] is LispChar lc && lc.Value == c) return true;
            return false;
        }
        var cur = charBag;
        while (cur is Cons cc)
        {
            if (cc.Car is LispChar lc && lc.Value == c) return true;
            cur = cc.Cdr;
        }
        return false;
    }

    // Nothing was trimmed, so the argument itself (or the symbol's name) is the
    // answer, as SBCL does for a simple string.
    private static LispObject TrimStringResult(LispObject obj, ReadOnlySpan<char> chars)
    {
        if (obj is LispString) return obj;
        if (obj is Symbol sym) return sym.NameString;
        if (obj is Nil) return NilNameString;
        if (obj is T) return TNameString;
        if (obj is LispVector v && v.IsCharVector && v.Rank == 1) return obj;
        return new LispString(chars.ToString());
    }

    public static LispObject MakeString(LispObject size, LispObject initChar)
        => MakeStringImpl(size, initChar, false);

    /// <summary>MAKE-STRING whose result is char[]-backed from the start: for a string the code is about
    /// to fill, where a string-backed LispString would copy itself into a char[] at the first store and
    /// keep the typed stores (the hoisted buffer) away until then. The compiler asks for it only for a
    /// LET-bound string it has seen stored into.</summary>
    public static LispObject MakeStringChars(LispObject size, LispObject initChar)
        => MakeStringImpl(size, initChar, true);

    private static LispObject MakeStringImpl(LispObject size, LispObject initChar, bool charBacked)
    {
        // CLHS: SIZE is a non-negative integer and :INITIAL-ELEMENT a character.
        if (IsTooLargeSize(size)) throw SizeTooLarge("MAKE-STRING: size", size);
        if (size is not Fixnum { Value: >= 0 and <= int.MaxValue } f)
            throw new LispErrorException(new LispTypeError("MAKE-STRING: the size is not a non-negative integer",
                size, Startup.Sym("UNSIGNED-BYTE")));
        if (initChar is not (Nil or LispChar))
            throw new LispErrorException(new LispTypeError("MAKE-STRING: :INITIAL-ELEMENT is not a character",
                initChar, Startup.Sym("CHARACTER")));
        int len = (int)f.Value;
        char ch = initChar is LispChar c ? c.Value : '\0';
        if (charBacked)
        {
            var chars = new char[len];
            if (ch != (char)0) for (int i = 0; i < chars.Length; i++) chars[i] = ch;
            return new LispString(chars);
        }
        return new LispString(new string(ch, len));
    }

    /// <summary>Convert a Lisp list to a C# List&lt;LispObject&gt;.</summary>
    public static System.Collections.Generic.List<LispObject> ToList(LispObject obj)
    {
        var result = new System.Collections.Generic.List<LispObject>();
        while (obj is Cons c) { result.Add(c.Car); obj = c.Cdr; }
        return result;
    }

    private struct FillKwArgs
    {
        public int Start;
        public int End;
        public bool StartSet, EndSet, Unknown;
        public bool? AllowOtherKeys;
    }

    private static void ApplyFillKw(ref FillKwArgs kw, LispObject key, LispObject val)
    {
        if (key is not Symbol s)
            throw new LispErrorException(new LispProgramError($"FILL: keyword argument must be a symbol, got {key}"));
        switch (s.Name)
        {
            case "START":
                if (!kw.StartSet)
                {
                    if (val is not Fixnum sf)
                        throw new LispErrorException(new LispTypeError("FILL: :START must be a non-negative integer", val, Startup.Sym("UNSIGNED-BYTE")));
                    kw.Start = Runtime.ClampIndex(sf.Value);
                    if (kw.Start < 0)
                        throw new LispErrorException(new LispTypeError("FILL: :START must be a non-negative integer", val, Startup.Sym("UNSIGNED-BYTE")));
                    kw.StartSet = true;
                }
                break;
            case "END":
                if (!kw.EndSet)
                {
                    if (val is Nil) { }
                    else if (val is Fixnum ef)
                    {
                        kw.End = Runtime.ClampIndex(ef.Value);
                        if (kw.End < 0)
                            throw new LispErrorException(new LispTypeError("FILL: :END must be a non-negative integer or NIL", val, List(Startup.Sym("OR"), Startup.Sym("NULL"), Startup.Sym("UNSIGNED-BYTE"))));
                    }
                    else
                        throw new LispErrorException(new LispTypeError("FILL: :END must be a non-negative integer or NIL", val, List(Startup.Sym("OR"), Startup.Sym("NULL"), Startup.Sym("UNSIGNED-BYTE"))));
                    kw.EndSet = true;
                }
                break;
            case "ALLOW-OTHER-KEYS":
                kw.AllowOtherKeys ??= IsTruthy(val);
                break;
            default: kw.Unknown = true; break;
        }
    }

    private static LispObject FillWith(LispObject seq, LispObject item, in FillKwArgs kw)
    {
        if (kw.Unknown && kw.AllowOtherKeys != true)
            throw new LispErrorException(new LispProgramError("FILL: unknown keyword argument"));
        return FillCore(seq, item, kw.Start, kw.End);
    }

    public static LispObject Fill(LispObject[] args)
    {
        // (fill sequence item &key start end)
        if (args.Length < 2)
            throw new LispErrorException(new LispProgramError("FILL: too few arguments"));
        if ((args.Length - 2) % 2 != 0)
            throw new LispErrorException(new LispProgramError("FILL: odd number of keyword arguments"));
        var kw = new FillKwArgs { End = -1 };
        for (int i = 2; i < args.Length - 1; i += 2)
            ApplyFillKw(ref kw, args[i], args[i + 1]);
        return FillWith(args[0], args[1], kw);
    }

    /// <summary>(FILL seq item) as a direct entry: no argument array.</summary>
    public static LispObject Fill2(LispObject seq, LispObject item) =>
        FillCore(seq, item, 0, -1);

    public static LispObject Fill4(LispObject seq, LispObject item, LispObject k1, LispObject v1)
    {
        var kw = new FillKwArgs { End = -1 };
        ApplyFillKw(ref kw, k1, v1);
        return FillWith(seq, item, kw);
    }

    public static LispObject Fill6(LispObject seq, LispObject item,
                                   LispObject k1, LispObject v1, LispObject k2, LispObject v2)
    {
        var kw = new FillKwArgs { End = -1 };
        ApplyFillKw(ref kw, k1, v1);
        ApplyFillKw(ref kw, k2, v2);
        return FillWith(seq, item, kw);
    }

    [ThreadStatic] public static long SeqFillBlockHits;

    private static LispObject FillCore(LispObject seq, LispObject item, int start, int end)
    {
        if (seq is LispString ls)
        {
            int e = end >= 0 ? end : ls.Length;
            CheckBoundingIndices(start, e, ls.Length, "FILL");
            char ch = item is LispChar lc ? lc.Value : throw new LispErrorException(new LispTypeError("FILL: not a character", item));
            Compat.Fill(ls.RawChars, ch, start, e - start);
            return seq;
        }
        if (seq is LispVector v)
        {
            if (v.Rank != 1)
                throw new LispErrorException(new LispTypeError("FILL: not a sequence", seq, Startup.Sym("SEQUENCE")));
            int e = end >= 0 ? end : v.Length;
            CheckBoundingIndices(start, e, v.Length, "FILL");
            if (v.TryFillObjects(start, e, item)) return seq;
            if (v.TryFillNumeric(start, e, item)) { SeqFillBlockHits++; return seq; }
            if (v.TryFillBits(start, e, item)) { SeqFillBlockHits++; return seq; }
            for (int i = start; i < e; i++) v[i] = item;
            return seq;
        }
        if (seq is Cons || seq is Nil)
        {
            int listLen = Length(seq) is Fixnum fll ? (int)fll.Value : 0;
            int e = end >= 0 ? end : listLen;
            CheckBoundingIndices(start, e, listLen, "FILL");
            LispObject cur = seq;
            for (int i = 0; i < start && cur is Cons c1; i++) cur = c1.Cdr;
            for (int i = start; i < e && cur is Cons c2; i++) { c2.Car = item; cur = c2.Cdr; }
            return seq;
        }
        throw new LispErrorException(new LispTypeError("FILL: not a sequence", seq));
    }

    public static LispObject Replace(LispObject[] args)
    {
        // (replace target source &key start1 end1 start2 end2)
        var target = args[0];
        var source = args[1];
        int keyCount = args.Length - 2;
        // Validate keyword args: odd count, non-symbol key, unknown key, :allow-other-keys nil
        if (keyCount % 2 != 0)
            throw new LispErrorException(new LispProgramError("REPLACE: odd number of keyword arguments"));
        bool allowOtherKeys = false;
        // First pass: check :allow-other-keys
        for (int i = 2; i < args.Length - 1; i += 2)
        {
            if (args[i] is not Symbol kw2)
                throw new LispErrorException(new LispProgramError($"REPLACE: keyword argument must be a symbol, got {args[i]}"));
            if (kw2.Name == "ALLOW-OTHER-KEYS" && args[i + 1] != Nil.Instance)
                allowOtherKeys = true;
        }
        int start1 = 0, start2 = 0;
        int end1 = -1, end2 = -1;
        bool s1Set = false, s2Set = false, e1Set = false, e2Set = false;
        // Use first-wins for duplicate keyword args
        for (int i = 2; i < args.Length - 1; i += 2)
        {
            if (args[i] is not Symbol kw)
                throw new LispErrorException(new LispProgramError($"REPLACE: keyword argument must be a symbol, got {args[i]}"));
            switch (kw.Name)
            {
                case "START1": if (!s1Set) { start1 = Runtime.ClampIndex(((Fixnum)args[i + 1]).Value); s1Set = true; } break;
                case "END1": if (!e1Set) { end1 = Runtime.SeqEndArg(args[i + 1], "REPLACE") ?? -1; e1Set = true; } break;
                case "START2": if (!s2Set) { start2 = Runtime.ClampIndex(((Fixnum)args[i + 1]).Value); s2Set = true; } break;
                case "END2": if (!e2Set) { end2 = Runtime.SeqEndArg(args[i + 1], "REPLACE") ?? -1; e2Set = true; } break;
                case "ALLOW-OTHER-KEYS": break; // handled
                default:
                    if (!allowOtherKeys)
                        throw new LispErrorException(new LispProgramError($"REPLACE: unknown keyword argument :{kw.Name}"));
                    break;
            }
        }
        return ReplaceCore(target, source, start1, end1, start2, end2);
    }

    /// <summary>(REPLACE target source :START1 s1 :END1 e1 :START2 s2 :END2 e2)
    /// with the keywords resolved by the compiler: each start is the value given
    /// or 0, each end the value given or NIL. The generic entry takes the
    /// arguments as an array and reads the keywords out of it on every call.</summary>
    public static LispObject ReplaceKeys(LispObject target, LispObject source,
        LispObject start1, LispObject end1, LispObject start2, LispObject end2)
    {
        return ReplaceCore(target, source,
            ReplaceIndexArg(start1), end1 is Nil ? -1 : ReplaceIndexArg(end1),
            ReplaceIndexArg(start2), end2 is Nil ? -1 : ReplaceIndexArg(end2));
    }

    /// <summary>(REPLACE target source :START1 s1 :START2 s2) with the starts already raw
    /// int64 (no :END): strings and vectors that own their storage copy in one block; anything else,
    /// and any start outside its sequence, takes the general path, which reports it.</summary>
    public static LispObject ReplaceStartsL(LispObject target, LispObject source, long start1, long start2)
    {
        if (CharSeq(target, true, out int clen1, out var cts, out var ctv)
            && CharSeq(source, false, out int clen2, out var css, out var csv))
        {
            if ((ulong)start1 <= (ulong)clen1 && (ulong)start2 <= (ulong)clen2)
            {
                int cn = Math.Min(clen1 - (int)start1, clen2 - (int)start2);
                if (cn > 0)
                {
                    ReadOnlySpan<char> src = css != null ? css.Chars : NumStorage.ArrayCast<char>(csv!._numData).AsSpan(0, clen2);
                    Span<char> dst = cts != null ? cts.RawChars : NumStorage.ArrayCast<char>(ctv!._numData).AsSpan(0, clen1);
                    src.Slice((int)start2, cn).CopyTo(dst.Slice((int)start1, cn));
                }
                return target;
            }
        }
        else if (target is LispVector tv && source is LispVector sv)
        {
            int len1 = ReplaceSeqLength(tv), len2 = ReplaceSeqLength(sv);
            if ((ulong)start1 <= (ulong)len1 && (ulong)start2 <= (ulong)len2)
            {
                int n = Math.Min(len1 - (int)start1, len2 - (int)start2);
                if (n <= 0 || ReplaceVectorStorage(tv, (int)start1, sv, (int)start2, n))
                    return target;
            }
        }
        return ReplaceKeys(target, source, Fixnum.Make(start1), Nil.Instance, Fixnum.Make(start2), Nil.Instance);
    }

    /// <summary>(REPLACE target source :START1 s1 :END1 e1 :START2 s2 :END2 e2) with every bound already
    /// raw int64; an absent end is long.MinValue. Strings and vectors that own their storage copy in one
    /// block; anything else, and any bound outside its sequence, takes the general path, which reports it.</summary>
    public static LispObject ReplaceBoundsL(LispObject target, LispObject source,
        long start1, long end1, long start2, long end2)
    {
        if (end1 == long.MinValue && end2 == long.MinValue)
            return ReplaceStartsL(target, source, start1, start2);
        if (CharSeq(target, true, out int clen1, out var cts, out var ctv)
            && CharSeq(source, false, out int clen2, out var css, out var csv))
        {
            long ce1 = end1 == long.MinValue ? clen1 : end1, ce2 = end2 == long.MinValue ? clen2 : end2;
            if ((ulong)start1 <= (ulong)ce1 && (ulong)ce1 <= (ulong)clen1
                && (ulong)start2 <= (ulong)ce2 && (ulong)ce2 <= (ulong)clen2)
            {
                int cn = (int)Math.Min(ce1 - start1, ce2 - start2);
                if (cn > 0)
                {
                    ReadOnlySpan<char> src = css != null ? css.Chars : NumStorage.ArrayCast<char>(csv!._numData).AsSpan(0, clen2);
                    Span<char> dst = cts != null ? cts.RawChars : NumStorage.ArrayCast<char>(ctv!._numData).AsSpan(0, clen1);
                    src.Slice((int)start2, cn).CopyTo(dst.Slice((int)start1, cn));
                }
                return target;
            }
        }
        else if (target is LispVector tv && source is LispVector sv)
        {
            int len1 = ReplaceSeqLength(tv), len2 = ReplaceSeqLength(sv);
            long e1 = end1 == long.MinValue ? len1 : end1, e2 = end2 == long.MinValue ? len2 : end2;
            if ((ulong)start1 <= (ulong)e1 && (ulong)e1 <= (ulong)len1
                && (ulong)start2 <= (ulong)e2 && (ulong)e2 <= (ulong)len2)
            {
                int n = (int)Math.Min(e1 - start1, e2 - start2);
                if (n <= 0 || ReplaceVectorStorage(tv, (int)start1, sv, (int)start2, n))
                    return target;
            }
        }
        return ReplaceKeys(target, source, Fixnum.Make(start1),
            end1 == long.MinValue ? Nil.Instance : Fixnum.Make(end1), Fixnum.Make(start2),
            end2 == long.MinValue ? Nil.Instance : Fixnum.Make(end2));
    }

    /// <summary>O as a sequence of characters whose storage is a char buffer: a string, or a plain
    /// one-dimensional vector of CHARACTER (a base-char vector only as the source: a store into it
    /// would have to check each character).</summary>
    private static bool CharSeq(LispObject o, bool forStore, out int len, out LispString? str, out LispVector? vec)
    {
        str = null; vec = null; len = 0;
        if (o is LispString s) { str = s; len = s.Length; return true; }
        if (o is LispVector v && v._numKind == 7 && v._displacedTo == null && v._dimensions == null
            && v._bitData == null && (!forStore || !v.IsBaseCharVector))
        { vec = v; len = ReplaceSeqLength(v); return true; }
        return false;
    }

    private static int ReplaceIndexArg(LispObject o)
    {
        if (o is Fixnum f && f.Value >= 0 && f.Value <= int.MaxValue) return (int)f.Value;
        throw new LispErrorException(new LispTypeError(
            "REPLACE: a bounding index must be a non-negative integer", o,
            new Cons(Startup.Sym("INTEGER"),
                new Cons(Fixnum.Make(0), new Cons(Startup.Sym("*"), Nil.Instance)))));
    }

    private static LispObject ReplaceCore(LispObject target, LispObject source,
        int start1, int end1, int start2, int end2)
    {
        if (target is LispVector tv0 && tv0.Rank != 1)
            throw new LispErrorException(new LispTypeError("REPLACE: not a sequence", target, Startup.Sym("SEQUENCE")));
        source = AsSequenceArg(source);
        int len1 = ReplaceSeqLength(target);
        int len2 = ReplaceSeqLength(source);
        int e1 = end1 >= 0 ? end1 : len1;
        int e2 = end2 >= 0 ? end2 : len2;
        CheckBoundingIndices(start1, e1, len1, "REPLACE");
        CheckBoundingIndices(start2, e2, len2, "REPLACE");
        int copyLen = Math.Min(e1 - start1, e2 - start2);
        if (copyLen <= 0) return target;
        // Fast path: string-to-string copy using direct char access
        if (target is LispString ts && source is LispString ss)
        {
            // Destination first: RAWCHARS is the write accessor and materializes.
            // The source only needs reading, so it keeps whatever backing it had --
            // reaching for RAWCHARS there would make every later comparison on the
            // source string allocate a fresh System.String.
            var dest = ts.RawChars.AsSpan(start1, copyLen);
            ss.Chars.Slice(start2, copyLen).CopyTo(dest);
            return target;
        }
        if (target is LispVector tv && source is LispVector sv
            && ReplaceVectorStorage(tv, start1, sv, start2, copyLen))
            return target;
        // The same offset copies every element onto itself; nothing to move.
        if (ReferenceEquals(target, source) && start1 == start2) return target;
        // The same sequence on both sides with the destination to the right: copy backwards, the
        // move that never reads an element already overwritten. A list is indexed from its head
        // there (it has no cheap way back); this overlapping shift of one list is rare, and
        // buffering the region would allocate it.
        if (ReferenceEquals(target, source) && start1 > start2)
        {
            for (int i = copyLen - 1; i >= 0; i--)
            {
                var elem = ReplaceSeqGet(source, start2 + i);
                ReplaceSeqSet(target, start1 + i, elem);
            }
            return target;
        }
        // Otherwise copy forwards. A list is walked once from where the copy starts (a cursor),
        // not from its head for every element, so a copy between a list and a vector is linear.
        LispObject? sCur = source is Cons ? ListTail(source, start2) : null;
        LispObject? tCur = target is Cons ? ListTail(target, start1) : null;
        for (int i = 0; i < copyLen; i++)
        {
            LispObject elem;
            if (sCur is Cons sc) { elem = sc.Car; sCur = sc.Cdr; }
            else elem = ReplaceSeqGet(source, start2 + i);
            if (tCur is Cons tc) { tc.Car = elem; tCur = tc.Cdr; }
            else ReplaceSeqSet(target, start1 + i, elem);
        }
        return target;
    }

    private static LispObject ListTail(LispObject list, int n)
    {
        LispObject cur = list;
        for (int j = 0; j < n && cur is Cons c; j++) cur = c.Cdr;
        return cur;
    }

    [ThreadStatic] public static long SeqBitCopyHits;

    /// <summary>Counts block copies made for a vector displaced to one that keeps its elements in an
    /// object array (REPLACE, SUBSEQ, COPY-SEQ, CONCATENATE): a test reads it to see the block path ran.</summary>
    [ThreadStatic] public static long SeqBlockCopyHits;

    /// <summary>REPLACE between two one-dimensional vectors that own storage of
    /// the same shape and the same element type: copy the storage itself. The
    /// element-by-element path boxed every element of a numeric vector only to
    /// unbox it again on the store (an (UNSIGNED-BYTE 32) value past the small
    /// integer cache is an allocation each). The element types being the same,
    /// every source element is already a valid target element, so there is
    /// nothing to check. Array.Copy has memmove semantics, which is what REPLACE
    /// asks of overlapping regions of one vector. False when the shapes differ;
    /// the caller then copies element by element.</summary>
    private static bool ReplaceVectorStorage(LispVector tv, int start1, LispVector sv, int start2, int count)
    {
        if (tv._bitData != null && sv._bitData != null && tv._displacedTo == null && sv._displacedTo == null
            && tv._dimensions == null && sv._dimensions == null)
        {
            LispVector.BitCopyRange(sv._bitData, start2, tv._bitData, start1, count);
            SeqBitCopyHits++;
            return true;
        }
        if (tv._displacedTo != null || sv._displacedTo != null)
        {
            // Displaced to a vector that keeps its elements in one object array (lparallel hands every
            // worker such parts): copy between the underlying arrays, the offsets added up.
            var troot = tv; var sroot = sv;
            long toff = start1, soff = start2;
            while (troot._displacedTo != null) { toff += troot.DisplacedOffset; troot = troot._displacedTo; }
            while (sroot._displacedTo != null) { soff += sroot.DisplacedOffset; sroot = sroot._displacedTo; }
            if (troot.IsPlainObjectVector && sroot.IsPlainObjectVector
                && tv._dimensions == null && sv._dimensions == null
                && SameElementTypeName(tv.ElementTypeName, sv.ElementTypeName)
                && toff >= 0 && soff >= 0
                && toff + count <= troot._elements!.Length && soff + count <= sroot._elements!.Length)
            {
                Array.Copy(sroot._elements, (int)soff, troot._elements, (int)toff, count);
                SeqBlockCopyHits++;
                return true;
            }
            return false;
        }
        if (tv._dimensions != null || sv._dimensions != null
            || tv._bitData != null || sv._bitData != null
            || !SameElementTypeName(tv.ElementTypeName, sv.ElementTypeName))
            return false;
        if (tv._numData != null || sv._numData != null)
        {
            if (tv._numData == null || sv._numData == null || tv._numKind != sv._numKind
                || tv._numData.GetType() != sv._numData.GetType())
                return false;
            Array.Copy(sv._numData, start2, tv._numData, start1, count);
            return true;
        }
        if (tv._elements == null || sv._elements == null) return false;
        Array.Copy(sv._elements, start2, tv._elements, start1, count);
        return true;
    }

    private static int ReplaceSeqLength(LispObject seq, string fnName = "REPLACE") => seq switch
    {
        Nil => 0,
        Cons => CheckedListLength(seq, fnName),
        LispString s => s.Length,
        LispVector v => v.Length,
        _ => throw new LispErrorException(new LispTypeError($"{fnName}: not a sequence", seq))
    };

    private static LispObject ReplaceSeqGet(LispObject seq, int i)
    {
        if (seq is LispString s) return LispChar.Make(s[i]);
        if (seq is LispVector v) return v.ElementAt(i);
        // list
        LispObject cur = seq;
        for (int j = 0; j < i; j++)
            cur = cur is Cons c ? c.Cdr : Nil.Instance;
        return cur is Cons cc ? cc.Car : Nil.Instance;
    }

    private static void ReplaceSeqSet(LispObject seq, int i, LispObject value)
    {
        if (seq is LispString s)
        {
            if (value is not LispChar ch)
                throw new LispErrorException(new LispTypeError("REPLACE: cannot store a non-character in a string", value, Startup.Sym("CHARACTER")));
            s[i] = ch.Value;
            return;
        }
        if (seq is LispVector v) { v.SetElement(i, value); return; }
        // list
        LispObject cur = seq;
        for (int j = 0; j < i; j++)
            cur = cur is Cons c ? c.Cdr : Nil.Instance;
        if (cur is Cons cc) cc.Car = value;
    }

    public static LispObject CheckSimpleBitArray(LispObject array)
    {
        CheckBitArray("(SETF SBIT)", array, true);
        return array;
    }

    public static LispObject SetChar(LispObject str, LispObject index, LispObject ch)
    {
        if (index is Fixnum idx && ch is LispChar c)
        {
            if (str is LispString s && (ulong)idx.Value < (ulong)s.Length) { s[(int)idx.Value] = c.Value; return ch; }
            if (str is LispVector v && v.IsCharVector && (ulong)idx.Value < (ulong)v.Length) { v.SetElement((int)idx.Value, c); return ch; }
        }
        throw new LispErrorException(new LispTypeError("(SETF CHAR): invalid arguments", str));
    }

    /// <summary>(SETF (CHAR STR IDX) (CODE-CHAR CODE)) with IDX and CODE as raw integers.
    /// A code outside 0..#xFFFF (no character to store) and an index or string the
    /// quick path does not take are decided by SetChar and CodeChar as before.</summary>
    public static LispObject SetCharCode(LispObject str, long idx, long code)
    {
        if (str is LispString s && (ulong)idx < (ulong)s.Length && (ulong)code <= char.MaxValue)
        {
            s[(int)idx] = (char)code;
            return LispChar.Make((char)code);
        }
        return SetChar(str, Fixnum.Make(idx), CodeChar(Fixnum.Make(code)));
    }

    /// <summary>(SETF (ELT SEQ INDEX) VALUE) with INDEX as a raw integer: a character into a string, or any value into a
    /// one-dimensional vector, at an in-range index, is stored directly; everything else, and every error, is SETF ELT's.</summary>
    public static LispObject SetEltL(LispObject seq, long index, LispObject value)
    {
        if (seq is LispString s)
        {
            if (value is LispChar c && (ulong)index < (ulong)s.Length) { s[(int)index] = c.Value; return value; }
        }
        else if (seq is LispVector { Rank: 1 } v && (ulong)index < (ulong)v.Length) { v[(int)index] = value; return value; }
        else if (seq is Cons && index >= 0)
        {
            var cur = seq;
            for (long j = 0; j < index && cur is Cons cc; j++) cur = cc.Cdr;
            if (cur is Cons cn) { cn.Car = value; return value; }
        }
        return SetElt(seq, Fixnum.Make(index), value);
    }

    public static LispObject SetElt(LispObject seq, LispObject index, LispObject value)
    {
        if (index is not Fixnum fi)
            throw new LispErrorException(new LispTypeError("(SETF ELT): index must be integer", index));
        long idxL = fi.Value;
        if (idxL < 0)
            throw new LispErrorException(new LispTypeError($"(SETF ELT): index {idxL} is negative", index, Startup.Sym("UNSIGNED-BYTE")));
        if (idxL > int.MaxValue)
            throw new LispErrorException(new LispTypeError($"(SETF ELT): index {idxL} is out of bounds", index));
        int idx = (int)idxL;
        if (seq is LispVector v)
        {
            if (idx >= v.Length) throw new LispErrorException(new LispTypeError($"(SETF ELT): index {idx} out of bounds for vector of length {v.Length}", index, EltIndexType(v.Length)));
            v[idx] = value;
            return value;
        }
        if (seq is LispString s && value is LispChar c)
        {
            if (idx >= s.Length) throw new LispErrorException(new LispTypeError($"(SETF ELT): index {idx} out of bounds for string of length {s.Length}", index, EltIndexType(s.Length)));
            s[idx] = c.Value;
            return value;
        }
        // List: walk to nth element
        if (seq is Cons || seq is Nil)
        {
            var cur = seq;
            for (int i = 0; i < idx; i++)
            {
                if (cur is not Cons cc) throw new LispErrorException(new LispTypeError($"(SETF ELT): index {idx} out of bounds for list", index, EltIndexType(ListPrefixLength(seq))));
                cur = cc.Cdr;
            }
            if (cur is Cons cn) { cn.Car = value; return value; }
            throw new LispErrorException(new LispTypeError($"(SETF ELT): index {idx} out of bounds for list", index, EltIndexType(ListPrefixLength(seq))));
        }
        throw new LispErrorException(new LispTypeError("(SETF ELT): not a sequence", seq));
    }

    // --- Character operations ---

    public static LispObject CharCode(LispObject obj)
    {
        if (obj is LispChar c) return Fixnum.Make(c.Value);
        throw new LispErrorException(new LispTypeError("CHAR-CODE: not a character", obj));
    }

    public static LispObject CodeChar(LispObject obj)
    {
        if (obj is Fixnum f)
        {
            if (f.Value >= 0 && f.Value <= char.MaxValue)
                return LispChar.Make((char)f.Value);
            // Values >= char-code-limit (65536) return NIL per CLHS
            if (f.Value > char.MaxValue)
                return Nil.Instance;
        }
        throw new LispErrorException(new LispTypeError("CODE-CHAR: not a valid character code", obj,
            List(Startup.Sym("MOD"), Fixnum.Make(char.MaxValue + 1))));
    }

    public static LispObject DigitCharP(LispObject ch, LispObject radix)
    {
        if (ch is not LispChar c)
            throw new LispErrorException(new LispTypeError("DIGIT-CHAR-P: not a character", ch));
        // CLHS: the radix is an integer from 2 to 36.
        if (radix is not Fixnum { Value: >= 2 and <= 36 } f)
            throw new LispErrorException(new LispTypeError("DIGIT-CHAR-P: the radix is not an integer from 2 to 36", radix,
                List(Startup.Sym("INTEGER"), Fixnum.Make(2), Fixnum.Make(36))));
        int r = (int)f.Value;
        char chr = c.Value;
        int weight;
        if (chr >= '0' && chr <= '9')
            weight = chr - '0';
        else if (chr >= 'A' && chr <= 'Z')
            weight = chr - 'A' + 10;
        else if (chr >= 'a' && chr <= 'z')
            weight = chr - 'a' + 10;
        else
            return Nil.Instance;
        return weight < r ? Fixnum.Make(weight) : Nil.Instance;
    }

    /// <summary>(PARSE-INTEGER string) with no keywords: a string of an optional sign and one to
    /// eighteen decimal digits is parsed here; anything else (white space, junk, no digits, a longer
    /// number, a non-string) takes the general route, which also signals the errors.</summary>
    private static bool ParseInteger1Digits(LispObject arg, out long value, out int length)
    {
        value = 0;
        length = 0;
        if (arg is not LispString ls) return false;
        string str = ls.Value;
        int n = str.Length, i = 0;
        bool neg = false;
        if (n > 0 && (str[0] == '-' || str[0] == '+')) { neg = str[0] == '-'; i = 1; }
        if (i >= n || n - i > 18) return false;
        long v = 0;
        int j = i;
        for (; j < n; j++)
        {
            int d = str[j] - '0';
            if ((uint)d > 9) return false;
            v = v * 10 + d;
        }
        value = neg ? -v : v;
        length = n;
        return true;
    }

    public static LispObject ParseInteger1(LispObject arg)
    {
        if (ParseInteger1Digits(arg, out var value, out var length))
            return MultipleValues.Values2(Fixnum.Make(value), Fixnum.Make(length));
        return ParseInteger(new[] { arg });
    }

    // The PARSE-INTEGER entries at the tail of a body whose caller passed a value mode: the integer alone for
    // PRIMARY; the two-value entries also publish both for a capture. The keyword forms without a pair entry
    // answer any other mode with their usual MvReturn.
    public static LispObject ParseInteger1Mode(LispObject arg, int mode) =>
        mode == MultipleValues.ModePrimary ? ParseInteger1Primary(arg) : ParseInteger1(arg);
    public static LispObject ParseIntegerRadixMode(LispObject arg, LispObject radix, int mode) =>
        mode == MultipleValues.ModePrimary ? ParseIntegerRadixPrimary(arg, radix) : ParseIntegerRadix(arg, radix);
    public static LispObject ParseIntegerJunkAllowedMode(LispObject arg, LispObject junk, int mode) =>
        mode == MultipleValues.ModePrimary ? ParseIntegerJunkAllowedPrimary(arg, junk) : ParseIntegerJunkAllowed(arg, junk);
    public static LispObject ParseIntegerStartEndMode(LispObject arg, LispObject s, LispObject e, int mode) =>
        mode == MultipleValues.ModePrimary ? ParseIntegerStartEndPrimary(arg, s, e)
                                           : MultipleValues.PairMode(ParseIntegerStartEndPair(arg, s, e), mode);
    public static LispObject ParseIntegerStartEndJunkMode(LispObject arg, LispObject s, LispObject e, LispObject j, int mode) =>
        mode == MultipleValues.ModePrimary ? ParseIntegerStartEndJunkPrimary(arg, s, e, j)
                                           : MultipleValues.PairMode(ParseIntegerStartEndJunkPair(arg, s, e, j), mode);

    public static LispObject ParseInteger1Primary(LispObject arg)
    {
        if (ParseInteger1Digits(arg, out var value, out var length))
            return MultipleValues.Values2Primary(Fixnum.Make(value), Fixnum.Make(length));
        return MultipleValues.PrimaryAlone(ParseInteger(new[] { arg }));
    }

    private static void ParseIntegerKeywordValues(LispObject arg, LispObject kwValue, bool radixKey,
                                                  out LispObject value, out LispObject index)
    {
        LispString str = ParseIntegerText(arg);
        int radix = 10;
        bool junk = false;
        if (radixKey)
        {
            if (kwValue is not Fixnum rf || rf.Value < 2 || rf.Value > 36)
                throw new LispErrorException(new LispTypeError(
                    "PARSE-INTEGER: :radix must be an integer between 2 and 36",
                    kwValue, List(Startup.Sym("INTEGER"), Fixnum.Make(2), Fixnum.Make(36))));
            radix = (int)rf.Value;
        }
        else junk = kwValue is not Nil;
        ParseIntegerDigits(str, 0, str.Length, radix, junk, out value, out index);
    }

    public static LispObject ParseIntegerRadix(LispObject arg, LispObject radix)
    {
        ParseIntegerKeywordValues(arg, radix, true, out var value, out var index);
        return MultipleValues.Values2(value, index);
    }

    public static LispObject ParseIntegerRadixPrimary(LispObject arg, LispObject radix)
    {
        ParseIntegerKeywordValues(arg, radix, true, out var value, out var index);
        return MultipleValues.Values2Primary(value, index);
    }

    public static LispObject ParseIntegerJunkAllowed(LispObject arg, LispObject junk)
    {
        ParseIntegerKeywordValues(arg, junk, false, out var value, out var index);
        return MultipleValues.Values2(value, index);
    }

    public static LispObject ParseIntegerJunkAllowedPrimary(LispObject arg, LispObject junk)
    {
        ParseIntegerKeywordValues(arg, junk, false, out var value, out var index);
        return MultipleValues.Values2Primary(value, index);
    }

    private static LispString ParseIntegerText(LispObject arg)
    {
        if (arg is LispString ls)
            return ls;
        if (arg is LispVector vec && vec.IsCharVector)
        {
            int vlen = vec.Length;
            var chars = new char[vlen];
            for (int vi = 0; vi < vlen; vi++)
                chars[vi] = ((LispChar)vec[vi]).Value;
            return new LispString(chars);
        }
        throw new LispErrorException(new LispTypeError("PARSE-INTEGER: not a string", arg));
    }

    private static int ParseIntegerBoundingIndex(LispObject o, string key)
    {
        if (o is Fixnum f && f.Value >= 0 && f.Value <= int.MaxValue) return (int)f.Value;
        throw new LispErrorException(new LispTypeError(
            $"PARSE-INTEGER: :{key} is not a valid bounding index", o, Startup.Sym("INTEGER")));
    }

    private static void ParseIntegerDigits(LispString text, int start, int end, int radix, bool junkAllowed,
                                           out LispObject value, out LispObject index)
    {
        ReadOnlySpan<char> str = text.Chars;
        int i = start;
        while (i < end && IsStandardWhitespace(str[i])) i++;
        if (i >= end)
        {
            if (junkAllowed) { value = Nil.Instance; index = Fixnum.Make(i); return; }
            throw new LispErrorException(new LispError($"PARSE-INTEGER: no integer in string \"{str.ToString()}\"") { ConditionTypeName = "PARSE-ERROR" });
        }
        bool negative = false;
        if (str[i] == '-') { negative = true; i++; }
        else if (str[i] == '+') { i++; }
        // Digits accumulate in a long while they fit, and in a BigInteger from the first one that would not.
        long small = 0;
        System.Numerics.BigInteger result = 0;
        bool big = false;
        bool hasDigits = false;
        int digitsStart = i;
        while (i < end)
        {
            char c = str[i];
            int digit;
            if (c >= '0' && c <= '9') digit = c - '0';
            else if (c >= 'A' && c <= 'Z') digit = c - 'A' + 10;
            else if (c >= 'a' && c <= 'z') digit = c - 'a' + 10;
            else break;
            if (digit >= radix) break;
            if (!big)
            {
                if (small <= (long.MaxValue - digit) / radix) small = small * radix + digit;
                else if (radix == 10)
                {
                    // A long decimal number: the rest of its digits go to BigInteger.Parse at once.
                    int j = i;
                    while (j < end && str[j] >= '0' && str[j] <= '9') j++;
                    result = System.Numerics.BigInteger.Parse(str.Slice(digitsStart, j - digitsStart).ToString(),
                                                              System.Globalization.CultureInfo.InvariantCulture);
                    big = true; hasDigits = true; i = j;
                    break;
                }
                else { big = true; result = new System.Numerics.BigInteger(small) * radix + digit; }
            }
            else result = result * radix + digit;
            hasDigits = true;
            i++;
        }
        if (!big) result = small;
        if (!hasDigits)
        {
            if (junkAllowed) { value = Nil.Instance; index = Fixnum.Make(i); return; }
            throw new LispErrorException(new LispError($"PARSE-INTEGER: no integer in string \"{str.ToString()}\"") { ConditionTypeName = "PARSE-ERROR" });
        }
        // Without :junk-allowed, trailing whitespace is allowed and skipped. With
        // it, the index returned is the first character not part of the integer
        // (as SBCL / CCL), so a caller can resume parsing right after the digits.
        if (!junkAllowed)
            while (i < end && IsStandardWhitespace(str[i])) i++;
        if (i < end && !junkAllowed)
            throw new LispErrorException(new LispError($"PARSE-INTEGER: junk in string \"{str.ToString()}\" at position {i}") { ConditionTypeName = "PARSE-ERROR" });
        if (!big)
            value = Fixnum.Make(negative ? -small : small);
        else
        {
            if (negative) result = -result;
            value = MakeInteger(result);
        }
        index = Fixnum.Make(i);
    }

    /// <summary>The whitespace[1] characters PARSE-INTEGER skips: space and the standard
    /// whitespace characters that move the print position (not NBSP, VT or the Unicode spaces).</summary>
    private static bool IsStandardWhitespace(char c) => c == ' ' || c == '\t' || c == '\n' || c == '\r' || c == '\f';

    private static LispObject ParseIntegerRange(LispString str, int start, int end, int radix, bool junkAllowed)
    {
        ParseIntegerDigits(str, start, end, radix, junkAllowed, out var value, out var index);
        return MultipleValues.Values2(value, index);
    }

    private static void ParseIntegerStartEndValues(LispObject arg, LispObject startObj, LispObject endObj,
                                                   out LispObject value, out LispObject index)
    {
        LispString str = ParseIntegerText(arg);
        int origLen = str.Length;
        int start = ParseIntegerBoundingIndex(startObj, "start");
        int end = endObj is Nil ? origLen : ParseIntegerBoundingIndex(endObj, "end");
        CheckBoundingIndices(start, end, origLen, "PARSE-INTEGER");
        ParseIntegerDigits(str, start, end, 10, false, out value, out index);
    }

    /// <summary>(PARSE-INTEGER string :start S :end E) as a direct call; PRIMARY and PAIR are the peephole twins.</summary>
    public static LispObject ParseIntegerStartEnd(LispObject arg, LispObject startObj, LispObject endObj)
    {
        ParseIntegerStartEndValues(arg, startObj, endObj, out var value, out var index);
        return MultipleValues.Values2(value, index);
    }

    public static LispObject ParseIntegerStartEndPrimary(LispObject arg, LispObject startObj, LispObject endObj)
    {
        ParseIntegerStartEndValues(arg, startObj, endObj, out var value, out var index);
        return MultipleValues.Values2Primary(value, index);
    }

    public static LispObject ParseIntegerStartEndPair(LispObject arg, LispObject startObj, LispObject endObj)
    {
        ParseIntegerStartEndValues(arg, startObj, endObj, out var value, out var index);
        return MultipleValues.Values2Pair(value, index);
    }

    private static void ParseIntegerStartEndJunkValues(LispObject arg, LispObject startObj, LispObject endObj,
                                                       LispObject junkObj, out LispObject value, out LispObject index)
    {
        LispString str = ParseIntegerText(arg);
        int origLen = str.Length;
        int start = ParseIntegerBoundingIndex(startObj, "start");
        int end = endObj is Nil ? origLen : ParseIntegerBoundingIndex(endObj, "end");
        CheckBoundingIndices(start, end, origLen, "PARSE-INTEGER");
        ParseIntegerDigits(str, start, end, 10, junkObj is not Nil, out value, out index);
    }

    /// <summary>(PARSE-INTEGER string :start S :end E :junk-allowed J) as a direct call; PRIMARY and PAIR are the peephole twins.</summary>
    public static LispObject ParseIntegerStartEndJunk(LispObject arg, LispObject startObj, LispObject endObj, LispObject junkObj)
    {
        ParseIntegerStartEndJunkValues(arg, startObj, endObj, junkObj, out var value, out var index);
        return MultipleValues.Values2(value, index);
    }

    public static LispObject ParseIntegerStartEndJunkPrimary(LispObject arg, LispObject startObj, LispObject endObj, LispObject junkObj)
    {
        ParseIntegerStartEndJunkValues(arg, startObj, endObj, junkObj, out var value, out var index);
        return MultipleValues.Values2Primary(value, index);
    }

    public static LispObject ParseIntegerStartEndJunkPair(LispObject arg, LispObject startObj, LispObject endObj, LispObject junkObj)
    {
        ParseIntegerStartEndJunkValues(arg, startObj, endObj, junkObj, out var value, out var index);
        return MultipleValues.Values2Pair(value, index);
    }

    // (PARSE-INTEGER string :start S :end E :radix R :junk-allowed J), any of the four keywords written
    // once each, as a direct call: an absent keyword is passed as null. The checks run in the order START, END,
    // RADIX (the generic entry runs them in the order written).
    private static void ParseIntegerAllValues(LispObject arg, LispObject? startObj, LispObject? endObj,
                                              LispObject? radixObj, LispObject? junkObj,
                                              out LispObject value, out LispObject index)
    {
        LispString str = ParseIntegerText(arg);
        int origLen = str.Length;
        int start = startObj == null ? 0 : ParseIntegerBoundingIndex(startObj, "start");
        int end = endObj == null || endObj is Nil ? origLen : ParseIntegerBoundingIndex(endObj, "end");
        int radix = 10;
        if (radixObj != null)
        {
            if (radixObj is not Fixnum rf || rf.Value < 2 || rf.Value > 36)
                throw new LispErrorException(new LispTypeError(
                    "PARSE-INTEGER: :radix must be an integer between 2 and 36",
                    radixObj, List(Startup.Sym("INTEGER"), Fixnum.Make(2), Fixnum.Make(36))));
            radix = (int)rf.Value;
        }
        CheckBoundingIndices(start, end, origLen, "PARSE-INTEGER");
        ParseIntegerDigits(str, start, end, radix, junkObj != null && junkObj is not Nil, out value, out index);
    }

    public static LispObject ParseIntegerAll(LispObject arg, LispObject? s, LispObject? e, LispObject? r, LispObject? j)
    {
        ParseIntegerAllValues(arg, s, e, r, j, out var value, out var index);
        return MultipleValues.Values2(value, index);
    }
    public static LispObject ParseIntegerAllPrimary(LispObject arg, LispObject? s, LispObject? e, LispObject? r, LispObject? j)
    {
        ParseIntegerAllValues(arg, s, e, r, j, out var value, out var index);
        return MultipleValues.Values2Primary(value, index);
    }
    public static LispObject ParseIntegerAllPair(LispObject arg, LispObject? s, LispObject? e, LispObject? r, LispObject? j)
    {
        ParseIntegerAllValues(arg, s, e, r, j, out var value, out var index);
        return MultipleValues.Values2Pair(value, index);
    }
    public static LispObject ParseIntegerAllMode(LispObject arg, LispObject? s, LispObject? e, LispObject? r, LispObject? j, int mode) =>
        mode == MultipleValues.ModePrimary ? ParseIntegerAllPrimary(arg, s, e, r, j)
                                           : MultipleValues.PairMode(ParseIntegerAllPair(arg, s, e, r, j), mode);

    public static LispObject ParseInteger(LispObject[] args)
    {
        // (parse-integer string &key :start :end :radix :junk-allowed)
        if (args.Length == 0)
            throw new LispErrorException(new LispProgramError("PARSE-INTEGER: wrong number of arguments"));
        LispString str = ParseIntegerText(args[0]);
        int start = 0, end = str.Length, radix = 10;
        int origLen = str.Length;
        bool junkAllowed = false;
        if ((args.Length - 1) % 2 != 0)
            throw new LispErrorException(new LispProgramError("PARSE-INTEGER: odd number of keyword arguments"));
        // CL spec: leftmost keyword occurrence wins
        bool seenStart = false, seenEnd = false, seenRadix = false, seenJunk = false;
        bool allowOtherKeys = false; bool seenAllowOtherKeys = false;
        string? unknownKey = null;
        for (int j = 1; j < args.Length; j += 2)
        {
            string key = args[j] is Symbol s ? s.Name : "";
            switch (key)
            {
                case "START":
                    if (!seenStart) { start = ParseIntegerBoundingIndex(args[j + 1], "start"); seenStart = true; }
                    break;
                case "END":
                    if (!seenEnd) {
                        end = args[j + 1] is Nil ? origLen : ParseIntegerBoundingIndex(args[j + 1], "end");
                        seenEnd = true;
                    }
                    break;
                case "RADIX":
                    if (!seenRadix) {
                        if (args[j + 1] is not Fixnum rf || rf.Value < 2 || rf.Value > 36)
                            throw new LispErrorException(new LispTypeError(
                                "PARSE-INTEGER: :radix must be an integer between 2 and 36",
                                args[j + 1], List(Startup.Sym("INTEGER"), Fixnum.Make(2), Fixnum.Make(36))));
                        radix = (int)rf.Value;
                        seenRadix = true;
                    }
                    break;
                case "JUNK-ALLOWED":
                    if (!seenJunk) { junkAllowed = args[j + 1] is not Nil; seenJunk = true; }
                    break;
                case "ALLOW-OTHER-KEYS":
                    if (!seenAllowOtherKeys) { allowOtherKeys = args[j + 1] is not Nil; seenAllowOtherKeys = true; }
                    break;
                default:
                    if (unknownKey == null) unknownKey = key;
                    break;
            }
        }
        if (unknownKey != null && !allowOtherKeys)
            throw new LispErrorException(new LispProgramError($"PARSE-INTEGER: unrecognized keyword :{unknownKey}"));
        CheckBoundingIndices(start, end, origLen, "PARSE-INTEGER");
        return ParseIntegerRange(str, start, end, radix, junkAllowed);
    }

    // --- Hash table operations ---

    public static LispObject MakeHashTable(LispObject test)
    {
        return new LispHashTable(HashTestName(test));
    }

    public static LispObject MakeHashTableSync(LispObject test, bool synchronized)
    {
        return new LispHashTable(HashTestName(test), synchronized);
    }

    private static string HashTestName(LispObject test) => test switch
    {
        Symbol sym => sym.Name,
        LispFunction fn => HashTestFunctionName(fn),
        _ => throw new LispErrorException(new LispTypeError(
                 "MAKE-HASH-TABLE: :test must be a designator for EQ, EQL, EQUAL or EQUALP",
                 test,
                 Runtime.List(Startup.Sym("MEMBER"), Startup.Sym("EQ"), Startup.Sym("EQL"),
                              Startup.Sym("EQUAL"), Startup.Sym("EQUALP"))))
    };

    /// <summary>The :TEST name of a function object given to MAKE-HASH-TABLE. An
    /// anonymous function used to become EQL without a word, so a table meant to
    /// compare with it silently missed keys; it is not one of the four standard
    /// tests, so it is rejected like an unknown named test.</summary>
    internal static string HashTestFunctionName(LispFunction fn)
        => fn.Name ?? throw new LispErrorException(new LispTypeError(
               "MAKE-HASH-TABLE: unknown :test (expected EQ, EQL, EQUAL or EQUALP)",
               fn,
               Runtime.List(Startup.Sym("MEMBER"), Startup.Sym("EQ"), Startup.Sym("EQL"),
                            Startup.Sym("EQUAL"), Startup.Sym("EQUALP"))));

    /// <summary>MAKE-HASH-TABLE with :HASH-FUNCTION (SBCL extension): any
    /// two-argument predicate as :TEST, given as a function or its name, with
    /// HASHFN to hash the keys. A standard test (EQ, EQL, EQUAL, EQUALP) keeps
    /// its own comparison and uses HASHFN only to hash, as SBCL does.</summary>
    internal static LispObject MakeHashTableWithHashFunction(LispObject? test, LispObject hashArg,
                                                             bool synchronized, string? weakness)
    {
        var hashFn = Runtime.CoerceToFunction(hashArg);
        test ??= Startup.Sym("EQL");
        static string? Standard(LispObject? o)
            => o is Symbol s && s.HomePackage == Startup.CL
               && s.Name is "EQ" or "EQL" or "EQUAL" or "EQUALP" ? s.Name : null;
        string? std = test is LispFunction tf ? Standard(Runtime.FunctionNameObject(tf)) : Standard(test);
        if (std != null)
            return new LispHashTable(std, null, null, hashFn, synchronized, weakness);
        var testFn = Runtime.CoerceToFunction(test);
        // HASH-TABLE-TEST answers the name the test was given by, or the name of
        // a global function given as an object, as SBCL does; else the function.
        LispObject designator = test is Symbol ? test : ProperFunctionName(testFn);
        return new LispHashTable(null, testFn, designator, hashFn, synchronized, weakness);
    }

    private static LispObject ProperFunctionName(LispFunction fn)
        => Runtime.FunctionNameObject(fn) is Symbol sym ? sym : fn;

    private static void CheckHashSize(LispObject value)
    {
        if (value is Fixnum f ? f.Value >= 0 : value is Bignum b && b.Value.Sign >= 0)
            return;
        throw new LispErrorException(new LispTypeError(
            "MAKE-HASH-TABLE: :size must be a non-negative integer", value,
            Runtime.List(Startup.Sym("INTEGER"), Fixnum.Make(0), Startup.Sym("*"))));
    }

    private static void CheckHashRehashSize(LispObject value)
    {
        switch (value)
        {
            case Fixnum f when f.Value >= 1: return;
            case Bignum b when b.Value >= 1: return;
            case SingleFloat sf when sf.Value > 1.0f: return;
            case DoubleFloat df when df.Value > 1.0: return;
        }
        throw new LispErrorException(new LispTypeError(
            "MAKE-HASH-TABLE: :rehash-size must be an integer at least 1 or a float greater than 1.0",
            value,
            Runtime.List(Startup.Sym("OR"),
                         Runtime.List(Startup.Sym("INTEGER"), Fixnum.Make(1), Startup.Sym("*")),
                         Runtime.List(Startup.Sym("FLOAT"),
                                      Runtime.List(new SingleFloat(1.0f)), Startup.Sym("*")))));
    }

    private static void CheckHashRehashThreshold(LispObject value)
    {
        switch (value)
        {
            case Fixnum f when f.Value >= 0 && f.Value <= 1: return;
            case Bignum b when b.Value >= 0 && b.Value <= 1: return;
            case Ratio r when r.Numerator.Sign >= 0 && r.Numerator <= r.Denominator: return;
            case SingleFloat sf when sf.Value >= 0 && sf.Value <= 1: return;
            case DoubleFloat df when df.Value >= 0 && df.Value <= 1: return;
        }
        throw new LispErrorException(new LispTypeError(
            "MAKE-HASH-TABLE: :rehash-threshold must be a real between 0 and 1", value,
            Runtime.List(Startup.Sym("REAL"), Fixnum.Make(0), Fixnum.Make(1))));
    }

    public static LispObject MakeHashTable0()
    {
        return new LispHashTable("EQL");
    }

    // GETHASH has the same two entries as FLOOR: the second is what the peephole
    // swaps in at a call site that discards the found-p value.
    public static LispObject Gethash(LispObject key, LispObject table, LispObject? defaultValue = null)
    {
        if (table is not LispHashTable ht)
            throw new LispErrorException(new LispTypeError("GETHASH: not a hash-table", table, Startup.Sym("HASH-TABLE")));
        if (ht.TryGet(key, out var value))
            return MultipleValues.Values2(value, T.Instance);
        return MultipleValues.Values2(defaultValue ?? Nil.Instance, Nil.Instance);
    }

    /// <summary>INCF / DECF of a GETHASH place: the new value (see LispHashTable.AddToValue).</summary>
    public static LispObject GethashIncf(LispObject key, LispObject table, LispObject def, LispObject delta)
    {
        if (table is not LispHashTable ht)
            throw new LispErrorException(new LispTypeError("GETHASH: not a hash-table", table, Startup.Sym("HASH-TABLE")));
        return ht.AddToValue(key, def, delta, false);
    }

    public static LispObject GethashDecf(LispObject key, LispObject table, LispObject def, LispObject delta)
    {
        if (table is not LispHashTable ht)
            throw new LispErrorException(new LispTypeError("GETHASH: not a hash-table", table, Startup.Sym("HASH-TABLE")));
        return ht.AddToValue(key, def, delta, true);
    }

    /// <summary>GETHASH at the tail of a body whose caller passed a value mode: the two values as that
    /// mode asks for them (the primary alone, published for a capture, or the usual MvReturn).</summary>
    public static LispObject GethashMode(LispObject key, LispObject table, LispObject? defaultValue, int mode)
    {
        if (table is not LispHashTable ht)
            throw new LispErrorException(new LispTypeError("GETHASH: not a hash-table", table, Startup.Sym("HASH-TABLE")));
        if (ht.TryGet(key, out var value))
            return MultipleValues.Values2Mode(value, T.Instance, mode);
        return MultipleValues.Values2Mode(defaultValue ?? Nil.Instance, Nil.Instance, mode);
    }

    public static LispObject GethashPrimary(LispObject key, LispObject table, LispObject? defaultValue = null)
    {
        if (table is not LispHashTable ht)
            throw new LispErrorException(new LispTypeError("GETHASH: not a hash-table", table, Startup.Sym("HASH-TABLE")));
        if (ht.TryGet(key, out var value))
            return MultipleValues.Values2Primary(value, T.Instance);
        return MultipleValues.Values2Primary(defaultValue ?? Nil.Instance, Nil.Instance);
    }

    public static LispObject GethashPair(LispObject key, LispObject table, LispObject? defaultValue = null)
    {
        if (table is not LispHashTable ht)
            throw new LispErrorException(new LispTypeError("GETHASH: not a hash-table", table, Startup.Sym("HASH-TABLE")));
        if (ht.TryGet(key, out var value))
            return MultipleValues.Values2Pair(value, T.Instance);
        return MultipleValues.Values2Pair(defaultValue ?? Nil.Instance, Nil.Instance);
    }

    // The FIXNUM key entry: the table looks it up by value, without a key box.
    public static LispObject GethashFixnum(long key, LispObject table, LispObject? defaultValue = null)
    {
        if (table is not LispHashTable ht)
            throw new LispErrorException(new LispTypeError("GETHASH: not a hash-table", table, Startup.Sym("HASH-TABLE")));
        if (ht.TryGetFixnum(key, out var value))
            return MultipleValues.Values2(value, T.Instance);
        return MultipleValues.Values2(defaultValue ?? Nil.Instance, Nil.Instance);
    }

    public static LispObject GethashFixnumPrimary(long key, LispObject table, LispObject? defaultValue = null)
    {
        if (table is not LispHashTable ht)
            throw new LispErrorException(new LispTypeError("GETHASH: not a hash-table", table, Startup.Sym("HASH-TABLE")));
        if (ht.TryGetFixnum(key, out var value))
            return MultipleValues.Values2Primary(value, T.Instance);
        return MultipleValues.Values2Primary(defaultValue ?? Nil.Instance, Nil.Instance);
    }

    public static LispObject GethashFixnumPair(long key, LispObject table, LispObject? defaultValue = null)
    {
        if (table is not LispHashTable ht)
            throw new LispErrorException(new LispTypeError("GETHASH: not a hash-table", table, Startup.Sym("HASH-TABLE")));
        if (ht.TryGetFixnum(key, out var value))
            return MultipleValues.Values2Pair(value, T.Instance);
        return MultipleValues.Values2Pair(defaultValue ?? Nil.Instance, Nil.Instance);
    }

    // OP is 0 for +, 1 for - and 2 for *; an overflowing result becomes a bignum key.
    public static LispObject GethashFixnumOp(long op, long a, long b, LispObject table,
                                             LispObject? defaultValue = null)
    {
        if (table is not LispHashTable ht)
            throw new LispErrorException(new LispTypeError("GETHASH: not a hash-table", table, Startup.Sym("HASH-TABLE")));
        if (TryGetFixnumOp(op, a, b, ht, out var value))
            return MultipleValues.Values2(value, T.Instance);
        return MultipleValues.Values2(defaultValue ?? Nil.Instance, Nil.Instance);
    }

    public static LispObject GethashFixnumOpPrimary(long op, long a, long b, LispObject table,
                                                    LispObject? defaultValue = null)
    {
        if (table is not LispHashTable ht)
            throw new LispErrorException(new LispTypeError("GETHASH: not a hash-table", table, Startup.Sym("HASH-TABLE")));
        if (TryGetFixnumOp(op, a, b, ht, out var value))
            return MultipleValues.Values2Primary(value, T.Instance);
        return MultipleValues.Values2Primary(defaultValue ?? Nil.Instance, Nil.Instance);
    }

    public static LispObject GethashFixnumOpPair(long op, long a, long b, LispObject table,
                                                 LispObject? defaultValue = null)
    {
        if (table is not LispHashTable ht)
            throw new LispErrorException(new LispTypeError("GETHASH: not a hash-table", table, Startup.Sym("HASH-TABLE")));
        if (TryGetFixnumOp(op, a, b, ht, out var value))
            return MultipleValues.Values2Pair(value, T.Instance);
        return MultipleValues.Values2Pair(defaultValue ?? Nil.Instance, Nil.Instance);
    }

    private static bool TryGetFixnumOp(long op, long a, long b, LispHashTable ht, out LispObject value)
    {
        if (op == 0)
        {
            long sum = unchecked(a + b);
            if (((a ^ sum) & (b ^ sum)) >= 0) return ht.TryGetFixnum(sum, out value);
            return ht.TryGet(Bignum.MakeInteger(new System.Numerics.BigInteger(a) + b), out value);
        }
        if (op == 1)
        {
            long diff = unchecked(a - b);
            if (((a ^ b) & (a ^ diff)) >= 0) return ht.TryGetFixnum(diff, out value);
            return ht.TryGet(Bignum.MakeInteger(new System.Numerics.BigInteger(a) - b), out value);
        }
        long hi = Compat.BigMul(a, b, out long prod);
        if (hi == (prod >> 63)) return ht.TryGetFixnum(prod, out value);
        return ht.TryGet(Bignum.MakeInteger(new System.Numerics.BigInteger(a) * b), out value);
    }
    public static LispObject HashTablePairs(LispObject table)
    {
        if (table is not LispHashTable ht)
            throw new LispErrorException(new LispTypeError("HASH-TABLE-PAIRS: not a hash-table", table, Startup.Sym("HASH-TABLE")));
        // In the table's own order, the order MAPHASH walks. WITH-HASH-TABLE-ITERATOR
        // and LOOP's hash-key/hash-value paths iterate this list; building it by
        // prepending used to walk the table backwards, so the two ways of iterating
        // one table disagreed (and disagreed with SBCL, which walks in insertion
        // order when nothing was removed).
        LispObject result = Nil.Instance;
        Cons? tail = null;
        foreach (var kvp in ht.Entries)
        {
            var cell = new Cons(new Cons(kvp.Key, kvp.Value), Nil.Instance);
            if (tail == null) result = cell; else tail.Cdr = cell;
            tail = cell;
        }
        return result;
    }

    /// <summary>The entries of TABLE as a simple-vector, key then value, for
    /// WITH-HASH-TABLE-ITERATOR and LOOP's hash-key / hash-value paths.</summary>
    public static LispObject HashTableFlat(LispObject table)
    {
        if (table is not LispHashTable ht)
            throw new LispErrorException(new LispTypeError("HASH-TABLE-FLAT: not a hash-table", table, Startup.Sym("HASH-TABLE")));
        return new LispVector(ht.FlatSnapshot(), "T");
    }

    public static LispObject Puthash(LispObject key, LispObject table, LispObject value)
    {
        if (table is not LispHashTable ht)
            throw new LispErrorException(new LispTypeError("PUTHASH: not a hash-table", table, Startup.Sym("HASH-TABLE")));
        ht.Set(key, value);
        return value;
    }

    public static LispObject Remhash(LispObject key, LispObject table)
    {
        if (table is not LispHashTable ht)
            throw new LispErrorException(new LispTypeError("REMHASH: not a hash-table", table, Startup.Sym("HASH-TABLE")));
        return ht.Remove(key) ? (LispObject)T.Instance : Nil.Instance;
    }

    public static LispObject Clrhash(LispObject table)
    {
        if (table is not LispHashTable ht)
            throw new LispErrorException(new LispTypeError("CLRHASH: not a hash-table", table, Startup.Sym("HASH-TABLE")));
        ht.Clear();
        return table;
    }

    // SXHASH: stable content-based hash, depth-limited for circular structures
    public static LispObject Sxhash(LispObject obj) =>
        Fixnum.Make(SxhashCompute(obj, 5) & 0x3FFFFFFF);

    private static int SxhashCompute(LispObject obj, int depth)
    {
        if (depth == 0) return 0;
        return obj switch
        {
            Nil => 0,
            T => 1,
            Fixnum f => SxhashLong(f.Value),
            // The commonest keys of a table built on SXHASH before the number and structure cases.
            LispString ls => Compat.StringHash(ls.Chars),
            Symbol s => Compat.StringHash(s.Name),
            // Every number hashes by its value: EQUAL compares numbers with EQL,
            // and a constant hash put every bignum key of a table built on SXHASH
            // (Coalton's hash maps) in one bucket. Content hashes are fixed
            // here, not the runtime's seeded ones, so every image agrees.
            Bignum b => Compat.ByteHash(b.Value.ToByteArray()),
            // -0.0 and 0.0 are similar (CLHS 18.2.3.2 / ansi-test SXHASH.17), so they share one hash
            SingleFloat sf => sf.Value == 0f ? 0 : Compat.SingleToInt32Bits(sf.Value),
            DoubleFloat df => df.Value == 0.0 ? SxhashLong(0) : SxhashLong(BitConverter.DoubleToInt64Bits(df.Value)),
            Ratio r => unchecked(SxhashInteger(r.Numerator) * 31 + SxhashInteger(r.Denominator)),
            LispComplex cx => unchecked(SxhashCompute(cx.Real, depth - 1) * 31 + SxhashCompute(cx.Imaginary, depth - 1)),
            LispChar ch => ch.Value,
            LispVector lv when lv.IsCharVector => Compat.StringHash(lv.ToCharString()),
            LispVector lv when lv.IsBitVector => SxhashBitVector(lv),
            Cons c => unchecked(SxhashCompute(c.Car, depth - 1) * 31 + SxhashCompute(c.Cdr, depth - 1)),
            LispPathname p => Compat.StringHash(p.ToString().ToUpperInvariant()),
            // Objects EQUAL compares by identity hash by identity: one value for every structure instance,
            // CLOS instance, function, stream or hash table put every key of a table built on SXHASH in one bucket.
            LispInstance or LispFunction or LispHashTable or LispStream or Package or LispCondition
                => System.Runtime.CompilerServices.RuntimeHelpers.GetHashCode(obj),
            _ when LispStruct.TryAs(obj, out _) => System.Runtime.CompilerServices.RuntimeHelpers.GetHashCode(obj),
            _ => 0,
        };
    }

    // A multiplicative mix of all 64 bits, so that -1, 0 and most-positive-fixnum (whose halves
    // cancel when xored) and numbers that differ in a few bits do not collide.
    private static int SxhashLong(long v)
    {
        ulong h = unchecked(((ulong)v + 0x632BE59BD9B4E019UL) * 0x9E3779B97F4A7C15UL);
        h ^= h >> 29;
        return unchecked((int)(h >> 32) ^ (int)h);
    }

    private static int SxhashInteger(System.Numerics.BigInteger v)
        => v >= long.MinValue && v <= long.MaxValue
            ? SxhashLong((long)v)
            : Compat.ByteHash(v.ToByteArray());

    private static int SxhashBitVector(LispVector lv)
    {
        int h = 0;
        int len = lv.Length;
        for (int i = 0; i < len; i++)
            h = unchecked(h * 31 + (lv.GetElement(i) is Fixnum f ? (int)f.Value : 0));
        return h;
    }

    internal static void RegisterCollectionBuiltins()
    {
        // LIST, LIST*
        var listFn = new LispFunction(args => Runtime.List(args));
        listFn.SetDirectDelegate((Func<LispObject, LispObject>)(a => new Cons(a, Nil.Instance)));
        listFn.SetDirectDelegate((Func<LispObject, LispObject, LispObject>)((a, b) => new Cons(a, new Cons(b, Nil.Instance))));
        listFn.SetDirectDelegate((Func<LispObject, LispObject, LispObject, LispObject>)((a, b, c) => new Cons(a, new Cons(b, new Cons(c, Nil.Instance)))));
        Emitter.CilAssembler.RegisterFunction("LIST", listFn);
        Emitter.CilAssembler.RegisterFunction("LIST*",
            new LispFunction(args => Runtime.ListStar(args)));

        // COPY-LIST
        Startup.RegisterUnary("COPY-LIST", Runtime.CopyList);
        Startup.RegisterUnary("COPY-TREE", Runtime.CopyTree);
        Startup.RegisterUnary("COPY-ALIST", Runtime.CopyAlist);

        // COPY-SYMBOL
        Emitter.CilAssembler.RegisterFunction("COPY-SYMBOL", new LispFunction(args => {
            if (args.Length < 1 || args.Length > 2)
                throw new LispErrorException(new LispProgramError($"COPY-SYMBOL: wrong number of arguments: {args.Length}"));
            return Runtime.CopySymbolFull(args[0], args.Length == 2 ? args[1] : Nil.Instance);
        }));

        // BUTLAST
        Startup.RegisterUnary("BUTLAST", Runtime.Butlast);

        // VECTOR constructor: (vector &rest args) -> simple-vector
        Emitter.CilAssembler.RegisterFunction("VECTOR", new LispFunction(
            args => new LispVector(args), "VECTOR", -1));

        // CONS, RPLACA, RPLACD, NTH, NTHCDR
        Startup.RegisterBinary("CONS", Runtime.MakeCons);
        Startup.RegisterBinary("RPLACA", Runtime.Rplaca);
        Startup.RegisterBinary("RPLACD", Runtime.Rplacd);
        Startup.RegisterBinary("NTH", Runtime.Nth);
        Startup.RegisterBinary("NTHCDR", Runtime.Nthcdr);

        // REMHASH, MAKE-HASH-TABLE
        Startup.RegisterBinary("REMHASH", Runtime.Remhash);
        Emitter.CilAssembler.RegisterFunction("MAKE-HASH-TABLE",
            new LispFunction(args => {
                if (args.Length == 0) return Runtime.MakeHashTable0();
                if (args.Length % 2 != 0)
                    throw new LispErrorException(new LispProgramError(
                        "MAKE-HASH-TABLE: odd number of keyword arguments"));
                LispObject? testArg = null;
                LispObject? hashArg = null;
                LispObject? rehashSizeArg = null, rehashThresholdArg = null;
                bool synchronized = false;
                string? weakness = null;
                int size = 0;
                Symbol? unknownKey = null;
                bool allowOtherKeys = false, allowOtherKeysSeen = false;
                bool sizeSeen = false, testSeen = false, hashSeen = false, syncSeen = false,
                     rehashSizeSeen = false, rehashThresholdSeen = false, weaknessSeen = false;
                for (int i = 0; i < args.Length; i += 2)
                {
                    if (args[i] is not Symbol kw)
                        throw new LispErrorException(new LispProgramError(
                            $"MAKE-HASH-TABLE: expected a keyword, got {args[i]}"));
                    switch (kw.Name)
                    {
                        case "SIZE":
                            if (!sizeSeen)
                            {
                                Runtime.CheckHashSize(args[i + 1]);
                                size = args[i + 1] is Fixnum sz
                                    ? (int)Math.Min(sz.Value, int.MaxValue)
                                    : int.MaxValue;
                                sizeSeen = true;
                            }
                            break;
                        case "TEST":
                            if (!testSeen) { testArg = args[i + 1]; testSeen = true; }
                            break;
                        case "HASH-FUNCTION":
                            if (!hashSeen) { hashArg = args[i + 1]; hashSeen = true; }
                            break;
                        case "SYNCHRONIZED":
                            if (!syncSeen) { synchronized = args[i + 1] is not Nil; syncSeen = true; }
                            break;
                        case "REHASH-SIZE":
                            if (!rehashSizeSeen)
                            { Runtime.CheckHashRehashSize(args[i + 1]); rehashSizeArg = args[i + 1]; rehashSizeSeen = true; }
                            break;
                        case "REHASH-THRESHOLD":
                            if (!rehashThresholdSeen)
                            { Runtime.CheckHashRehashThreshold(args[i + 1]); rehashThresholdArg = args[i + 1]; rehashThresholdSeen = true; }
                            break;
                        case "WEAKNESS":
                            // Accept :value (SBCL extension); other modes
                            // throw at LispHashTable construction.
                            if (!weaknessSeen)
                            {
                                if (args[i + 1] is Symbol ws) weakness = ws.Name;
                                else if (args[i + 1] is Nil) weakness = null;
                                weaknessSeen = true;
                            }
                            break;
                        case "ALLOW-OTHER-KEYS":
                            if (!allowOtherKeysSeen)
                            {
                                allowOtherKeysSeen = true;
                                allowOtherKeys = args[i + 1] is not Nil;
                            }
                            break;
                        default:
                            unknownKey ??= kw;
                            break;
                    }
                }
                if (unknownKey != null && !allowOtherKeys)
                    throw new LispErrorException(new LispProgramError(
                        $"MAKE-HASH-TABLE: unrecognized keyword :{unknownKey.Name}"));
                if (hashArg != null && hashArg is not Nil)
                {
                    var hf = Runtime.MakeHashTableWithHashFunction(testArg, hashArg, synchronized, weakness);
                    if (hf is LispHashTable hft)
                    {
                        hft.EnsureCapacity(size);
                        if (sizeSeen) hft.DeclaredSize = size;
                        if (rehashSizeArg != null) hft.RehashSize = rehashSizeArg;
                        if (rehashThresholdArg != null) hft.RehashThreshold = rehashThresholdArg;
                    }
                    return hf;
                }
                string testName = testArg == null ? "EQL" : Runtime.HashTestName(testArg);
                var made = new LispHashTable(testName, synchronized, weakness);
                made.EnsureCapacity(size);
                if (sizeSeen) made.DeclaredSize = size;
                if (rehashSizeArg != null) made.RehashSize = rehashSizeArg;
                if (rehashThresholdArg != null) made.RehashThreshold = rehashThresholdArg;
                return made;
            }, "MAKE-HASH-TABLE", -1));

        // APPEND as variadic symbol-function
        var appendFn = new LispFunction(args => {
                if (args.Length == 0) return Nil.Instance;
                if (args.Length == 1) return args[0];
                LispObject result = args[args.Length - 1];
                for (int i = args.Length - 2; i >= 0; i--)
                    result = Runtime.Append(args[i], result);
                return result;
            });
        appendFn.SetDirectDelegate((Func<LispObject, LispObject, LispObject>)Runtime.Append);
        Emitter.CilAssembler.RegisterFunction("APPEND", appendFn);

        // SVREF
        Emitter.CilAssembler.RegisterFunction("SVREF",
            new LispFunction(args => {
                if (args.Length != 2)
                    throw new LispErrorException(new LispProgramError("SVREF: expected 2 arguments"));
                return Runtime.Aref(args[0], args[1]);
            }));
        Emitter.CilAssembler.RegisterFunction("(SETF SVREF)", new LispFunction(args => {
            if (args.Length != 3)
                throw new LispErrorException(new LispProgramError("(SETF SVREF): expected 3 arguments"));
            return Runtime.ArefSet(args[1], args[2], args[0]);
        }));

        // SYMBOL-PLIST, (SETF SYMBOL-PLIST)
        Emitter.CilAssembler.RegisterFunction("SYMBOL-PLIST",
            new LispFunction(args => {
                if (args.Length != 1)
                    throw new LispErrorException(new LispProgramError("SYMBOL-PLIST: expected 1 argument"));
                var sym = Runtime.GetSymbol(args[0], "SYMBOL-PLIST");
                return sym.Plist;
            }));
        var symbolPlistSetFn = new LispFunction(args => {
            if (args.Length != 2)
                throw new LispErrorException(new LispProgramError("(SETF SYMBOL-PLIST): expected 2 arguments"));
            return Runtime.SetSymbolPlistDirect(args[0], args[1]);
        });
        symbolPlistSetFn.SetDirectDelegate(
            (Func<LispObject, LispObject, LispObject>)Runtime.SetSymbolPlistDirect);
        Emitter.CilAssembler.RegisterFunction("(SETF SYMBOL-PLIST)", symbolPlistSetFn);

        // SBIT, (SETF SBIT)
        var sbitFn = new LispFunction(args => {
                if (args.Length < 1)
                    throw new LispErrorException(new LispProgramError("SBIT: too few arguments"));
                Runtime.CheckBitArray("SBIT", args[0], true);
                return Runtime.ArefMulti(args);
            });
        // The one-subscript call without an argument array (see Runtime.Bit1).
        sbitFn.SetDirectDelegate((Func<LispObject, LispObject, LispObject>)Runtime.Sbit1);
        Emitter.CilAssembler.RegisterFunction("SBIT", sbitFn);
        Emitter.CilAssembler.RegisterFunction("(SETF SBIT)", new LispFunction(args => {
            if (args.Length > 0) Runtime.CheckBitArray("(SETF SBIT)", args[0], true);
            return Runtime.ArefSetMulti(args); }));

        // BIT, (SETF BIT)
        var bitFn = new LispFunction(args => {
                if (args.Length < 1)
                    throw new LispErrorException(new LispProgramError("BIT: too few arguments"));
                Runtime.CheckBitArray("BIT", args[0], false);
                return Runtime.ArefMulti(args);
            });
        bitFn.SetDirectDelegate((Func<LispObject, LispObject, LispObject>)Runtime.Bit1);
        Emitter.CilAssembler.RegisterFunction("BIT", bitFn);
        Emitter.CilAssembler.RegisterFunction("(SETF BIT)", new LispFunction(args => {
            if (args.Length > 0) Runtime.CheckBitArray("(SETF BIT)", args[0], false);
            return Runtime.ArefSetMulti(args); }));

        // MAKE-LIST
        Emitter.CilAssembler.RegisterFunction("MAKE-LIST",
            new LispFunction(args => {
                if (args.Length < 1)
                    throw new LispErrorException(new LispProgramError("MAKE-LIST: too few arguments"));
                if (Runtime.IsTooLargeSize(args[0])) throw Runtime.SizeTooLarge("MAKE-LIST: size", args[0]);
                if (args[0] is not Fixnum szf || szf.Value < 0)
                    throw new LispErrorException(new LispTypeError("MAKE-LIST: size must be a non-negative integer", args[0], Startup.Sym("UNSIGNED-BYTE")));
                int size = (int)szf.Value;
                int kwStart = 1;
                if ((args.Length - kwStart) % 2 != 0)
                    throw new LispErrorException(new LispProgramError("MAKE-LIST: odd number of keyword arguments"));
                // Check if :allow-other-keys t is present (first occurrence wins)
                bool allowOtherKeys = false;
                for (int i = kwStart; i < args.Length - 1; i += 2)
                    if (args[i] is Symbol aks && aks.Name == "ALLOW-OTHER-KEYS"
                        && !(args[i + 1] is Nil))
                    { allowOtherKeys = true; break; }
                // Validate keyword positions
                for (int i = kwStart; i < args.Length; i += 2)
                {
                    if (args[i] is not Symbol kws)
                        throw new LispErrorException(new LispProgramError($"MAKE-LIST: not a keyword: {args[i]}"));
                    if (!allowOtherKeys && kws.Name != "INITIAL-ELEMENT" && kws.Name != "ALLOW-OTHER-KEYS")
                        throw new LispErrorException(new LispProgramError($"MAKE-LIST: unknown keyword: :{kws.Name}"));
                }
                // Find :initial-element (first occurrence wins per CLHS)
                LispObject init = Nil.Instance;
                bool found = false;
                for (int i = kwStart; i < args.Length - 1; i += 2)
                    if (args[i] is Symbol kw2 && kw2.Name == "INITIAL-ELEMENT" && !found)
                    { init = args[i + 1]; found = true; }
                LispObject result = Nil.Instance;
                for (int i = 0; i < size; i++)
                    result = new Cons(init, result);
                return result;
            }, "MAKE-LIST", -1));

        // ARRAY-ELEMENT-TYPE, ARRAY-HAS-FILL-POINTER-P, ADJUSTABLE-ARRAY-P
        Startup.RegisterUnary("ARRAY-ELEMENT-TYPE", Runtime.ArrayElementType);
        Startup.RegisterUnary("ARRAY-HAS-FILL-POINTER-P", Runtime.ArrayHasFillPointerP);
        Startup.RegisterUnary("ADJUSTABLE-ARRAY-P", Runtime.AdjustableArrayP);

        // ARRAY-DISPLACEMENT
        Emitter.CilAssembler.RegisterFunction("ARRAY-DISPLACEMENT", new LispFunction(args => {
            if (args.Length != 1) throw new LispErrorException(new LispProgramError($"ARRAY-DISPLACEMENT: wrong number of arguments: {args.Length} (expected 1)"));
            return Runtime.ArrayDisplacement(args[0]);
        }));

        // %WITH-SAFETY: the form the compiler makes for a lambda applied in place that declares a
        // SAFETY quality. The interpreter has no such policy: it evaluates the forms and answers the last.
        Emitter.CilAssembler.RegisterFunction("%WITH-SAFETY", new LispFunction(args => {
            if (args.Length < 1) throw new LispErrorException(new LispProgramError($"%WITH-SAFETY: wrong number of arguments: {args.Length} (expected at least 1)"));
            return args.Length == 1 ? Nil.Instance : args[args.Length - 1];
        }, "%WITH-SAFETY", -1));

        // %GETHASH-INCF, %GETHASH-DECF: what INCF / DECF of a GETHASH place expand to
        Emitter.CilAssembler.RegisterFunction("%GETHASH-INCF", new LispFunction(args => {
            if (args.Length != 4) throw new LispErrorException(new LispProgramError($"%GETHASH-INCF: wrong number of arguments: {args.Length} (expected 4)"));
            return Runtime.GethashIncf(args[0], args[1], args[2], args[3]);
        }, "%GETHASH-INCF", 4));
        Emitter.CilAssembler.RegisterFunction("%GETHASH-DECF", new LispFunction(args => {
            if (args.Length != 4) throw new LispErrorException(new LispProgramError($"%GETHASH-DECF: wrong number of arguments: {args.Length} (expected 4)"));
            return Runtime.GethashDecf(args[0], args[1], args[2], args[3]);
        }, "%GETHASH-DECF", 4));

        // %STRUCT-INCF, %STRUCT-DECF: what INCF / DECF of a FIXNUM structure slot expand to
        Emitter.CilAssembler.RegisterFunction("%STRUCT-INCF", new LispFunction(args => {
            if (args.Length != 5) throw new LispErrorException(new LispProgramError($"%STRUCT-INCF: wrong number of arguments: {args.Length} (expected 5)"));
            return Runtime.StructIncf(args[0], args[1], args[2], args[3], args[4]);
        }, "%STRUCT-INCF", 5));
        Emitter.CilAssembler.RegisterFunction("%STRUCT-DECF", new LispFunction(args => {
            if (args.Length != 5) throw new LispErrorException(new LispProgramError($"%STRUCT-DECF: wrong number of arguments: {args.Length} (expected 5)"));
            return Runtime.StructDecf(args[0], args[1], args[2], args[3], args[4]);
        }, "%STRUCT-DECF", 5));

        // FILL-POINTER, %SET-FILL-POINTER
        Startup.RegisterUnary("FILL-POINTER", Runtime.FillPointer);
        Startup.RegisterBinary("%SET-FILL-POINTER", Runtime.SetFillPointer);

        // ARRAY-RANK
        Startup.RegisterUnary("ARRAY-RANK", Runtime.ArrayRank1);

        // ARRAY-TOTAL-SIZE
        Startup.RegisterUnary("ARRAY-TOTAL-SIZE", Runtime.ArrayTotalSize1);

        // UPGRADED-ARRAY-ELEMENT-TYPE
        Emitter.CilAssembler.RegisterFunction("UPGRADED-ARRAY-ELEMENT-TYPE", new LispFunction(args => {
            if (args.Length < 1 || args.Length > 2) throw new LispErrorException(new LispProgramError($"UPGRADED-ARRAY-ELEMENT-TYPE: wrong number of arguments: {args.Length}"));
            // The answer has to be the element type an array built from this
            // specifier actually reports: CLHS defines ARRAY-ELEMENT-TYPE as the
            // upgraded type, so the two cannot disagree. MAKE-ARRAY routes the
            // specifier through PARSE-ELEMENT-TYPE-NAME -- which is where
            // (integer 0 100) becomes (unsigned-byte 8) and where the unboxed
            // backings are chosen -- so ask the same function rather than keeping
            // a second, smaller table here. That second table claimed T for
            // (unsigned-byte 8), double-float and the rest, while the arrays
            // themselves were specialized, so portable code that tests for a
            // specialization with UPGRADED-ARRAY-ELEMENT-TYPE took the fallback
            // path against arrays that were not general at all.
            //
            // Only the specifiers MAKE-ARRAY actually specializes may come back
            // as themselves. For anything else the storage is general, and the
            // answer has to be T: the upgraded type must be a supertype of the
            // argument and must preserve subtype relations (CLHS 15.1.2.1), and
            // a name like EQL taken from the head of (eql 8) is neither.
            // ParseElementTypeName already upgrades (IsSpecializedElementTypeName).
            Runtime.CheckElementTypeSpecifier(args[0]);
            if (Runtime.IsUnknownTypeSymbolPublic(args[0]))
                throw new LispErrorException(new LispError("unknown type specifier: " + Runtime.FormatObject(args[0], true)));
            return MultipleValues.Alone(Runtime.ElementTypeNameToType(Runtime.ParseElementTypeName(args[0])));
        }));

        // ARRAY-DIMENSION
        Startup.RegisterBinary("ARRAY-DIMENSION", Runtime.ArrayDimension2);

        // ARRAY-DIMENSIONS
        Startup.RegisterUnary("ARRAY-DIMENSIONS", obj => {
            if (obj is LispVector v) {
                LispObject result = Nil.Instance;
                var dims = v.Dimensions;
                for (int i = dims.Length - 1; i >= 0; i--)
                    result = new Cons(Fixnum.Make(dims[i]), result);
                return result;
            }
            if (obj is LispString s) return new Cons(Fixnum.Make(s.Length), Nil.Instance);
            if (TryDotNetArray(obj, out var da)) {
                LispObject result = Nil.Instance;
                for (int i = da.Rank - 1; i >= 0; i--)
                    result = new Cons(Fixnum.Make(da.GetLength(i)), result);
                return result;
            }
            throw new LispErrorException(new LispTypeError("ARRAY-DIMENSIONS: not an array", obj));
        });

        // ARRAY-ROW-MAJOR-INDEX
        Emitter.CilAssembler.RegisterFunction("ARRAY-ROW-MAJOR-INDEX", new LispFunction(args => {
            if (args.Length < 1) throw new LispErrorException(new LispProgramError("ARRAY-ROW-MAJOR-INDEX: too few args"));
            var arr = args[0];
            int[] dims;
            if (arr is LispVector vArr) dims = vArr.Dimensions;
            else if (arr is LispString) dims = new[] { ((LispString)arr).Length };
            else if (TryDotNetArray(arr, out var da)) {
                dims = new int[da.Rank];
                for (int i = 0; i < dims.Length; i++) dims[i] = da.GetLength(i);
            }
            else throw new LispErrorException(new LispTypeError("ARRAY-ROW-MAJOR-INDEX: not an array", arr));
            if (args.Length - 1 != dims.Length)
                throw new LispErrorException(new LispProgramError($"ARRAY-ROW-MAJOR-INDEX: wrong number of subscripts"));
            int rowMajorIdx = 0;
            for (int i = 0; i < dims.Length; i++)
            {
                int sub = Runtime.IntArg("ARRAY-ROW-MAJOR-INDEX", "subscript", args[i + 1]);
                if ((uint)sub >= (uint)dims[i])
                    throw Runtime.IndexError("ARRAY-ROW-MAJOR-INDEX", sub, dims[i], "array");
                rowMajorIdx = rowMajorIdx * dims[i] + sub;
            }
            return Fixnum.Make(rowMajorIdx);
        }));

        // ROW-MAJOR-AREF, %SET-ROW-MAJOR-AREF
        Emitter.CilAssembler.RegisterFunction("ROW-MAJOR-AREF", new LispFunction(args => {
            Runtime.CheckArityExact("ROW-MAJOR-AREF", args, 2);
            return RowMajorAref(args[0], args[1]);
        }, "ROW-MAJOR-AREF", 2));
        Emitter.CilAssembler.RegisterFunction("%SET-ROW-MAJOR-AREF", new LispFunction(args => {
            Runtime.CheckArityExact("%SET-ROW-MAJOR-AREF", args, 3);
            return RowMajorArefSet(args[0], args[1], args[2]);
        }, "%SET-ROW-MAJOR-AREF", 3));

        // VECTOR-PUSH / VECTOR-PUSH-EXTEND / VECTOR-POP
        Emitter.CilAssembler.RegisterFunction("VECTOR-PUSH", new LispFunction(args => {
            if (args.Length < 2) throw new LispErrorException(new LispProgramError($"VECTOR-PUSH: wrong number of arguments: {args.Length} (expected 2)"));
            if (args.Length > 2) throw new LispErrorException(new LispProgramError($"VECTOR-PUSH: wrong number of arguments: {args.Length} (expected 2)"));
            if (args[1] is not LispVector vec)
                throw new LispErrorException(new LispTypeError("VECTOR-PUSH: not a vector", args[1]));
            return vec.VectorPushCL(args[0]);
        }));
        Emitter.CilAssembler.RegisterFunction("VECTOR-PUSH-EXTEND", new LispFunction(args => {
            if (args.Length < 2) throw new LispErrorException(new LispProgramError($"VECTOR-PUSH-EXTEND: wrong number of arguments: {args.Length} (expected 2-3)"));
            if (args.Length > 3) throw new LispErrorException(new LispProgramError($"VECTOR-PUSH-EXTEND: wrong number of arguments: {args.Length} (expected 2-3)"));
            if (args[1] is not LispVector vec)
                throw new LispErrorException(new LispTypeError("VECTOR-PUSH-EXTEND: not a vector", args[1]));
            // CLHS: the minimum extension is a positive integer (NIL: the default).
            if (args.Length >= 3 && args[2] is not Nil && !(args[2] is Fixnum { Value: > 0 }))
                throw new LispErrorException(new LispTypeError("VECTOR-PUSH-EXTEND: the extension is not a positive integer",
                    args[2], List(Startup.Sym("INTEGER"), Fixnum.Make(1), Startup.Sym("*"))));
            int ext = args.Length >= 3 && args[2] is Fixnum fe ? (int)fe.Value : 0;
            return Fixnum.Make(vec.VectorPushExtend(args[0], ext));
        }));
        Emitter.CilAssembler.RegisterFunction("VECTOR-POP", new LispFunction(args => {
            if (args.Length < 1) throw new LispErrorException(new LispProgramError("VECTOR-POP: too few arguments"));
            if (args.Length > 1) throw new LispErrorException(new LispProgramError($"VECTOR-POP: too many arguments: {args.Length} (expected 1)"));
            return Runtime.VectorPop1(args[0]);
        }));

        // ARRAY-IN-BOUNDS-P
        Emitter.CilAssembler.RegisterFunction("ARRAY-IN-BOUNDS-P", new LispFunction(args => {
            if (args.Length < 1) throw new LispErrorException(new LispProgramError("ARRAY-IN-BOUNDS-P: too few args"));
            var arr = args[0];
            int[] dims;
            if (arr is LispVector vArr) dims = vArr.Dimensions;
            else if (arr is LispString sArr) dims = new[] { sArr.Length };
            else if (TryDotNetArray(arr, out var da)) {
                dims = new int[da.Rank];
                for (int i = 0; i < dims.Length; i++) dims[i] = da.GetLength(i);
            }
            else throw new LispErrorException(new LispTypeError("ARRAY-IN-BOUNDS-P: not an array", arr));
            int nSubs = args.Length - 1;
            if (nSubs != dims.Length)
                throw new LispErrorException(new LispProgramError(
                    $"ARRAY-IN-BOUNDS-P: wrong number of subscripts: {nSubs} for an array of rank {dims.Length}"));
            for (int i = 0; i < dims.Length; i++)
            {
                if (args[i + 1] is not Fixnum && args[i + 1] is not Bignum)
                    throw new LispErrorException(new LispTypeError("ARRAY-IN-BOUNDS-P: subscript must be an integer",
                        args[i + 1], Startup.Sym("INTEGER")));
                // Bignum index is always out of bounds
                if (args[i + 1] is Bignum) return Nil.Instance;
                long sub = ((Fixnum)args[i + 1]).Value;
                if (sub < 0 || sub >= dims[i]) return Nil.Instance;
            }
            return T.Instance;
        }));

        // Bit array operations
        Emitter.CilAssembler.RegisterFunction("BIT-AND",   new LispFunction(args => Runtime.BitOp(args, "BIT-AND",   (a,b) => a & b)));
        Emitter.CilAssembler.RegisterFunction("BIT-IOR",   new LispFunction(args => Runtime.BitOp(args, "BIT-IOR",   (a,b) => a | b)));
        Emitter.CilAssembler.RegisterFunction("BIT-XOR",   new LispFunction(args => Runtime.BitOp(args, "BIT-XOR",   (a,b) => a ^ b)));
        Emitter.CilAssembler.RegisterFunction("BIT-EQV",   new LispFunction(args => Runtime.BitOp(args, "BIT-EQV",   (a,b) => ~(a ^ b))));
        Emitter.CilAssembler.RegisterFunction("BIT-NAND",  new LispFunction(args => Runtime.BitOp(args, "BIT-NAND",  (a,b) => ~(a & b))));
        Emitter.CilAssembler.RegisterFunction("BIT-NOR",   new LispFunction(args => Runtime.BitOp(args, "BIT-NOR",   (a,b) => ~(a | b))));
        Emitter.CilAssembler.RegisterFunction("BIT-ANDC1", new LispFunction(args => Runtime.BitOp(args, "BIT-ANDC1", (a,b) => (~a) & b)));
        Emitter.CilAssembler.RegisterFunction("BIT-ANDC2", new LispFunction(args => Runtime.BitOp(args, "BIT-ANDC2", (a,b) => a & (~b))));
        Emitter.CilAssembler.RegisterFunction("BIT-ORC1",  new LispFunction(args => Runtime.BitOp(args, "BIT-ORC1",  (a,b) => (~a) | b)));
        Emitter.CilAssembler.RegisterFunction("BIT-ORC2",  new LispFunction(args => Runtime.BitOp(args, "BIT-ORC2",  (a,b) => a | (~b))));
        Emitter.CilAssembler.RegisterFunction("BIT-NOT",   new LispFunction(args => Runtime.BitOpUnary(args, "BIT-NOT", a => ~a)));

        // (SETF AREF) / (SETF BIT) / (SETF SBIT) as function objects for apply
        Emitter.CilAssembler.RegisterFunction("(SETF AREF)", new LispFunction(args => {
            // Convention: (new-value array subscript1 subscript2 ...)
            if (args.Length < 2)
                throw new LispErrorException(new LispProgramError("(SETF AREF): requires value and array"));
            var value = args[0]; var array = args[1];
            // Reorder to ArefSetMulti convention: (array idx1 ... value)
            var reordered = new LispObject[args.Length];
            reordered[0] = array;
            for (int i = 0; i < args.Length - 2; i++) reordered[i + 1] = args[i + 2];
            reordered[args.Length - 1] = value;
            return Runtime.ArefSetMulti(reordered);
        }));
        Emitter.CilAssembler.RegisterFunction("(SETF BIT)", new LispFunction(args => {
            // Convention: (new-value bit-vector index)
            if (args.Length != 3)
                throw new LispErrorException(new LispProgramError("(SETF BIT): requires 3 args"));
            return Runtime.ArefSet(args[1], args[2], args[0]);
        }));
        Emitter.CilAssembler.RegisterFunction("(SETF SBIT)", new LispFunction(args => {
            if (args.Length != 3)
                throw new LispErrorException(new LispProgramError("(SETF SBIT): requires 3 args"));
            return Runtime.ArefSet(args[1], args[2], args[0]);
        }));

        // Hash-table accessors
        Startup.RegisterUnary("HASH-TABLE-P", Runtime.Hash_table_p);
        // HASH-TABLE-PAIRS is a compiler intrinsic (inlined when compiled), but the
        // LOOP hash-iteration expansion emits a literal (hash-table-pairs ht) call,
        // which the tree-walk interpreter must be able to funcall. Register it so
        // emit-free eval of LOOP ... being the hash-keys/values works.
        Startup.RegisterUnary("HASH-TABLE-PAIRS", Runtime.HashTablePairs);
        Startup.RegisterUnary("HASH-TABLE-FLAT", Runtime.HashTableFlat);
        Startup.RegisterUnary("%HASH-WALK-BEGIN", Runtime.HashWalkBegin);
        Startup.RegisterUnary("%HASH-WALK-NEXT", Runtime.HashWalkNext);
        Startup.RegisterUnary("%HASH-WALK-KEY", Runtime.HashWalkKey);
        Startup.RegisterUnary("%HASH-WALK-VALUE", Runtime.HashWalkValue);
        Startup.RegisterUnary("%HASH-WALK-END", Runtime.HashWalkEnd);
        Startup.RegisterUnary("HASH-TABLE-COUNT", obj =>
            obj is LispHashTable ht ? Fixnum.Make(ht.Count)
            : throw new LispErrorException(new LispTypeError("HASH-TABLE-COUNT: not a hash-table", obj, Startup.Sym("HASH-TABLE"))));
        Startup.RegisterUnary("HASH-TABLE-SIZE", obj =>
            obj is LispHashTable ht2 ? Fixnum.Make(Math.Max(ht2.Count, ht2.DeclaredSize >= 0 ? ht2.DeclaredSize : 16))
            : throw new LispErrorException(new LispTypeError("HASH-TABLE-SIZE: not a hash-table", obj, Startup.Sym("HASH-TABLE"))));
        Startup.RegisterUnary("HASH-TABLE-TEST", obj =>
            obj is LispHashTable ht3 ? ht3.TestDesignator
            : throw new LispErrorException(new LispTypeError("HASH-TABLE-TEST: not a hash-table", obj, Startup.Sym("HASH-TABLE"))));
        // SBCL extension: hash-table-weakness returns the weakness keyword
        // (:key, :value, :key-and-value, :key-or-value) or NIL for strong tables.
        System.Func<LispObject, LispObject> htWeakness = obj =>
            obj is LispHashTable htw
                ? (htw.Weakness == null ? Nil.Instance
                   : (LispObject)Startup.Keyword(htw.Weakness.TrimStart(':')))
                : throw new LispErrorException(new LispTypeError("HASH-TABLE-WEAKNESS: not a hash-table", obj, Startup.Sym("HASH-TABLE")));
        Startup.RegisterUnary("HASH-TABLE-WEAKNESS", htWeakness);
        // DOTCL-package alias so trivial-garbage's hash-table-weakness (which
        // re-exports the same name from its own package) can delegate without
        // shadowing/recursing on the bare operator.
        {
            var f = new LispFunction(a => a.Length == 1
                ? htWeakness(a[0])
                : throw new LispErrorException(new LispProgramError("HASH-TABLE-WEAKNESS: wrong number of arguments")),
                "DOTCL:HASH-TABLE-WEAKNESS");
            var (sym, _) = Startup.DotclPkg.Intern("HASH-TABLE-WEAKNESS");
            Startup.DotclPkg.Export(sym);
            sym.Function = f;
            Emitter.CilAssembler.RegisterFunction("DOTCL:HASH-TABLE-WEAKNESS", f);
        }
        Startup.RegisterUnary("HASH-TABLE-REHASH-SIZE", obj =>
            obj is LispHashTable rht ? rht.RehashSize
            : throw new LispErrorException(new LispTypeError("HASH-TABLE-REHASH-SIZE: not a hash-table", obj, Startup.Sym("HASH-TABLE"))));
        Startup.RegisterUnary("HASH-TABLE-REHASH-THRESHOLD", obj =>
            obj is LispHashTable rht ? rht.RehashThreshold
            : throw new LispErrorException(new LispTypeError("HASH-TABLE-REHASH-THRESHOLD: not a hash-table", obj, Startup.Sym("HASH-TABLE"))));

        // SXHASH, CLRHASH
        Startup.RegisterUnary("SXHASH", Runtime.Sxhash);
        Startup.RegisterUnary("CLRHASH", Runtime.Clrhash);

        // GETF, %PUTF
        // GETF: two- and three-argument direct entries. (getf plist key) is the
        // shape nearly every call has, and it was building an args array for the
        // variadic entry to walk before doing anything.
        var getfFn = new LispFunction(args => {
            Runtime.CheckArityMin("GETF", args, 2);
            Runtime.CheckArityMax("GETF", args, 3);
            return Runtime.Getf(args[0], args[1], args.Length > 2 ? args[2] : Nil.Instance);
        });
        getfFn.SetDirectDelegate((Func<LispObject, LispObject, LispObject>)Runtime.Getf);
        getfFn.SetDirectDelegate((Func<LispObject, LispObject, LispObject, LispObject>)Runtime.Getf);
        Emitter.CilAssembler.RegisterFunction("GETF", getfFn);
        Emitter.CilAssembler.RegisterFunction("%PUTF",
            new LispFunction(args => Runtime.Putf(args[0], args[1], args[2])));

        // GET, (SETF GET)
        Emitter.CilAssembler.RegisterFunction("GET",
            new LispFunction(args => {
                Runtime.CheckArityMin("GET", args, 2);
                Runtime.CheckArityMax("GET", args, 3);
                var sym = Runtime.GetSymbol(args[0], "GET");
                return Runtime.Getf(sym.Plist, args[1], args.Length > 2 ? args[2] : Nil.Instance);
            }));
        Emitter.CilAssembler.RegisterFunction("(SETF GET)", new LispFunction(args => {
            if (args.Length != 3)
                throw new LispErrorException(new LispProgramError("(SETF GET): expected 3 arguments (value sym indicator)"));
            var sym = Runtime.GetSymbol(args[1], "(SETF GET)");
            sym.Plist = Runtime.Putf(sym.Plist, args[2], args[0]);
            return args[0];
        }));

        // REMPROP
        Emitter.CilAssembler.RegisterFunction("REMPROP",
            new LispFunction(args => {
                Runtime.CheckArityExact("REMPROP", args, 2);
                var sym = Runtime.GetSymbol(args[0], "REMPROP");
                var indicator = args[1];
                bool found = false;
                LispObject result = Nil.Instance;
                LispObject? tail = sym.Plist;
                Cons? prev = null;
                while (tail is Cons pair && pair.Cdr is Cons vpair)
                {
                    if (Runtime.IsTrueEq(pair.Car, indicator))
                    {
                        found = true;
                        if (prev == null) sym.Plist = vpair.Cdr;
                        else prev.Cdr = vpair.Cdr;
                        break;
                    }
                    prev = vpair;
                    tail = vpair.Cdr;
                }
                return found ? T.Instance : Nil.Instance;
            }));

        // CHAR, SCHAR
        Startup.RegisterBinary("CHAR", Runtime.CharAccess);
        Startup.RegisterBinary("SCHAR", Runtime.CharAccess);

        // %SET-CHAR / %SET-ELT: the lowering (setf char) / (setf elt) expand to.
        // compile-expr recognises both by SYMBOL-NAME and emits the direct call;
        // these bindings exist so the tree-walk interpreter, which resolves an
        // operator through SYMBOL-FUNCTION, can evaluate the same expansion.
        Startup.RegisterTernary("%SET-CHAR", Runtime.SetChar);
        Startup.RegisterUnary("%CHECK-SBIT", Runtime.CheckSimpleBitArray);
        Startup.RegisterTernary("%SET-ELT", Runtime.SetElt);
        Startup.RegisterTernary("%MAP1-FAST", Runtime.Map1Fast);
        Startup.RegisterUnary("%INTEGER-EVENP", Runtime.IntegerEvenp);

        // %SET-SUBSEQ (setf subseq)
        Emitter.CilAssembler.RegisterFunction("%SET-SUBSEQ",
            new LispFunction(args => {
                // args: target start end source
                var target = args[0];
                int start = Runtime.ClampIndex(((Fixnum)args[1]).Value);
                int end;
                if (args[2] is Nil) end = -1;
                else if (args[2] is Fixnum fe && fe.Value >= 0) end = Runtime.ClampIndex(fe.Value);
                else if (args[2] is Bignum eb && eb.Value.Sign > 0) end = int.MaxValue;
                else throw new LispErrorException(new LispTypeError(
                    "(SETF SUBSEQ): the end is not a valid bounding index", args[2], Startup.Sym("INTEGER")));
                var source = args[3];
                ReplaceCore(target, source, start, end, 0, -1);
                return source;
            }));

        // MAKE-ARRAY, ADJUST-ARRAY
        // MAKE-ARRAY. Direct entries for the shapes real code writes: a bare
        // dimension, and one or two keyword pairs. Without them the call built an
        // argument array before MAKE-ARRAY even looked at its dimension.
        var makeArrayFn = new LispFunction(
            args => { Runtime.CheckArityMin("MAKE-ARRAY", args, 1); return Runtime.MakeArray(args); });
        makeArrayFn.SetDirectDelegate((Func<LispObject, LispObject>)Runtime.MakeArray1);
        makeArrayFn.SetDirectDelegate(
            (Func<LispObject, LispObject, LispObject, LispObject>)Runtime.MakeArray3);
        Emitter.CilAssembler.RegisterFunction("MAKE-ARRAY", makeArrayFn);
        Emitter.CilAssembler.RegisterFunction("ADJUST-ARRAY",
            new LispFunction(args => Runtime.AdjustArray(args)));
    }


}

/// <summary>The membership index of a set operation over a long list: the keys of the list under EQL, EQUAL or
/// EQUALP (the comparers a hash table of that test uses).</summary>
public sealed class LispSetIndex : LispObject
{
    internal readonly HashSet<LispObject> Keys;

    public LispSetIndex(string test, int capacity)
    {
        var comparer = LispHashTable.SetComparer(test);
#if NETSTANDARD2_0
        Keys = new HashSet<LispObject>(comparer);
#else
        Keys = new HashSet<LispObject>(capacity, comparer);
#endif
    }

    public override string ToString() => "#<SET-INDEX>";
}

public static partial class Runtime
{
    private static Symbol? s_dbAllowOtherKeys;
    private static Symbol DbAllowOtherKeysKey => s_dbAllowOtherKeys ??= Startup.Keyword("ALLOW-OTHER-KEYS");

    /// <summary>The tail of the keyword argument list PLIST that starts at the first occurrence of KEY
    /// (the cons holding the key), or NIL: what a destructuring &amp;KEY looks the value of a key up in.</summary>
    public static LispObject DbKeyFind(LispObject key, LispObject plist)
    {
        for (var p = plist; p is Cons c;)
        {
            if (ReferenceEquals(c.Car, key)) return c;
            p = c.Cdr is Cons c2 ? c2.Cdr : Nil.Instance;
        }
        return Nil.Instance;
    }

    /// <summary>T when the keyword argument list TAIL is well formed (an even number of elements, symbols
    /// for keys unless other keys are allowed) and holds no key outside ALLOWED, unless other keys are
    /// allowed: ALLOW-OTHER-KEYS-P is true, or the leftmost :ALLOW-OTHER-KEYS in TAIL has a true value.
    /// NIL otherwise: the caller then runs the slow checks, which signal the PROGRAM-ERROR.</summary>
    public static LispObject DbKeyOk(LispObject tail, LispObject allowed, LispObject allowOtherKeysP)
    {
        bool aok = IsTruthy(allowOtherKeysP);
        if (!aok)
        {
            for (var p = tail; p is Cons c;)
            {
                if (ReferenceEquals(c.Car, DbAllowOtherKeysKey)) { aok = c.Cdr is Cons v && IsTruthy(v.Car); break; }
                p = c.Cdr is Cons c2 ? c2.Cdr : Nil.Instance;
            }
        }
        for (var a = tail; a is not Nil;)
        {
            if (a is not Cons c || c.Cdr is not Cons c2) return Nil.Instance;
            if (!aok && !(c.Car is Symbol || c.Car is T || c.Car is Nil)) return Nil.Instance;
            a = c2.Cdr;
        }
        if (aok) return T.Instance;
        for (var p = tail; p is Cons c;)
        {
            var key = c.Car;
            if (!ReferenceEquals(key, DbAllowOtherKeysKey))
            {
                bool known = false;
                for (var m = allowed; m is Cons mc; m = mc.Cdr)
                    if (ReferenceEquals(mc.Car, key)) { known = true; break; }
                if (!known) return Nil.Instance;
            }
            p = c.Cdr is Cons c2 ? c2.Cdr : Nil.Instance;
        }
        return T.Instance;
    }
}

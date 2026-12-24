using System.Runtime.CompilerServices;

namespace DotCL;

public static partial class Runtime
{
    // --- Arithmetic (backward compat + number tower) ---

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static LispObject Add(LispObject a, LispObject b)
    {
        if (a is Fixnum fa && b is Fixnum fb)
        {
            long va = fa.Value, vb = fb.Value, r = unchecked(va + vb);
            if (((va ^ r) & (vb ^ r)) >= 0) return Fixnum.Make(r);
        }
        return AddNonFixnum(a, b);
    }

    /// <summary>The numerator and denominator of X when X is a fixnum or a ratio whose parts all
    /// fit in 31 bits, so that sums and products of two such parts fit in a long.</summary>
    private static bool SmallRationalParts(LispObject x, out long n, out long d)
    {
        if (x is Fixnum f && f.Value >= int.MinValue && f.Value <= int.MaxValue)
        { n = f.Value; d = 1; return true; }
        if (x is Ratio r && r.Numerator.GetBitLength() <= 31 && r.Denominator.GetBitLength() <= 31)
        { n = (long)r.Numerator; d = (long)r.Denominator; return true; }
        n = 0; d = 1; return false;
    }

    /// <summary>A + - * / on two rationals, at least one a ratio, that are small enough to
    /// be computed in a long: the BigInteger form of these (a GCD over BigIntegers and a
    /// Ratio built from them) was the whole cost of a mixed rational / float workload.
    /// OP is '+', '-', '*' or '/'. False when an operand is too large or the divisor is zero,
    /// and the general path answers (or signals).</summary>
    private static bool TrySmallRational(LispObject a, LispObject b, char op, out LispObject result)
    {
        result = null!;
        if (a is Number sa && b is Number sb) { var fast = SmallRational.Op(sa, sb, op); if (fast != null) { result = fast; return true; } }
        if (!SmallRationalParts(a, out long n1, out long d1) || !SmallRationalParts(b, out long n2, out long d2))
            return false;
        long n, d;
        switch (op)
        {
            case '+': n = n1 * d2 + n2 * d1; d = d1 * d2; break;
            case '-': n = n1 * d2 - n2 * d1; d = d1 * d2; break;
            case '*': n = n1 * n2; d = d1 * d2; break;
            default:
                if (n2 == 0) return false;
                n = n1 * d2; d = d1 * n2; break;
        }
        if (d < 0) { n = -n; d = -d; }
        if (n == 0) { result = Fixnum.Make(0); return true; }
        ulong x = (ulong)System.Math.Abs(n), y = (ulong)d;
        while (y != 0) { ulong t = x % y; x = y; y = t; }
        long g = (long)x;
        if (g != 1) { n /= g; d /= g; }
        result = d == 1 ? Fixnum.Make(n) : Ratio.MakeReduced(n, d);
        return true;
    }

    [MethodImpl(MethodImplOptions.NoInlining)]
    private static LispObject AddNonFixnum(LispObject a, LispObject b)
    {
        if (a is Fixnum fa && b is Fixnum fb)
            return Bignum.MakeInteger(new System.Numerics.BigInteger(fa.Value) + fb.Value);
        if (a is DoubleFloat da && b is DoubleFloat db)
            return new DoubleFloat(da.Value + db.Value);
        // A fixnum with a double: the fixnum is exact as a double up to 2^53.
        if (a is Fixnum mfa && b is DoubleFloat mdb && mfa.Value >= -(1L << 53) && mfa.Value <= (1L << 53))
            return new DoubleFloat((double)mfa.Value + mdb.Value);
        if (a is DoubleFloat mda && b is Fixnum mfb && mfb.Value >= -(1L << 53) && mfb.Value <= (1L << 53))
            return new DoubleFloat(mda.Value + (double)mfb.Value);
        if (a is SingleFloat sfa && b is SingleFloat sfb)
            return new SingleFloat(sfa.Value + sfb.Value);
        if (a is Bignum or Fixnum && b is Bignum or Fixnum)
            return Arithmetic.AddIntegers(a, b);
        return AddSlow(a, b);
    }

    [MethodImpl(MethodImplOptions.NoInlining)]
    private static LispObject AddSlow(LispObject a, LispObject b)
    {
        if ((a is Ratio || b is Ratio) && TrySmallRational(a, b, '+', out var small)) return small;
        if (a is DoubleComplex ca && b is DoubleComplex cb)
            return new DoubleComplex(ca.RealValue + cb.RealValue, ca.ImagValue + cb.ImagValue);
        return Arithmetic.Add(AsNumber("+", a), AsNumber("+", b));
    }

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static LispObject Subtract(LispObject a, LispObject b)
    {
        if (a is Fixnum fa && b is Fixnum fb)
        {
            long va = fa.Value, vb = fb.Value, r = unchecked(va - vb);
            if (((va ^ vb) & (va ^ r)) >= 0) return Fixnum.Make(r);
        }
        return SubtractNonFixnum(a, b);
    }

    [MethodImpl(MethodImplOptions.NoInlining)]
    private static LispObject SubtractNonFixnum(LispObject a, LispObject b)
    {
        if (a is Fixnum fa && b is Fixnum fb)
            return Bignum.MakeInteger(new System.Numerics.BigInteger(fa.Value) - fb.Value);
        if (a is DoubleFloat da && b is DoubleFloat db)
            return new DoubleFloat(da.Value - db.Value);
        // A fixnum with a double: the fixnum is exact as a double up to 2^53.
        if (a is Fixnum mfa && b is DoubleFloat mdb && mfa.Value >= -(1L << 53) && mfa.Value <= (1L << 53))
            return new DoubleFloat((double)mfa.Value - mdb.Value);
        if (a is DoubleFloat mda && b is Fixnum mfb && mfb.Value >= -(1L << 53) && mfb.Value <= (1L << 53))
            return new DoubleFloat(mda.Value - (double)mfb.Value);
        if (a is SingleFloat sfa && b is SingleFloat sfb)
            return new SingleFloat(sfa.Value - sfb.Value);
        if (a is Bignum or Fixnum && b is Bignum or Fixnum)
            return Arithmetic.SubtractIntegers(a, b);
        return SubtractSlow(a, b);
    }

    [MethodImpl(MethodImplOptions.NoInlining)]
    private static LispObject SubtractSlow(LispObject a, LispObject b)
    {
        if ((a is Ratio || b is Ratio) && TrySmallRational(a, b, '-', out var small)) return small;
        if (a is DoubleComplex ca && b is DoubleComplex cb)
            return new DoubleComplex(ca.RealValue - cb.RealValue, ca.ImagValue - cb.ImagValue);
        return Arithmetic.Subtract(AsNumber("-", a), AsNumber("-", b));
    }

    /// <summary>Unary negate (- x). Must use Arithmetic.Negate (IEEE sign flip) rather
    /// than Subtract(0, x): 0.0 - 0.0 = +0.0 would flush -0.0, breaking conjugate/eql.</summary>
    public static LispObject Negate(LispObject a) => Arithmetic.Negate(AsNumber("-", a));

    /// <summary>Fast path for (1+ x): avoids creating Fixnum(1) and second type check.</summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static LispObject Increment(LispObject a)
    {
        if (a is Fixnum fa && fa.Value < long.MaxValue) return Fixnum.Make(fa.Value + 1);
        return IncrementNonFixnum(a);
    }

    [MethodImpl(MethodImplOptions.NoInlining)]
    private static LispObject IncrementNonFixnum(LispObject a)
    {
        if (a is Fixnum fa)
            return Bignum.MakeInteger(new System.Numerics.BigInteger(fa.Value) + 1);
        if (a is Ratio { IsSmall: true } sr && sr.NumL <= long.MaxValue - sr.DenL) return Ratio.MakeSmall(sr.NumL + sr.DenL, sr.DenL);
        if (a is Ratio r) return Ratio.MakeReduced(r.Numerator + r.Denominator, r.Denominator);
        return Arithmetic.Add(AsNumber("+", a), Fixnum.Make(1));
    }

    /// <summary>Fast path for (1- x): avoids creating Fixnum(1) and second type check.</summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static LispObject Decrement(LispObject a)
    {
        if (a is Fixnum fa && fa.Value > long.MinValue) return Fixnum.Make(fa.Value - 1);
        return DecrementNonFixnum(a);
    }

    [MethodImpl(MethodImplOptions.NoInlining)]
    private static LispObject DecrementNonFixnum(LispObject a)
    {
        if (a is Fixnum fa)
            return Bignum.MakeInteger(new System.Numerics.BigInteger(fa.Value) - 1);
        if (a is Ratio { IsSmall: true } sr && sr.NumL >= long.MinValue + sr.DenL) return Ratio.MakeSmall(sr.NumL - sr.DenL, sr.DenL);
        if (a is Ratio r) return Ratio.MakeReduced(r.Numerator - r.Denominator, r.Denominator);
        return Arithmetic.Subtract(AsNumber("-", a), Fixnum.Make(1));
    }

    /// <summary>Checked fixnum multiply: returns Fixnum or Bignum.</summary>
    public static LispObject MultiplyFixnum(long a, long b)
    {
        long hi = Compat.BigMul(a, b, out long lo);
        if (hi == (lo >> 63))
            return Fixnum.Make(lo);
        return Bignum.MakeInteger(new System.Numerics.BigInteger(a) * b);
    }

    /// <summary>
    /// Add two int64s, promoting to Bignum on signed overflow. Mirrors
    /// MultiplyFixnum so the fixnum fast path for + can't silently wrap. Marked
    /// AggressiveInlining: the JIT inlines the add + overflow branch, keeping the
    /// non-overflowing common case as straight-line code with a cold promote path.
    /// </summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static LispObject AddFixnum(long a, long b)
    {
        long r = unchecked(a + b);
        // Signed overflow iff a,b share a sign that differs from the result's.
        if (((a ^ r) & (b ^ r)) < 0)
            return Bignum.MakeInteger((System.Numerics.BigInteger)a + b);
        return Fixnum.Make(r);
    }

    // --- Raw int64 arithmetic for a slot that is declared to hold a fixnum ---
    //
    // A local declared FIXNUM lives in an Int64 slot, so a result that no longer
    // fits has nowhere to go: the assignment is a declaration violation and must
    // be reported. What the compiler used to emit instead was "box both operands,
    // call the generic promoting Add, unbox the result" -- two allocations and a
    // generic dispatch per operation, on the hottest shape there is
    // ((setq acc (+ acc x)) inside a loop). The range proof that gates the raw
    // path cannot help here: FIXNUM + FIXNUM spans one bit more than int64, so it
    // never proves, however the program is written.
    //
    // These do the same job with the operands and the result staying raw, and
    // signal where the unbox used to (an InvalidCast surfaced as a PROGRAM-ERROR,
    // which said nothing about the declaration).

    // --- Float format introspection ---
    //
    // These take a FLOAT, not a real: an integer has no format to report on, and
    // answering for one hid the fact that they were reporting a double's format
    // for every argument.

    static double FloatArgValue(string who, LispObject o) => o switch
    {
        SingleFloat sf => sf.Value,
        DoubleFloat df => df.Value,
        _ => throw new LispErrorException(new LispTypeError(
                 $"{who}: argument is not a float", o, Startup.Sym("FLOAT")))
    };

    static int FloatFormatDigits(string who, LispObject o) => o switch
    {
        SingleFloat => 24,
        DoubleFloat => 53,
        _ => throw new LispErrorException(new LispTypeError(
                 $"{who}: argument is not a float", o, Startup.Sym("FLOAT")))
    };

    /// <summary>
    /// Digits actually carried by this value. A denormal has no implicit leading
    /// one and its stored significand starts with zeros, which are not digits of
    /// the number: the smallest denormal carries exactly one.
    /// </summary>
    static int FloatValuePrecision(LispObject o)
    {
        if (o is SingleFloat sf)
        {
            if (sf.Value == 0.0f) return 0;
            // SingleToInt32Bits is absent from netstandard2.0 (the emit-free
            // target); GetBytes+ToInt32 is the same reinterpret.
            int bits = BitConverter.ToInt32(BitConverter.GetBytes(sf.Value), 0);
            return ((bits >> 23) & 0xFF) != 0 ? 24 : BitLength(bits & 0x7FFFFF);
        }
        if (o is DoubleFloat df)
        {
            if (df.Value == 0.0) return 0;
            long bits = BitConverter.DoubleToInt64Bits(df.Value);
            return ((bits >> 52) & 0x7FF) != 0 ? 53 : BitLength(bits & 0xFFFFFFFFFFFFFL);
        }
        throw new LispErrorException(new LispTypeError(
            "FLOAT-PRECISION: argument is not a float", o, Startup.Sym("FLOAT")));
    }

    static int BitLength(long m)
    {
        int n = 0;
        while (m != 0) { n++; m >>= 1; }
        return n;
    }

    static LispErrorException DeclaredFixnumOverflow(System.Numerics.BigInteger value)
        => new LispErrorException(new LispTypeError(
            $"result {value} does not fit the declared FIXNUM type",
            Bignum.MakeInteger(value), Startup.Sym("FIXNUM")));

    static LispErrorException DeclaredDoubleSqrtOfNegative(double value)
        => new LispErrorException(new LispTypeError(
            $"(SQRT {value}) is a COMPLEX, not the declared DOUBLE-FLOAT",
            new DoubleFloat(value), Startup.Sym("DOUBLE-FLOAT")));

    /// <summary>
    /// SQRT of a double where the program has declared the result a
    /// DOUBLE-FLOAT. The square root of a negative double is a COMPLEX, so on
    /// that input the declaration is false, and a violated declaration reports
    /// as the TYPE-ERROR it is rather than handing back the NaN Math.Sqrt
    /// returns -- a NaN would travel silently through the rest of the
    /// computation. This is the same treatment a declared FIXNUM that overflows
    /// gets, and like that one it applies from (safety 1) up: at (safety 0) the
    /// compiler emits Math.Sqrt directly and a violation is undefined.
    /// </summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static double SqrtDoubleChecked(double x)
    {
        if (x < 0.0) throw DeclaredDoubleSqrtOfNegative(x);
        return System.Math.Sqrt(x);
    }

    static LispErrorException DeclaredDoubleLogOfNegative(double value)
        => new LispErrorException(new LispTypeError(
            $"(LOG {value}) is a COMPLEX, not the declared DOUBLE-FLOAT",
            new DoubleFloat(value), Startup.Sym("DOUBLE-FLOAT")));

    /// <summary>
    /// LOG of a double where the program has declared the result a
    /// DOUBLE-FLOAT: the SqrtDoubleChecked of LOG. A negative argument, whose
    /// logarithm is a COMPLEX, means the declaration is false and signals a
    /// TYPE-ERROR. Zero signals DIVISION-BY-ZERO and NaN gives NaN, as the
    /// generic LOG does.
    /// </summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static double LogDoubleChecked(double x)
    {
        if (x < 0.0) throw DeclaredDoubleLogOfNegative(x);
        return LogDouble(x);
    }

    /// <summary>LogDoubleChecked at (safety 0), where the declaration is
    /// trusted: no test for a negative argument, but zero still signals
    /// DIVISION-BY-ZERO as the generic LOG does, since that is not a
    /// violation of the declaration.</summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static double LogDouble(double x) => System.Math.Log(x);

    // The same functions with a boxed result, for a raw declared argument.
    public static LispObject SqrtDoubleBoxed(double x)
        => x < 0.0 ? new DoubleComplex(0.0, System.Math.Sqrt(-x))
                   : new DoubleFloat(System.Math.Sqrt(x));

    public static LispObject SqrtSingleBoxed(float x)
        => x < 0.0f
            ? Arithmetic.MakeComplexPublic(new SingleFloat(0.0f),
                                           new SingleFloat((float)System.Math.Sqrt(-(double)x)))
            : new SingleFloat((float)System.Math.Sqrt(x));

    public static LispObject LogBoxedDouble(double x)
        => x < 0.0 ? new DoubleComplex(System.Math.Log(-x), System.Math.PI)
                   : new DoubleFloat(System.Math.Log(x));

    public static LispObject LogBoxedSingle(float x)
        => x < 0.0f
            ? new BoxedComplex(new SingleFloat((float)System.Math.Log(-(double)x)),
                               new SingleFloat((float)System.Math.PI))
            : new SingleFloat((float)System.Math.Log(x));

    private static System.Numerics.Complex LogOfNegativeAware(double x)
        => x < 0.0 ? new System.Numerics.Complex(System.Math.Log(-x), System.Math.PI)
                   : new System.Numerics.Complex(System.Math.Log(x), 0.0);

    public static LispObject Log2BoxedDouble(double x, double b)
    {
        if (b == 0.0) return new DoubleFloat(0.0);
        if (b == 1.0) throw DivisionByZero("LOG", new LispObject[] { new DoubleFloat(x), new DoubleFloat(b) });
        if (x < 0.0 || b < 0.0)
        {
            var q = LogOfNegativeAware(x) / LogOfNegativeAware(b);
            return new DoubleComplex(q.Real, q.Imaginary);
        }
        return new DoubleFloat(System.Math.Log(x, b));
    }

    public static LispObject Log2BoxedSingle(float x, float b)
    {
        if (b == 0.0f) return new SingleFloat(0.0f);
        if (b == 1.0f) throw DivisionByZero("LOG", new LispObject[] { new SingleFloat(x), new SingleFloat(b) });
        if (x < 0.0f || b < 0.0f)
        {
            var q = LogOfNegativeAware(x) / LogOfNegativeAware(b);
            return new BoxedComplex(new SingleFloat((float)q.Real), new SingleFloat((float)q.Imaginary));
        }
        return new SingleFloat((float)System.Math.Log(x, b));
    }

    public static LispObject Atan2DoubleBoxed(double y, double x)
        => new DoubleFloat(System.Math.Atan2(y, x));

    public static LispObject Atan2SingleBoxed(float y, float x)
        => new SingleFloat((float)System.Math.Atan2(y, x));

    /// <summary>
    /// EXP of a raw double, for the compiler's double lane. Signals
    /// FLOATING-POINT-OVERFLOW where the generic EXP does: a finite argument
    /// whose result is infinite. Underflow gives 0.0, as there.
    /// </summary>
    public static double ExpDouble(double x)
    {
        double r = System.Math.Exp(x);
        if (double.IsInfinity(r) && !double.IsInfinity(x))
            throw FloatingPointOverflow("EXP", new DoubleFloat(x));
        return r;
    }


    /// <summary>A + B for a raw double A and an object B, as a raw double: a double-float or a
    /// fixnum of at most 2^53 in magnitude is added without boxing; anything else takes the generic
    /// Add and the checked unbox (a non-double result is the declaration's type error).</summary>
    public static double AddDoubleObj(double a, LispObject b)
    {
        if (b is DoubleFloat d) return a + d.Value;
        if (b is Fixnum f && f.Value >= -(1L << 53) && f.Value <= (1L << 53)) return a + (double)f.Value;
        return UnboxDoubleChecked(Add(new DoubleFloat(a), b));
    }

    /// <summary>A - B, see AddDoubleObj.</summary>
    public static double SubtractDoubleObj(double a, LispObject b)
    {
        if (b is DoubleFloat d) return a - d.Value;
        if (b is Fixnum f && f.Value >= -(1L << 53) && f.Value <= (1L << 53)) return a - (double)f.Value;
        return UnboxDoubleChecked(Subtract(new DoubleFloat(a), b));
    }

    /// <summary>A * B, see AddDoubleObj.</summary>
    public static double MultiplyDoubleObj(double a, LispObject b)
    {
        if (b is DoubleFloat d) return a * d.Value;
        if (b is Fixnum f && f.Value >= -(1L << 53) && f.Value <= (1L << 53)) return a * (double)f.Value;
        return UnboxDoubleChecked(Multiply(new DoubleFloat(a), b));
    }
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static long AddFixnumChecked(long a, long b)
    {
        long r = unchecked(a + b);
        if (((a ^ r) & (b ^ r)) < 0)
            throw DeclaredFixnumOverflow((System.Numerics.BigInteger)a + b);
        return r;
    }

    /// <summary>AddFixnumChecked for a B known not to be negative: the sum
    /// overflowed exactly when it came out below A.</summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static long AddFixnumCheckedNonNeg(long a, long b)
    {
        long r = unchecked(a + b);
        if (r < a)
            throw DeclaredFixnumOverflow((System.Numerics.BigInteger)a + b);
        return r;
    }

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static long SubtractFixnumChecked(long a, long b)
    {
        long r = unchecked(a - b);
        if (((a ^ b) & (a ^ r)) < 0)
            throw DeclaredFixnumOverflow((System.Numerics.BigInteger)a - b);
        return r;
    }

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static long MultiplyFixnumChecked(long a, long b)
    {
        long hi = Compat.BigMul(a, b, out long r);
        if (hi != (r >> 63))
            throw DeclaredFixnumOverflow(new System.Numerics.BigInteger(a) * b);
        return r;
    }

    // The exact result, or long.MinValue when it overflows (the caller then takes the generic path).
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static long AddOrMin(long a, long b)
    {
        long r = unchecked(a + b);
        return ((a ^ r) & (b ^ r)) < 0 ? long.MinValue : r;
    }

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static long SubtractOrMin(long a, long b)
    {
        long r = unchecked(a - b);
        return ((a ^ b) & (a ^ r)) < 0 ? long.MinValue : r;
    }

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static long MultiplyOrMin(long a, long b)
    {
        long hi = Compat.BigMul(a, b, out long r);
        return hi == (r >> 63) ? r : long.MinValue;
    }

    /// <summary>Subtract int64s, promoting to Bignum on signed overflow.</summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static LispObject SubtractFixnum(long a, long b)
    {
        long r = unchecked(a - b);
        // Signed overflow iff a,b differ in sign and the result's sign differs from a.
        if (((a ^ b) & (a ^ r)) < 0)
            return Bignum.MakeInteger((System.Numerics.BigInteger)a - b);
        return Fixnum.Make(r);
    }

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static LispObject Multiply(LispObject a, LispObject b)
    {
        if (a is Fixnum fa && b is Fixnum fb)
        {
            long hi = Compat.BigMul(fa.Value, fb.Value, out long result);
            if (hi == (result >> 63)) return Fixnum.Make(result);
        }
        return MultiplyNonFixnum(a, b);
    }

    [MethodImpl(MethodImplOptions.NoInlining)]
    private static LispObject MultiplyNonFixnum(LispObject a, LispObject b)
    {
        if (a is Fixnum fa && b is Fixnum fb)
        {
            long va = fa.Value, vb = fb.Value;
            long hi = Compat.BigMul(va, vb, out long result);
            if (hi == (result >> 63))
                return Fixnum.Make(result);
            return Bignum.MakeInteger(new System.Numerics.BigInteger(va) * vb);
        }
        if (a is DoubleFloat da && b is DoubleFloat db)
            return new DoubleFloat(da.Value * db.Value);
        // A fixnum with a double: the fixnum is exact as a double up to 2^53.
        if (a is Fixnum mfa && b is DoubleFloat mdb && mfa.Value >= -(1L << 53) && mfa.Value <= (1L << 53))
            return new DoubleFloat((double)mfa.Value * mdb.Value);
        if (a is DoubleFloat mda && b is Fixnum mfb && mfb.Value >= -(1L << 53) && mfb.Value <= (1L << 53))
            return new DoubleFloat(mda.Value * (double)mfb.Value);
        if (a is SingleFloat sfa && b is SingleFloat sfb)
            return new SingleFloat(sfa.Value * sfb.Value);
        if (a is Bignum or Fixnum && b is Bignum or Fixnum)
            return Arithmetic.MultiplyIntegers(a, b);
        return MultiplySlow(a, b);
    }

    [MethodImpl(MethodImplOptions.NoInlining)]
    private static LispObject MultiplySlow(LispObject a, LispObject b)
    {
        if ((a is Ratio || b is Ratio) && TrySmallRational(a, b, '*', out var small)) return small;
        if (a is DoubleComplex ca && b is DoubleComplex cb)
            return new DoubleComplex(ca.RealValue * cb.RealValue - ca.ImagValue * cb.ImagValue,
                                     ca.RealValue * cb.ImagValue + ca.ImagValue * cb.RealValue);
        return Arithmetic.Multiply(AsNumber("*", a), AsNumber("*", b));
    }

    public static LispObject Divide(LispObject a, LispObject b)
    {
        if (a is Fixnum fa && b is Fixnum fb)
        {
            long bv = fb.Value;
            if (bv == 0) throw DivisionByZero("/", a, b);
            long av = fa.Value;
            if (bv == -1) return Arithmetic.Negate(fa);
            if (av % bv == 0) return Fixnum.Make(av / bv);
            if (av != long.MinValue && bv != long.MinValue)
                return FixnumRatio(av, bv);
        }
        // Float division by zero follows IEEE (an infinity, or NaN for 0.0/0.0)
        // instead of signalling. The compiled path already did: `(/ 1.0d0 0.0d0)`
        // inside a DEFUN emits a raw IL div and yields an infinity, so signalling
        // here made one expression answer two ways -- (mapcar #'/ ...) disagreed
        // with (/ ...), and the emit-free build, which has only this path,
        // disagreed with every other build. dotcl prints and reads infinities
        // (DOTCL:DOUBLE-FLOAT-POSITIVE-INFINITY), and dividing by zero is how a
        // program makes one. Rational division by zero still signals: IEEE says
        // nothing about rationals, and CLHS asks for the error.
        if (a is DoubleFloat da && b is DoubleFloat db)
            return new DoubleFloat(da.Value / db.Value);
        if (a is SingleFloat sfa && b is SingleFloat sfb)
            return new SingleFloat(sfa.Value / sfb.Value);
        if ((a is DoubleFloat || b is DoubleFloat)
            && a is Number na && b is Number nb && na is not LispComplex && nb is not LispComplex)
            // A rational too large for a double is an error, as in every other mixed operation, not an infinity.
            return new DoubleFloat(Arithmetic.ToDoubleChecked(na, "/") / Arithmetic.ToDoubleChecked(nb, "/"));
        return DivideSlow(a, b);
    }

    /// <summary>AV/BV reduced, for fixnums that do not divide evenly and are
    /// not long.MinValue (so their absolute values are longs).</summary>
    private static LispObject FixnumRatio(long av, long bv)
    {
        ulong x = (ulong)System.Math.Abs(av), y = (ulong)System.Math.Abs(bv);
        while (y != 0) { ulong r = x % y; x = y; y = r; }
        long g = (long)x;
        if (bv < 0) { av = -av; bv = -bv; }
        return Ratio.MakeReduced(av / g, bv / g);
    }

    [MethodImpl(MethodImplOptions.NoInlining)]
    private static LispObject DivideSlow(LispObject a, LispObject b)
    {
        if (b is Ratio rb && a is Fixnum { Value: 1 }) return Arithmetic.RatioReciprocal(rb);
        if ((a is Ratio || b is Ratio) && TrySmallRational(a, b, '/', out var small)) return small;
        try { return Arithmetic.Divide(AsNumber("/", a), AsNumber("/", b)); }
        catch (DivideByZeroException) { throw DivisionByZero("/", a, b); }
    }

    /// <summary>
    /// The FLOATING-POINT-OVERFLOW of an operation on finite operands whose
    /// result is infinite, with the operation and operands as DivisionByZero
    /// carries them.
    /// </summary>
    [MethodImpl(MethodImplOptions.NoInlining)]
    /// <summary>A finite double RESULT too large for the single-float it is about to become, of an operation
    /// whose argument was a bignum or a ratio (so its float contagion is single-float): FLOATING-POINT-OVERFLOW,
    /// not the infinity the narrowing would make. LIKE is the argument that decides the format.</summary>
    internal static void CheckSingleResult(double r, LispObject operand, string op, LispObject like)
    {
        if (like is DoubleFloat || double.IsInfinity(r) || double.IsNaN(r)) return;
        if ((operand is Bignum || operand is Ratio) && System.Math.Abs(r) > float.MaxValue)
            throw FloatingPointOverflow(op, operand);
    }

    internal static LispErrorException FloatingPointOverflow(string operation, params LispObject[] operands)
    {
        var op = Startup.Sym(operation);
        LispObject args = Nil.Instance;
        for (int i = operands.Length - 1; i >= 0; i--) args = new Cons(operands[i], args);
        var message = "arithmetic error FLOATING-POINT-OVERFLOW signalled\nOperation was "
            + FormatTop(new Cons(op, args), true) + ".";
        return new LispErrorException(new LispError(message)
        { ConditionTypeName = "FLOATING-POINT-OVERFLOW", OperationRef = op, OperandsRef = args });
    }

    // The entries compiled code calls at (safety 3): the plain entry, then a NaN
    // or an infinity from operands that are not signals (FloatFault).

    public static LispObject AddChecked(LispObject a, LispObject b) => CheckFault(Add(a, b), "+", a, b);
    public static LispObject SubtractChecked(LispObject a, LispObject b) => CheckFault(Subtract(a, b), "-", a, b);
    public static LispObject MultiplyChecked(LispObject a, LispObject b) => CheckFault(Multiply(a, b), "*", a, b);
    public static LispObject DivideChecked(LispObject a, LispObject b) => CheckFault(Divide(a, b), "/", a, b);
    public static LispObject CoerceChecked(LispObject x, LispObject type) => CheckFault(Coerce(x, type), "COERCE", x, type);

    public static LispObject ExptChecked(LispObject a, LispObject b)
    {
        var r = Expt(a, b);
        if (HasNaN(r) ? !HasNaN(a) && !HasNaN(b) : HasInfinity(r) && !HasInfinity(a) && !HasInfinity(b))
            throw FloatFault("EXPT", a, b, HasNaN(r), a is Number na && IsZeroNumber(na));
        return r;
    }

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    static LispObject CheckFault(LispObject r, string op, LispObject a, LispObject b)
    {
        if (r is DoubleFloat d) { if (System.Math.Abs(d.Value) <= double.MaxValue) return r; }
        else if (r is SingleFloat f) { if (System.Math.Abs(f.Value) <= float.MaxValue) return r; }
        else if (r is not LispComplex) return r;
        return CheckFaultSlow(r, op, a, b);
    }

    [MethodImpl(MethodImplOptions.NoInlining)]
    static LispObject CheckFaultSlow(LispObject r, string op, LispObject a, LispObject b)
    {
        if (HasNaN(r) ? !HasNaN(a) && !HasNaN(b) : HasInfinity(r) && !HasInfinity(a) && !HasInfinity(b))
            throw FloatFault(op, a, b, HasNaN(r), op == "/" && IsZeroDivisor(b));
        return r;
    }

    /// <summary>The condition of a float operation OP on finite / non-NaN
    /// operands whose value is a NaN (NAN) or an infinity: FLOATING-POINT-
    /// INVALID-OPERATION, DIVISION-BY-ZERO when BYZERO, else FLOATING-POINT-OVERFLOW.</summary>
    [MethodImpl(MethodImplOptions.NoInlining)]
    internal static LispErrorException FloatFault(string op, LispObject a, LispObject b, bool nan, bool byZero)
        => nan ? FloatInvalid(op, a, b)
           : byZero ? DivisionByZero(op, a, b)
           : FloatingPointOverflow(op, a, b);

    [MethodImpl(MethodImplOptions.NoInlining)]
    internal static LispErrorException FloatInvalid(string operation, params LispObject[] operands)
    {
        var op = Startup.Sym(operation);
        LispObject args = Nil.Instance;
        for (int i = operands.Length - 1; i >= 0; i--) args = new Cons(operands[i], args);
        var message = "arithmetic error FLOATING-POINT-INVALID-OPERATION signalled\nOperation was "
            + FormatTop(new Cons(op, args), true) + ".";
        return new LispErrorException(new LispError(message)
        { ConditionTypeName = "FLOATING-POINT-INVALID-OPERATION", OperationRef = op, OperandsRef = args });
    }

    internal static bool HasNaN(LispObject x) => x switch
    {
        DoubleFloat d => double.IsNaN(d.Value),
        SingleFloat s => float.IsNaN(s.Value),
        DoubleComplex dc => double.IsNaN(dc.RealValue) || double.IsNaN(dc.ImagValue),
        LispComplex c => HasNaN(c.Real) || HasNaN(c.Imaginary),
        _ => false
    };

    internal static bool HasInfinity(LispObject x) => x switch
    {
        DoubleFloat d => double.IsInfinity(d.Value),
        SingleFloat s => float.IsInfinity(s.Value),
        DoubleComplex dc => double.IsInfinity(dc.RealValue) || double.IsInfinity(dc.ImagValue),
        LispComplex c => HasInfinity(c.Real) || HasInfinity(c.Imaginary),
        _ => false
    };

    static bool IsZeroDivisor(LispObject x) => x switch
    {
        Fixnum f => f.Value == 0,
        DoubleFloat d => d.Value == 0.0,
        SingleFloat s => s.Value == 0f,
        LispComplex c => IsZeroDivisor(c.Real) && IsZeroDivisor(c.Imaginary),
        _ => false
    };

    /// <summary>The (safety 3) entry of the function NAME: its value, signalling
    /// when that is a NaN or an infinity and no argument is. An infinity is
    /// DIVISION-BY-ZERO when POLE (LOG of zero), else FLOATING-POINT-OVERFLOW.</summary>
    static LispFunction CheckedFunction(string name, bool pole)
    {
        var plain = Startup.Sym(name);
        return new LispFunction(args =>
        {
            var r = ((LispFunction)plain.Function!).Invoke(args);
            if (HasNaN(r))
            {
                foreach (var a in args) if (HasNaN(a)) return r;
                throw FloatInvalid(name, args);
            }
            if (HasInfinity(r))
            {
                foreach (var a in args) if (HasInfinity(a)) return r;
                bool byZero = pole || (name == "EXPT" && args[0] is Number b && IsZeroNumber(b));
                throw byZero ? DivisionByZero(name, args) : FloatingPointOverflow(name, args);
            }
            return r;
        }, "%" + name + "-CHECKED", -1);
    }

    internal static void RegisterOverflowCheckedFunctions()
    {
        foreach (var name in new[] { "SCALE-FLOAT", "FLOAT", "EXP", "SINH", "COSH", "SIN", "COS", "TAN", "LOG", "EXPT" })
        {
            var (sym, _) = Startup.DotclPkg.Intern("%" + name + "-CHECKED");
            sym.Function = CheckedFunction(name, name == "LOG");
        }
    }

    /// <summary>
    /// A DIVISION-BY-ZERO error that carries the operation and its operands, so
    /// ARITHMETIC-ERROR-OPERATION and ARITHMETIC-ERROR-OPERANDS answer them, and
    /// whose report names the condition type and the operation, as SBCL's does.
    /// </summary>
    internal static LispErrorException DivisionByZero(string operation, params LispObject[] operands)
    {
        var op = Startup.Sym(operation);
        LispObject args = Nil.Instance;
        for (int i = operands.Length - 1; i >= 0; i--) args = new Cons(operands[i], args);
        var message = "arithmetic error DIVISION-BY-ZERO signalled\nOperation was "
            + FormatTop(new Cons(op, args), true) + ".";
        return new LispErrorException(new LispError(message)
        { ConditionTypeName = "DIVISION-BY-ZERO", OperationRef = op, OperandsRef = args });
    }

    /// <summary>The DIVISION-BY-ZERO of FLOOR / TRUNCATE / CEILING / ROUND / MOD /
    /// REM and the F variants, with the operation and operands SBCL reports:
    /// (/ n 0) when the dividend's numerator n is a fixnum, (TRUNCATE n 0) when it
    /// is a bignum, and none when a float is involved.</summary>
    [MethodImpl(MethodImplOptions.NoInlining)]
    internal static LispErrorException QuotientByZero(LispObject a, LispObject b)
    {
        LispObject n = a is Ratio r ? Bignum.MakeInteger(r.Numerator) : a;
        if (n is Fixnum) return DivisionByZero("/", n, b);
        if (n is Bignum) return DivisionByZero("TRUNCATE", n, b);
        return new LispErrorException(new LispError("arithmetic error DIVISION-BY-ZERO signalled")
        { ConditionTypeName = "DIVISION-BY-ZERO" });
    }

    [MethodImpl(MethodImplOptions.NoInlining)]
    internal static LispErrorException QuotientByZero(long a) =>
        DivisionByZero("/", Fixnum.Make(a), Fixnum.Make(0));

    // --- Comparison (backward compat) ---

    /// <summary>Everything but NIL is true. NIL is a singleton, so this is an
    /// identity test; `is not Nil` would go through CastHelpers.IsInstanceOfClass.</summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static bool IsTruthy(LispObject obj) => !ReferenceEquals(Primary(obj), Nil.Instance);

    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static bool IsNotNil(LispObject obj) => !ReferenceEquals(obj, Nil.Instance);

    public static LispObject GreaterThan(LispObject a, LispObject b)
    {
        if (a is Fixnum fa && b is Fixnum fb)
            return fa.Value > fb.Value ? T.Instance : Nil.Instance;
        if (TryCompareBignum(a, b, out int vc)) return vc > 0 ? T.Instance : Nil.Instance;
        if (a is DoubleFloat da)
        {
            if (b is DoubleFloat db) return da.Value > db.Value ? T.Instance : Nil.Instance;
            if (b is SingleFloat sb) return da.Value > (double)sb.Value ? T.Instance : Nil.Instance;
        }
        if (a is SingleFloat sa)
        {
            if (b is SingleFloat sb2) return sa.Value > sb2.Value ? T.Instance : Nil.Instance;
            if (b is DoubleFloat db2) return (double)sa.Value > db2.Value ? T.Instance : Nil.Instance;
        }
        { var na = AsReal(">", a); var nb = AsReal(">", b);
          return !Arithmetic.EitherNaN(na, nb) && Arithmetic.Compare(na, nb) > 0 ? T.Instance : Nil.Instance; }
    }

    public static LispObject LessThan(LispObject a, LispObject b)
    {
        if (a is Fixnum fa && b is Fixnum fb)
            return fa.Value < fb.Value ? T.Instance : Nil.Instance;
        if (TryCompareBignum(a, b, out int vc)) return vc < 0 ? T.Instance : Nil.Instance;
        if (a is DoubleFloat da)
        {
            if (b is DoubleFloat db) return da.Value < db.Value ? T.Instance : Nil.Instance;
            if (b is SingleFloat sb) return da.Value < (double)sb.Value ? T.Instance : Nil.Instance;
        }
        if (a is SingleFloat sa)
        {
            if (b is SingleFloat sb2) return sa.Value < sb2.Value ? T.Instance : Nil.Instance;
            if (b is DoubleFloat db2) return (double)sa.Value < db2.Value ? T.Instance : Nil.Instance;
        }
        { var na = AsReal("<", a); var nb = AsReal("<", b);
          return !Arithmetic.EitherNaN(na, nb) && Arithmetic.Compare(na, nb) < 0 ? T.Instance : Nil.Instance; }
    }

    /// <summary>The DOTIMES count, or the limit of a LOOP counting up exclusively
    /// or down inclusively, as the int64 the counter is compared with, evaluated
    /// once before the loop. A fixnum is itself. A bignum or a float infinity is
    /// the int64 at that end: the counter starts at a small integer and moves by
    /// a small step, so in any run that finishes it stops at the same place. Any
    /// other real is its ceiling: the first integer a (>= counter limit) test
    /// stops at, and the first a (< counter limit) test runs past.</summary>
    public static long DotimesLimit(LispObject count) => IntegerLoopLimit(count, false);

    /// <summary>X itself when it is a real number; the type-error the arithmetic would
    /// give otherwise. DOTIMES binds its count through this, so the body may take the
    /// variable for a real.</summary>
    public static LispObject RequireReal(LispObject x)
    {
        if (x is Fixnum) return x;
        if (x is Number && x is not LispComplex) return x;
        throw new LispErrorException(new LispTypeError("not a real number: " + FormatObject(x, true),
            x, Startup.Sym("REAL")));
    }

    /// <summary>A real number as the double-float that arithmetic with a double-float
    /// makes of it (the contagion of +, -, * and /).</summary>
    public static double RealToDouble(LispObject x)
    {
        if (x is Fixnum f) return f.Value;
        if (x is Number n && x is not LispComplex) return Arithmetic.ToDouble(n);
        throw new LispErrorException(new LispTypeError("not a real number: " + FormatObject(x, true),
            x, Startup.Sym("REAL")));
    }

    /// <summary>The same for the limit of a LOOP counting up inclusively or down
    /// exclusively, whose tests (> counter limit) and (<= counter limit) change
    /// at the floor of a non-integer limit.</summary>
    public static long LoopLimitFloor(LispObject limit) => IntegerLoopLimit(limit, true);

    /// <summary>The value of a LOOP BY phrase, which must be a positive real.</summary>
    public static LispObject LoopBy(LispObject x)
    {
        x = Primary(x);
        if (x is Fixnum f ? f.Value > 0 : x is Number && x is not LispComplex && IsTruePlusp(x))
            return x;
        throw LoopByError(x);
    }

    public static long LoopByFixnum(long x) => x > 0 ? x : throw LoopByError(Fixnum.Make(x));

    static LispErrorException LoopByError(LispObject x) =>
        new LispErrorException(new LispTypeError("LOOP: the BY value is not a positive real", x,
            Runtime.List(Startup.Sym("REAL"), Runtime.List(Fixnum.Make(0)))));

    static long IntegerLoopLimit(LispObject x, bool floor)
    {
        if (x is Fixnum f) return f.Value;
        if (x is Bignum b) return b.Value.Sign > 0 ? long.MaxValue : long.MinValue;
        if (x is DoubleFloat d && double.IsInfinity(d.Value))
            return d.Value > 0 ? long.MaxValue : long.MinValue;
        if (x is SingleFloat sf && float.IsInfinity(sf.Value))
            return sf.Value > 0 ? long.MaxValue : long.MinValue;
        var n = AsNumber(x);
        var (q, _) = floor ? Arithmetic.Floor(n, Fixnum.Make(1))
                           : Arithmetic.Ceiling(n, Fixnum.Make(1));
        return IntegerLoopLimit(q, floor);
    }

    /// <summary>(>= counter limit) where the counter is a raw Int64 and the limit
    /// is whatever the program produced. DOTIMES compiles its loop test to this:
    /// its counter can live in an Int64 slot unconditionally (it starts at 0 and
    /// only ever gains 1), but the count form is an arbitrary integer, so the
    /// comparison must still accept a bignum -- and boxing the counter to ask a
    /// generic (>=) is one allocation per iteration of every loop that did not
    /// declare its variable.</summary>
    public static LispObject FixnumGeObject(long a, LispObject b)
    {
        if (b is Fixnum fb) return a >= fb.Value ? T.Instance : Nil.Instance;
        return GreaterEqual(Fixnum.Make(a), b);
    }

    public static LispObject GreaterEqual(LispObject a, LispObject b)
    {
        if (a is Fixnum fa && b is Fixnum fb)
            return fa.Value >= fb.Value ? T.Instance : Nil.Instance;
        if (TryCompareBignum(a, b, out int vc)) return vc >= 0 ? T.Instance : Nil.Instance;
        if (a is DoubleFloat da && b is DoubleFloat db)
            return da.Value >= db.Value ? T.Instance : Nil.Instance;
        { var na = AsReal(">=", a); var nb = AsReal(">=", b);
          return !Arithmetic.EitherNaN(na, nb) && Arithmetic.Compare(na, nb) >= 0 ? T.Instance : Nil.Instance; }
    }

    public static LispObject LessEqual(LispObject a, LispObject b)
    {
        if (a is Fixnum fa && b is Fixnum fb)
            return fa.Value <= fb.Value ? T.Instance : Nil.Instance;
        if (TryCompareBignum(a, b, out int vc)) return vc <= 0 ? T.Instance : Nil.Instance;
        if (a is DoubleFloat da && b is DoubleFloat db)
            return da.Value <= db.Value ? T.Instance : Nil.Instance;
        { var na = AsReal("<=", a); var nb = AsReal("<=", b);
          return !Arithmetic.EitherNaN(na, nb) && Arithmetic.Compare(na, nb) <= 0 ? T.Instance : Nil.Instance; }
    }

    public static LispObject NumEqual(LispObject a, LispObject b)
    {
        if (a is Fixnum fa && b is Fixnum fb)
            return fa.Value == fb.Value ? T.Instance : Nil.Instance;
        if (TryCompareBignum(a, b, out int vc)) return vc == 0 ? T.Instance : Nil.Instance;
        if (a is DoubleFloat da && b is DoubleFloat db)
            return da.Value == db.Value ? T.Instance : Nil.Instance;
        return Arithmetic.IsNumericEqual(AsNumber("=", a), AsNumber("=", b)) ? T.Instance : Nil.Instance;
    }

    public static LispObject NumNotEqual(LispObject a, LispObject b)
    {
        if (a is Fixnum fa && b is Fixnum fb)
            return fa.Value != fb.Value ? T.Instance : Nil.Instance;
        return !Arithmetic.IsNumericEqual(AsNumber("/=", a), AsNumber("/=", b)) ? T.Instance : Nil.Instance;
    }

    // --- Bool-returning comparisons for fused comparison+branch in compile-if ---

    /// <summary>
    /// Both operands are floats, of the same format or not. CLHS 12.1.4.1 converts
    /// the shorter format to the longer, so a double comparison answers for every
    /// pairing. Mixing formats is the ordinary case, not an exotic one: a literal
    /// like 4.0 reads as a single float, so comparing a computed double against
    /// one used to fall past the fast path into Compare and a NaN probe.
    /// NaN needs no special case here -- every operator below is false for an
    /// unordered pair, which is what the general path's EitherNaN guard produces.
    /// </summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    /// <summary>Both operands as doubles when each is a float, or one is a float and the other a fixnum of magnitude
    /// at most 2^53 (which a double holds exactly, so the comparison of the doubles is the comparison of the numbers,
    /// as CL 12.1.4.1 asks, and a NaN is unordered as before). A single float widens exactly.</summary>
    private static bool BothFloats(LispObject a, LispObject b, out double x, out double y)
    {
        if (a is DoubleFloat da)
        {
            x = da.Value;
            if (b is DoubleFloat db) { y = db.Value; return true; }
            if (b is Fixnum fb && SmallFixnum(fb.Value)) { y = (double)fb.Value; return true; }
            if (b is SingleFloat sb) { y = sb.Value; return true; }
            y = 0.0; return false;
        }
        if (a is SingleFloat sa)
        {
            x = sa.Value;
            if (b is DoubleFloat db2) { y = db2.Value; return true; }
            if (b is SingleFloat sb2) { y = sb2.Value; return true; }
            if (b is Fixnum fb2 && SmallFixnum(fb2.Value)) { y = (double)fb2.Value; return true; }
            y = 0.0; return false;
        }
        if (a is Fixnum fa && SmallFixnum(fa.Value))
        {
            x = (double)fa.Value;
            if (b is DoubleFloat db3) { y = db3.Value; return true; }
            if (b is SingleFloat sb3) { y = sb3.Value; return true; }
        }
        x = y = 0.0; return false;
    }

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    private static bool SmallFixnum(long v) => (ulong)(v + (1L << 53)) <= (ulong)(1L << 54);

    /// <summary>The order of two integers when at least one is a bignum (a bignum is always outside
    /// the fixnum range, so against a fixnum its sign decides); false when either is not an integer.</summary>
    private static bool TryCompareBignum(LispObject a, LispObject b, out int c)
    {
        if (a is Bignum ba)
        {
            if (b is Bignum bb) { c = ba.Value.CompareTo(bb.Value); return true; }
            if (b is Fixnum) { c = ba.Value.Sign; return true; }
        }
        else if (a is Fixnum && b is Bignum bb2) { c = -bb2.Value.Sign; return true; }
        c = 0;
        return false;
    }

    /// <summary>The bool of the comparison for a test position. A pair of fixnums is a compare with no call (the JIT
    /// inlines this entry into the compiled code); everything else is IsTrueGtSlow.</summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static bool IsTrueGt(LispObject a, LispObject b)
        => a is Fixnum fa && b is Fixnum fb ? fa.Value > fb.Value : IsTrueGtSlow(a, b);

    [MethodImpl(MethodImplOptions.NoInlining)]
    private static bool IsTrueGtSlow(LispObject a, LispObject b)
    {
        if (a is Fixnum fa && b is Fixnum fb) return fa.Value > fb.Value;
        if (BothFloats(a, b, out double fx, out double fy)) return fx > fy;
        if (TryCompareBignum(a, b, out int bc)) return bc > 0;
        { var na = AsReal(">", a); var nb = AsReal(">", b);
          return !Arithmetic.EitherNaN(na, nb) && Arithmetic.Compare(na, nb) > 0; }
    }

    // A native int64 operand against a LispObject one: no box for the int64 when the other is a Fixnum.
    public static bool IsTrueLtLO(long a, LispObject b) => b is Fixnum fb ? a < fb.Value : IsTrueLt(Fixnum.Make(a), b);
    public static bool IsTrueLtOL(LispObject a, long b) => a is Fixnum fa ? fa.Value < b : IsTrueLt(a, Fixnum.Make(b));
    public static bool IsTrueGtLO(long a, LispObject b) => b is Fixnum fb ? a > fb.Value : IsTrueGt(Fixnum.Make(a), b);
    public static bool IsTrueGtOL(LispObject a, long b) => a is Fixnum fa ? fa.Value > b : IsTrueGt(a, Fixnum.Make(b));
    public static bool IsTrueLeLO(long a, LispObject b) => b is Fixnum fb ? a <= fb.Value : IsTrueLe(Fixnum.Make(a), b);
    public static bool IsTrueLeOL(LispObject a, long b) => a is Fixnum fa ? fa.Value <= b : IsTrueLe(a, Fixnum.Make(b));
    public static bool IsTrueGeLO(long a, LispObject b) => b is Fixnum fb ? a >= fb.Value : IsTrueGe(Fixnum.Make(a), b);
    public static bool IsTrueGeOL(LispObject a, long b) => a is Fixnum fa ? fa.Value >= b : IsTrueGe(a, Fixnum.Make(b));
    public static bool IsTrueNumEqLO(long a, LispObject b) => b is Fixnum fb ? a == fb.Value : IsTrueNumEq(Fixnum.Make(a), b);
    public static bool IsTrueNumEqOL(LispObject a, long b) => a is Fixnum fa ? fa.Value == b : IsTrueNumEq(a, Fixnum.Make(b));

    /// <summary>The bool of the comparison for a test position. A pair of fixnums is a compare with no call (the JIT
    /// inlines this entry into the compiled code); everything else is IsTrueLtSlow.</summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static bool IsTrueLt(LispObject a, LispObject b)
        => a is Fixnum fa && b is Fixnum fb ? fa.Value < fb.Value : IsTrueLtSlow(a, b);

    [MethodImpl(MethodImplOptions.NoInlining)]
    private static bool IsTrueLtSlow(LispObject a, LispObject b)
    {
        if (a is Fixnum fa && b is Fixnum fb) return fa.Value < fb.Value;
        if (BothFloats(a, b, out double fx, out double fy)) return fx < fy;
        if (TryCompareBignum(a, b, out int bc)) return bc < 0;
        { var na = AsReal("<", a); var nb = AsReal("<", b);
          return !Arithmetic.EitherNaN(na, nb) && Arithmetic.Compare(na, nb) < 0; }
    }

    /// <summary>The bool of the comparison for a test position. A pair of fixnums is a compare with no call (the JIT
    /// inlines this entry into the compiled code); everything else is IsTrueGeSlow.</summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static bool IsTrueGe(LispObject a, LispObject b)
        => a is Fixnum fa && b is Fixnum fb ? fa.Value >= fb.Value : IsTrueGeSlow(a, b);

    [MethodImpl(MethodImplOptions.NoInlining)]
    private static bool IsTrueGeSlow(LispObject a, LispObject b)
    {
        if (a is Fixnum fa && b is Fixnum fb) return fa.Value >= fb.Value;
        if (BothFloats(a, b, out double fx, out double fy)) return fx >= fy;
        if (TryCompareBignum(a, b, out int bc)) return bc >= 0;
        { var na = AsReal(">=", a); var nb = AsReal(">=", b);
          return !Arithmetic.EitherNaN(na, nb) && Arithmetic.Compare(na, nb) >= 0; }
    }

    /// <summary>The bool of the comparison for a test position. A pair of fixnums is a compare with no call (the JIT
    /// inlines this entry into the compiled code); everything else is IsTrueLeSlow.</summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static bool IsTrueLe(LispObject a, LispObject b)
        => a is Fixnum fa && b is Fixnum fb ? fa.Value <= fb.Value : IsTrueLeSlow(a, b);

    [MethodImpl(MethodImplOptions.NoInlining)]
    private static bool IsTrueLeSlow(LispObject a, LispObject b)
    {
        if (a is Fixnum fa && b is Fixnum fb) return fa.Value <= fb.Value;
        if (BothFloats(a, b, out double fx, out double fy)) return fx <= fy;
        if (TryCompareBignum(a, b, out int bc)) return bc <= 0;
        { var na = AsReal("<=", a); var nb = AsReal("<=", b);
          return !Arithmetic.EitherNaN(na, nb) && Arithmetic.Compare(na, nb) <= 0; }
    }

    /// <summary>The bool of the comparison for a test position. A pair of fixnums is a compare with no call (the JIT
    /// inlines this entry into the compiled code); everything else is IsTrueNumEqSlow.</summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static bool IsTrueNumEq(LispObject a, LispObject b)
        => a is Fixnum fa && b is Fixnum fb ? fa.Value == fb.Value : IsTrueNumEqSlow(a, b);

    [MethodImpl(MethodImplOptions.NoInlining)]
    private static bool IsTrueNumEqSlow(LispObject a, LispObject b)
    {
        if (a is Fixnum fa && b is Fixnum fb) return fa.Value == fb.Value;
        if (BothFloats(a, b, out double fx, out double fy)) return fx == fy;
        if (TryCompareBignum(a, b, out int ec)) return ec == 0;
        return Arithmetic.IsNumericEqual(AsNumber("=", a), AsNumber("=", b));
    }

    // --- Bool-returning unary predicates (fused in compile-if) ---

    public static LispObject Zerop(LispObject a)
    {
        bool z = a switch
        {
            Fixnum f => f.Value == 0,
            DoubleFloat d => d.Value == 0.0,
            SingleFloat sf => sf.Value == 0f,
            Bignum or Ratio => false,
            _ => IsTrueZerop(a),
        };
        return z ? T.Instance : Nil.Instance;
    }

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static bool IsTrueZerop(LispObject a)
        => a is Fixnum f ? f.Value == 0 : IsTrueZeropNonFixnum(a);

    [MethodImpl(MethodImplOptions.NoInlining)]
    private static bool IsTrueZeropNonFixnum(LispObject a)
    {
        a = Primary(a);
        if (a is Fixnum fa) return fa.Value == 0;
        if (a is DoubleFloat da) return da.Value == 0.0;
        if (a is SingleFloat sa) return sa.Value == 0f;
        // Never zero: a zero integer is a fixnum, and a ratio has a nonzero numerator.
        if (a is Bignum or Ratio) return false;
        return Arithmetic.IsNumericEqual(AsNumber("ZEROP", a), Fixnum.Make(0));
    }

    /// <summary>(EVENP A) as a bool for a test position: an integer is even or not, anything else is the TYPE-ERROR
    /// EVENP signals. The fixnum case is a low-bit test with no call.</summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static bool IsTrueEvenp(LispObject a)
        => a is Fixnum f ? (f.Value & 1L) == 0 : IsEvenNonFixnum(a);

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static bool IsTrueOddp(LispObject a)
        => a is Fixnum f ? (f.Value & 1L) != 0 : !IsEvenNonFixnum(a);

    [MethodImpl(MethodImplOptions.NoInlining)]
    private static bool IsEvenNonFixnum(LispObject a)
    {
        a = Primary(a);
        if (a is Fixnum f) return (f.Value & 1L) == 0;
        if (a is Bignum b) return b.Value.IsEven;
        throw new LispErrorException(new LispTypeError("not an integer", a, Startup.Sym("INTEGER")));
    }

    public static bool IsTrueMinusp(LispObject a)
    {
        a = Primary(a);
        if (a is Fixnum fa) return fa.Value < 0;
        if (a is Bignum bgm) return bgm.Value.Sign < 0;
        if (a is DoubleFloat da) return da.Value < 0.0;
        { var na = AsReal("MINUSP", a);
          return !Arithmetic.EitherNaN(na, na) && Arithmetic.Compare(na, Fixnum.Make(0)) < 0; }
    }

    public static bool IsTruePlusp(LispObject a)
    {
        a = Primary(a);
        if (a is Fixnum fa) return fa.Value > 0;
        if (a is Bignum bgp) return bgp.Value.Sign > 0;
        if (a is DoubleFloat da) return da.Value > 0.0;
        { var na = AsReal("PLUSP", a);
          return !Arithmetic.EitherNaN(na, na) && Arithmetic.Compare(na, Fixnum.Make(0)) > 0; }
    }

    // --- Bool-returning equality (fused in compile-if) ---

    public static bool IsTrueEq(LispObject a, LispObject b) => IsEqRef(a, b);

    // The commonest answers are inline at the call site: the same object, two fixnums, two characters. Anything
    // else (a multiple-values carrier to unwrap, floats, bignums ...) is IsTrueEqlSlow.
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static bool IsTrueEql(LispObject a, LispObject b)
    {
        if (ReferenceEquals(a, b)) return true;
        if (a is Fixnum fa0 && b is Fixnum fb0) return fa0.Value == fb0.Value;
        if (a is LispChar ca0 && b is LispChar cb0) return ca0.Value == cb0.Value;
        return IsTrueEqlSlow(a, b);
    }

    private static bool IsTrueEqlSlow(LispObject a, LispObject b)
    {
        a = Primary(a); b = Primary(b);
        if (ReferenceEquals(a, b)) return true;
        // Fixnums and characters, the commonest operands, are settled here with one type test of A and one
        // of B: a value of either type is eql only to one of the same type (the tests below were all tried,
        // in turn, before the character arm was reached).
        if (a is Fixnum fa) return b is Fixnum fb && fa.Value == fb.Value;
        if (a is LispChar ca) return b is LispChar cb && ca.Value == cb.Value;
        // eql compares floats by bit representation (CLHS): finer than =, (eql 0.0 -0.0)=NIL,
        // bit-identical NaNs are eql=T. Value compare (==) would give NaN!=NaN, 0.0==-0.0; a mismatch.
        if (a is DoubleFloat da && b is DoubleFloat db)
            return BitConverter.DoubleToInt64Bits(da.Value) == BitConverter.DoubleToInt64Bits(db.Value);
        if (a is SingleFloat sa && b is SingleFloat sb)
            return Compat.SingleToInt32Bits(sa.Value) == Compat.SingleToInt32Bits(sb.Value);
        if (a is LispSimdPack pa && b is LispSimdPack pb) return pa.SameBits(pb);
        if (a is Bignum ba && b is Bignum bb) return ba.Value == bb.Value;
        if (a is Ratio ra && b is Ratio rb) return ra.Numerator == rb.Numerator && ra.Denominator == rb.Denominator;
        if (a is LispComplex xa && b is LispComplex xb)
            return IsTrueEql(xa.Real, xb.Real) && IsTrueEql(xa.Imaginary, xb.Imaginary);
        return false;
    }

    // The one-argument forms of + * = < ... LOGIOR ... only check their argument; the compiler emits these.
    public static LispObject CheckNumber1(LispObject a) { AsNumber(a); return a; }
    public static LispObject CheckReal1(LispObject a)
    {
        var n = AsNumber(a);
        if (n is LispComplex)
            throw new LispErrorException(new LispTypeError("not a real number", a, Startup.Sym("REAL")));
        return a;
    }
    public static LispObject CheckInteger1(LispObject a)
    {
        if (a is Fixnum || a is Bignum) return a;
        if (FlagsEnumOps.IsEnum(a)) return FlagsEnumOps.Unary(a);
        throw new LispErrorException(new LispTypeError("not an integer", a, Startup.Sym("INTEGER")));
    }

    // --- Variadic comparison (for #'= etc. via funcall with any arg count) ---

    private static void RequireAtLeastOne(string name, LispObject[] args)
    {
        if (args.Length == 0) throw new LispErrorException(new LispProgramError($"{name}: too few arguments"));
    }

    public static LispObject NumEqualN(params LispObject[] args)
    {
        RequireAtLeastOne("=", args);
        if (args.Length == 1) { AsNumber("=", args[0]); return T.Instance; }
        for (int i = 0; i < args.Length - 1; i++)
            if (!Arithmetic.IsNumericEqual(AsNumber("=", args[i]), AsNumber("=", args[i + 1]))) return Nil.Instance;
        return T.Instance;
    }

    public static LispObject NumNotEqualN(params LispObject[] args)
    {
        RequireAtLeastOne("/=", args);
        if (args.Length == 1) { AsNumber("/=", args[0]); return T.Instance; }
        var nums = new Number[args.Length];
        for (int i = 0; i < args.Length; i++) nums[i] = AsNumber("/=", args[i]);
        for (int i = 0; i < nums.Length - 1; i++)
            for (int j = i + 1; j < nums.Length; j++)
                if (Arithmetic.IsNumericEqual(nums[i], nums[j])) return Nil.Instance;
        return T.Instance;
    }

    public static LispObject LessThanN(params LispObject[] args)
    {
        RequireAtLeastOne("<", args);
        if (args.Length == 1) { AsReal("<", args[0]); return T.Instance; }
        for (int i = 0; i < args.Length - 1; i++)
        { var na = AsReal("<", args[i]); var nb = AsReal("<", args[i + 1]);
          if (Arithmetic.EitherNaN(na, nb) || Arithmetic.Compare(na, nb) >= 0) return Nil.Instance; }
        return T.Instance;
    }

    public static LispObject GreaterThanN(params LispObject[] args)
    {
        RequireAtLeastOne(">", args);
        if (args.Length == 1) { AsReal(">", args[0]); return T.Instance; }
        for (int i = 0; i < args.Length - 1; i++)
        { var na = AsReal(">", args[i]); var nb = AsReal(">", args[i + 1]);
          if (Arithmetic.EitherNaN(na, nb) || Arithmetic.Compare(na, nb) <= 0) return Nil.Instance; }
        return T.Instance;
    }

    public static LispObject LessEqualN(params LispObject[] args)
    {
        RequireAtLeastOne("<=", args);
        if (args.Length == 1) { AsReal("<=", args[0]); return T.Instance; }
        for (int i = 0; i < args.Length - 1; i++)
        { var na = AsReal("<=", args[i]); var nb = AsReal("<=", args[i + 1]);
          if (Arithmetic.EitherNaN(na, nb) || Arithmetic.Compare(na, nb) > 0) return Nil.Instance; }
        return T.Instance;
    }

    public static LispObject GreaterEqualN(params LispObject[] args)
    {
        RequireAtLeastOne(">=", args);
        if (args.Length == 1) { AsReal(">=", args[0]); return T.Instance; }
        for (int i = 0; i < args.Length - 1; i++)
        { var na = AsReal(">=", args[i]); var nb = AsReal(">=", args[i + 1]);
          if (Arithmetic.EitherNaN(na, nb) || Arithmetic.Compare(na, nb) < 0) return Nil.Instance; }
        return T.Instance;
    }

    // --- Variadic arithmetic ---

    public static LispObject AddN(params LispObject[] args)
    {
        if (args.Length == 0) return Fixnum.Make(0);
        LispObject result = args[0];
        for (int i = 1; i < args.Length; i++)
            result = Add(result, args[i]);
        return result;
    }

    public static LispObject MultiplyN(params LispObject[] args)
    {
        if (args.Length == 0) return Fixnum.Make(1);
        LispObject result = args[0];
        for (int i = 1; i < args.Length; i++)
            result = Multiply(result, args[i]);
        return result;
    }

    public static LispObject SubtractN(params LispObject[] args)
    {
        Runtime.CheckArityMin("-", args, 1);
        if (args.Length == 1) return Arithmetic.Negate(AsNumber("-", args[0]));
        LispObject result = args[0];
        for (int i = 1; i < args.Length; i++)
            result = Subtract(result, args[i]);
        return result;
    }

    [MethodImpl(MethodImplOptions.NoInlining)]
    private static LispObject Reciprocal(LispObject a)
    {
        if (a is Ratio r) return Arithmetic.RatioReciprocal(r);
        try { return Arithmetic.Divide(Fixnum.Make(1), AsNumber("/", a)); }
        catch (DivideByZeroException) { throw DivisionByZero("/", a); }
    }

    public static LispObject DivideN(params LispObject[] args)
    {
        Runtime.CheckArityMin("/", args, 1);
        if (args.Length == 1)
            return Reciprocal(args[0]);
        LispObject result = args[0];
        for (int i = 1; i < args.Length; i++)
            result = Divide(result, args[i]);
        return result;
    }

    // --- Math functions ---

    public static LispObject Abs(LispObject a)
    {
        if (a is Fixnum f)
            return f.Value >= 0 ? (LispObject)f : (f.Value == long.MinValue ? (LispObject)new Bignum(-((System.Numerics.BigInteger)f.Value)) : Fixnum.Make(System.Math.Abs(f.Value)));
        if (a is DoubleFloat df)
            return new DoubleFloat(System.Math.Abs(df.Value));
        if (a is SingleFloat sf)
            return new SingleFloat(System.Math.Abs(sf.Value));
        return Arithmetic.Abs(AsNumber("ABS", a));
    }

    private static Symbol? _randomStateSym;
    private static LispRandomState GetCurrentRandomState()
    {
        var val = DynamicBindings.Get(_randomStateSym ??= Startup.Sym("*RANDOM-STATE*"));
        return val is LispRandomState rs ? rs : new LispRandomState();
    }
    private static LispObject RandomImpl(LispObject limit, LispRandomState rs)
    {
        if (limit is DoubleFloat d && d.Value > 0)
            return new DoubleFloat(rs.NextDouble(d.Value));
        if (limit is Fixnum f && f.Value > 0)
            return Fixnum.Make(rs.NextBelowFixnum(f.Value));
        if (limit is SingleFloat sf && sf.Value > 0)
            return new SingleFloat(rs.NextSingle(sf.Value));
        if (limit is Bignum bg && bg.Value > 0)
            return Bignum.MakeInteger(rs.NextBelow(bg.Value));
        throw new LispErrorException(new LispTypeError("RANDOM: limit must be a positive number", limit, RandomLimitType()));
    }
    // (OR (FLOAT (0.0)) (INTEGER 1)): what RANDOM takes as its limit
    private static LispObject RandomLimitType()
        => List(Startup.Sym("OR"),
                List(Startup.Sym("FLOAT"), List(new SingleFloat(0f))),
                List(Startup.Sym("INTEGER"), Fixnum.Make(1)));
    private static double RandomDoubleImpl(double limit, LispRandomState rs)
    {
        if (limit > 0)
            return rs.NextDouble(limit);
        throw new LispErrorException(new LispTypeError("RANDOM: limit must be a positive number",
                                                       new DoubleFloat(limit), RandomLimitType()));
    }
    public static LispObject Random(LispObject limit)
        => RandomImpl(limit, GetCurrentRandomState());
    public static LispObject Random2(LispObject limit, LispObject state)
    {
        if (state is not LispRandomState rs)
            throw new LispErrorException(new LispTypeError("RANDOM: not a random-state", state, Startup.Sym("RANDOM-STATE")));
        return RandomImpl(limit, rs);
    }
    public static double RandomDoubleRaw(double limit)
        => RandomDoubleImpl(limit, GetCurrentRandomState());
    public static double RandomDoubleRaw2(double limit, LispObject state)
    {
        if (state is not LispRandomState rs)
            throw new LispErrorException(new LispTypeError("RANDOM: not a random-state", state, Startup.Sym("RANDOM-STATE")));
        return RandomDoubleImpl(limit, rs);
    }
    static bool TryMulLong(long a, long b, out long r)
    {
        r = unchecked(a * b);
        // Both factors in int32 range: the product fits in int64. This is the
        // common case, and it avoids the two divisions below.
        if ((ulong)(a + 0x80000000L) <= 0xFFFFFFFFUL && (ulong)(b + 0x80000000L) <= 0xFFFFFFFFUL)
            return true;
        if (a == 0 || b == 0) return true;
        if (a == -1) return b != long.MinValue;
        if (b == -1) return a != long.MinValue;
        return r / a == b && r / b == a;
    }

    static bool TryExptLong(long b, long e, out long r)
    {
        r = 1;
        while (true)
        {
            if ((e & 1) != 0 && !TryMulLong(r, b, out r)) return false;
            e >>= 1;
            if (e == 0) return true;
            if (!TryMulLong(b, b, out b)) return false;
        }
    }

    /// <summary>Double EXPT of a double base and an integer power, left raw.</summary>
    public static double ExptDoubleL(double b, long e) => Math.Pow(b, e);

    /// <summary>Raw float quotient for FFLOOR and friends, signalling on a zero divisor.</summary>
    public static double FloatDivD(double a, double b)
    {
        if (b == 0.0) throw QuotientByZero(new DoubleFloat(a), new DoubleFloat(b));
        return a / b;
    }

    public static float FloatDivS(float a, float b)
    {
        if (b == 0.0f) throw QuotientByZero(new SingleFloat(a), new SingleFloat(b));
        return a / b;
    }

    public static LispObject Expt(LispObject baseObj, LispObject power)
    {
        // Fixnum base, non-negative fixnum power: square-and-multiply on long.
        // Falls through to the general path (BigInteger.Pow) when a product
        // would leave the int64 range.
        if (baseObj is Fixnum fbase && power is Fixnum fpow && fpow.Value >= 0
            && TryExptLong(fbase.Value, fpow.Value, out long exptResult))
            return Fixnum.Make(exptResult);
        // Float base, fixnum power: what the general path computes (Math.Pow),
        // leaving it the zero base, a zero power and an overflow.
        if (power is Fixnum fp && fp.Value != 0)
        {
            if (baseObj is DoubleFloat db && db.Value != 0.0)
            {
                double r = Math.Pow(db.Value, fp.Value);
                if (!double.IsInfinity(r) || double.IsInfinity(db.Value))
                    return new DoubleFloat(r);
            }
            else if (baseObj is SingleFloat sb && sb.Value != 0.0f)
            {
                float r = (float)Math.Pow(sb.Value, fp.Value);
                if (!float.IsInfinity(r) || float.IsInfinity(sb.Value))
                    return new SingleFloat(r);
            }
        }
        return ExptGeneral(baseObj, power);
    }

    // Kept out of EXPT: its frame is large enough that entering it cost more
    // than the fixnum case above.
    static LispObject ExptGeneral(LispObject baseObj, LispObject power)
    {
        // Determine if each arg is a float (and which kind)
        bool baseIsFloat = baseObj is SingleFloat || baseObj is DoubleFloat;
        bool powerIsFloat = power is SingleFloat || power is DoubleFloat;
        bool baseIsDouble = baseObj is DoubleFloat;
        bool powerIsDouble = power is DoubleFloat;
        bool baseIsSingle = baseObj is SingleFloat;
        bool powerIsSingle = power is SingleFloat;
        bool baseIsExact = baseObj is Fixnum || baseObj is Bignum || baseObj is Ratio;
        bool powerIsExact = power is Fixnum || power is Bignum || power is Ratio;
        bool baseIsComplex = baseObj is LispComplex;
        bool powerIsComplex = power is LispComplex;

        // Validate inputs are numbers
        if (!baseIsFloat && !baseIsExact && !baseIsComplex)
            throw new LispErrorException(new LispTypeError("EXPT: not a number", baseObj));
        if (!powerIsFloat && !powerIsExact && !powerIsComplex)
            throw new LispErrorException(new LispTypeError("EXPT: not a number", power));

        // 1. power == 0: return appropriate 1 (before complex handling)
        bool powerIsZero = (power is Fixnum fz && fz.Value == 0)
            || (power is Bignum bz && bz.Value.IsZero)
            || (power is SingleFloat sfz && sfz.Value == 0.0f)
            || (power is DoubleFloat dfz && dfz.Value == 0.0)
            || (power is Ratio rz && rz.Numerator.IsZero);
        if (powerIsZero)
        {
            if (baseIsComplex)
            {
                var lc = (LispComplex)baseObj;
                bool baseHasFloat = lc.Real is SingleFloat || lc.Real is DoubleFloat
                    || lc.Imaginary is SingleFloat || lc.Imaginary is DoubleFloat;
                // CLHS 12.2.3: a non-integer zero power keeps the complex type.
                bool powerHasFloat = !(power is Fixnum || power is Bignum || power is Ratio);
                if (!baseHasFloat && !powerHasFloat)
                    return Fixnum.Make(1);
                if (NumberHasDoublePart(AsNumber("EXPT", baseObj)) || NumberHasDoublePart(AsNumber("EXPT", power)))
                    return new DoubleComplex(1.0, 0.0);
                return new BoxedComplex(new SingleFloat(1.0f), new SingleFloat(0.0f));
            }
            // CL spec: (expt float 0) => (float 1 float)
            if (baseIsDouble || powerIsDouble)
                return new DoubleFloat(1.0);
            if (baseIsSingle || powerIsSingle)
                return new SingleFloat(1.0f);
            return Fixnum.Make(1);
        }

        // base == 0 with positive realpart(power): (expt 0 y) = (* 0 y) for type contagion
        {
            bool baseZero = (baseObj is Fixnum fzb && fzb.Value == 0)
                || (baseObj is Bignum bzb && bzb.Value.IsZero)
                || (baseObj is SingleFloat sfzb && sfzb.Value == 0.0f)
                || (baseObj is DoubleFloat dfzb && dfzb.Value == 0.0)
                || (baseObj is LispComplex lczb
                    && Arithmetic.ToDouble(lczb.Real) == 0.0
                    && Arithmetic.ToDouble(lczb.Imaginary) == 0.0);
            if (baseZero)
            {
                double powerReal = power is LispComplex lcpw
                    ? Arithmetic.ToDouble(lcpw.Real)
                    : Arithmetic.ToDouble(AsNumber("EXPT", power));
                if (powerReal > 0)
                {
                    // An infinite power would make 0 * power a NaN; the limit is 0.
                    Number zeroFactor = power is DoubleFloat dpInf && double.IsInfinity(dpInf.Value) ? new DoubleFloat(1.0)
                        : power is SingleFloat spInf && float.IsInfinity(spInf.Value) ? new SingleFloat(1.0f)
                        : AsNumber("EXPT", power);
                    var zeroProduct = Arithmetic.Multiply(AsNumber("EXPT", baseObj), zeroFactor);
                    // pow(-0, y) is -0 only for an odd integer y; for any other positive
                    // power the sign of the zero is lost, as (expt -0.0 2) = 0.0.
                    bool negativeZeroBase = (baseObj is SingleFloat nsz && Compat.IsNegative((double)nsz.Value))
                        || (baseObj is DoubleFloat ndz && Compat.IsNegative(ndz.Value));
                    bool oddIntegerPower = !(power is LispComplex) && powerReal == Math.Floor(powerReal)
                        && Math.Abs(powerReal % 2.0) == 1.0;
                    if (negativeZeroBase && !oddIntegerPower)
                        return Arithmetic.Multiply(zeroProduct, Fixnum.Make(-1));
                    return zeroProduct;
                }
                if (power is LispComplex)
                    throw new LispErrorException(new LispError("EXPT: division by zero (0 raised to a non-positive complex power)") { ConditionTypeName = "DIVISION-BY-ZERO" });
                if (powerReal < 0 && baseIsExact && powerIsExact)
                    throw DivisionByZero("EXPT", baseObj, power);
            }
        }

        // 2. Handle complex base with integer power: exact arithmetic
        if (baseIsComplex && (power is Fixnum || power is Bignum))
        {
            var bigPow = power is Fixnum fpC ? (System.Numerics.BigInteger)fpC.Value : ((Bignum)power).Value;
            var lc = (LispComplex)baseObj;
            if (bigPow > 0 && bigPow <= int.MaxValue)
            {
                int p = (int)bigPow;
                // Multiply base by itself p times using exact Arithmetic
                Number result = lc;
                for (int i = 1; i < p; i++)
                    result = Arithmetic.Multiply(result, lc);
                return result;
            }
            else if (bigPow < 0 && -bigPow <= int.MaxValue)
            {
                int p = (int)(-bigPow);
                // Compute base^|p| exactly, then take reciprocal: 1/(a+bi)
                Number pos = lc;
                for (int i = 1; i < p; i++)
                    pos = Arithmetic.Multiply(pos, lc);
                // Divide 1 by the result
                return Arithmetic.Divide(Fixnum.Make(1), pos);
            }
        }

        // 3. Handle remaining complex inputs via System.Numerics.Complex
        if (baseIsComplex || powerIsComplex)
        {
            var bc = baseObj is LispComplex lc1
                ? Arithmetic.ToSystemComplex(lc1)
                : new System.Numerics.Complex(Arithmetic.ToDouble(AsNumber("EXPT", baseObj)), 0);
            var pc = power is LispComplex lc2
                ? Arithmetic.ToSystemComplex(lc2)
                : new System.Numerics.Complex(Arithmetic.ToDouble(AsNumber("EXPT", power)), 0);
            var z = System.Numerics.Complex.Pow(bc, pc);
            bool single = !(NumberHasDoublePart(AsNumber("EXPT", baseObj)) || NumberHasDoublePart(AsNumber("EXPT", power)));
            return FloatComplexResult(z, single, keepComplex: true);
        }

        // 3. Both exact integers and power > 0: use BigInteger.Pow
        if ((baseObj is Fixnum || baseObj is Bignum) && (power is Fixnum || power is Bignum))
        {
            var bigBase = baseObj is Fixnum fb ? (System.Numerics.BigInteger)fb.Value : ((Bignum)baseObj).Value;
            var bigPow = power is Fixnum fp ? (System.Numerics.BigInteger)fp.Value : ((Bignum)power).Value;

            // base of magnitude 1 has an exact integer power for ANY exponent. Handle
            // these before the int.MaxValue check below, which otherwise falls a huge
            // exponent through to the float path and returns 1.0/-1.0 instead of 1/-1;
            // corrupting e.g. Maxima's CRE coefficients in (rat (%e^N)) for N >= 2^31.
            if (bigBase.IsOne) return Fixnum.Make(1);
            if (bigBase == System.Numerics.BigInteger.MinusOne)
                return Fixnum.Make(bigPow.IsEven ? 1 : -1);

            if (bigPow > 0)
            {
                // Power must fit in int for BigInteger.Pow
                if (bigPow <= int.MaxValue)
                {
                    // A power of two is a shift: BigInteger.Pow squares the base, which for 2 ** 100000000 took
                    // 83 s where the shift takes 2 ms.
                    var magnitude = System.Numerics.BigInteger.Abs(bigBase);
                    if ((magnitude & (magnitude - 1)).IsZero)
                    {
                        long k = (long)(magnitude.GetBitLength() - 1);
                        long bits = k * (long)bigPow;
                        if (bits > int.MaxValue - 64)
                            throw new LispErrorException(new LispStorageCondition("EXPT: the result is too large to represent"));
                        System.Numerics.BigInteger shifted;
                        try { shifted = System.Numerics.BigInteger.One << (int)bits; }
                        catch (OverflowException) { throw new LispErrorException(new LispStorageCondition("EXPT: the result is too large to represent")); }
                        return MakeInteger(bigBase.Sign < 0 && !bigPow.IsEven ? -shifted : shifted);
                    }
                    var result = System.Numerics.BigInteger.Pow(bigBase, (int)bigPow);
                    return MakeInteger(result);
                }
                // Huge exponent: the exact integer cannot be built. Silently answering a
                // float (infinity) for integer arguments is the wrong type; say so.
                if (bigBase.IsZero) return Fixnum.Make(0);
                throw new LispErrorException(new LispStorageCondition("EXPT: the result is too large to represent"));
            }
            else if (bigPow < 0)
            {
                // (expt integer negative-integer) => ratio (1 / base^|power|)
                if (bigBase.IsZero)
                    throw new LispErrorException(new LispError("EXPT: division by zero (0 raised to negative power)") { ConditionTypeName = "DIVISION-BY-ZERO" });
                if (-bigPow <= int.MaxValue)
                {
                    var denom = System.Numerics.BigInteger.Pow(bigBase, (int)(-bigPow));
                    return Ratio.Make(System.Numerics.BigInteger.One, denom);
                }
                // Huge negative exponent: the exact ratio cannot be built either.
                throw new LispErrorException(new LispStorageCondition("EXPT: the result is too large to represent"));
            }
        }

        // 4. Ratio base with integer power: exact computation
        if (baseObj is Ratio rBase && (power is Fixnum || power is Bignum))
        {
            var bigPow = power is Fixnum fpR ? (System.Numerics.BigInteger)fpR.Value : ((Bignum)power).Value;
            if (bigPow >= 0 && bigPow <= int.MaxValue)
            {
                int p = (int)bigPow;
                var num = System.Numerics.BigInteger.Pow(rBase.Numerator, p);
                var den = System.Numerics.BigInteger.Pow(rBase.Denominator, p);
                return Ratio.Make(num, den);
            }
            else if (bigPow < 0 && -bigPow <= int.MaxValue)
            {
                int p = (int)(-bigPow);
                // Invert and raise to positive power
                var num = System.Numerics.BigInteger.Pow(rBase.Denominator, p);
                var den = System.Numerics.BigInteger.Pow(rBase.Numerator, p);
                return Ratio.Make(num, den);
            }
            // Huge exponent: fall through to double
        }

        // 5. Float path: convert to double, compute, then apply contagion
        // A rational is taken to double-float here, and signals when it has none.
        double bd = Arithmetic.ToDoubleChecked(AsNumber("EXPT", baseObj), "EXPT");
        double pd = Arithmetic.ToDoubleChecked(AsNumber("EXPT", power), "EXPT");
        // Negative base with non-integer power produces complex result
        // The result is a single-float unless an argument is a double-float: two
        // rationals give a single-float too (CLHS 12.1.4.1.1, the float a rational
        // is converted to by default), as (expt 4 1/2) => 2.0 does on SBCL.
        bool resultIsSingle = !baseIsDouble && !powerIsDouble;
        if (bd < 0 && pd != Math.Floor(pd))
        {
            var bc = new System.Numerics.Complex(bd, 0);
            var pc = new System.Numerics.Complex(pd, 0);
            Number like = resultIsSingle ? new SingleFloat(0f) : new DoubleFloat(0.0);
            return Arithmetic.FromSystemComplex(System.Numerics.Complex.Pow(bc, pc), like);
        }
        double result_d = Math.Pow(bd, pd);
        if (resultIsSingle)
        {
            var rationalOperand = AsNumber("EXPT", baseObj) is Bignum or Ratio ? AsNumber("EXPT", baseObj) : AsNumber("EXPT", power);
            CheckSingleResult(result_d, rationalOperand, "EXPT", Nil.Instance);
        }

        // An overflow, or a zero base with a negative power, gives the IEEE
        // infinity; ExptChecked, which (safety 3) code calls, signals.

        // Underflow (result is 0 but inputs are nonzero) flushes to 0.0 rather than
        // signaling: the IEEE underflow trap is masked by default, as in SBCL/CCL/ECL,
        // and dotcl's own * already flushes ((* 1d-300 1d-100) => 0.0d0). Overflow
        // (infinity, handled above) still signals, matching SBCL's default.

        // Float contagion: double wins over single, single wins over exact
        if (resultIsSingle)
            return new SingleFloat((float)result_d);
        return new DoubleFloat(result_d);
    }

    /// <summary>Raw int64 MOD / REM for the compiler's unboxed fixnum path. Same
    /// arithmetic as the Fixnum fast paths below -- MOD takes the divisor's sign,
    /// REM truncates -- and the same behaviour on a zero divisor (the CLR's
    /// DivideByZeroException, which the condition system already maps).</summary>
    /// <summary>ASH of an int64 by a count in [-63, 63] whose result the compiler proved fits.</summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static long AshLong(long x, long n) => n >= 0 ? x << (int)n : x >> (int)-n;

    /// <summary>ABS of an int64 whose absolute value fits (the compiler proves it).</summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static long AbsFixnumL(long a) => a < 0 ? -a : a;

    /// <summary>SIGNUM of an int64, as the raw int64 the compiler's fixnum lane wants.</summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static long SignumFixnumL(long a) => a > 0 ? 1 : (a < 0 ? -1 : 0);

    /// <summary>LOGCOUNT of an int64: the 1 bits of a non-negative one, the 0 bits of a negative one.</summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static long LogcountFixnumL(long a) => Compat.PopCount((ulong)(a < 0 ? ~a : a));

    /// <summary>INTEGER-LENGTH of an int64.</summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static long IntegerLengthFixnumL(long a)
        => 64 - Compat.LeadingZeroCount((ulong)(a < 0 ? ~a : a));

    /// <summary>INTEGER-LENGTH of the unsigned word whose bits are A.</summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static long IntegerLengthU64L(long a) => 64 - Compat.LeadingZeroCount((ulong)a);

    /// <summary>LOGCOUNT of the unsigned word whose bits are A.</summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static long LogcountU64L(long a) => Compat.PopCount((ulong)a);

    /// <summary>GCD of two int64s, neither the most negative one (the caller's ranges say so).</summary>
    public static long GcdFixnumL(long a, long b)
    {
        a = a < 0 ? -a : a; b = b < 0 ? -b : b;
        while (b != 0) { long t = a % b; a = b; b = t; }
        return a;
    }

    /// <summary>ISQRT of a non-negative int64.</summary>
    public static long IsqrtFixnumL(long n)
    {
        if (n < 2) return n;
        long r = (long)Math.Sqrt((double)n);
        while (r > 0 && (ulong)r * (ulong)r > (ulong)n) r--;
        while ((ulong)(r + 1) * (ulong)(r + 1) <= (ulong)n) r++;
        return r;
    }

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static long ModFixnumL(long a, long b)
    {
        // A divisor of -1 leaves no remainder; the int64 % would overflow
        // on most-negative-fixnum.
        if (b == 0) throw QuotientByZero(a);
        if ((ulong)(a | b) <= uint.MaxValue) return (uint)a % (uint)b;
        if (b == -1) return 0;
        long r = a % b;
        if (r != 0 && ((r ^ b) < 0)) r += b;
        return r;
    }

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static long RemFixnumL(long a, long b)
    {
        if (b == 0) throw QuotientByZero(a);
        if ((ulong)(a | b) <= uint.MaxValue) return (uint)a % (uint)b;
        return b == -1 ? 0 : a % b;
    }

    /// <summary>Raw int64 FLOOR / TRUNCATE quotient for the compiler's unboxed
    /// fixnum path, where the destination is an int64: the one quotient that
    /// does not fit (most-negative / -1) throws OverflowException, as the other
    /// checked int64 operations do.</summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static long FloorFixnumL(long a, long b)
    {
        if (b == 0) throw QuotientByZero(a);
        // Both below 2^32 and non-negative: FLOOR is the unsigned 32-bit quotient (a 64-bit divide is several times
        // slower on x64), and with a constant divisor the JIT turns it into a multiplication.
        if ((ulong)(a | b) <= uint.MaxValue) return (uint)a / (uint)b;
        if (b == -1) return checked(-a);
        long q = Math.DivRem(a, b, out long r);
        if (r != 0 && ((r ^ b) < 0)) q--;
        return q;
    }

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static long TruncateFixnumL(long a, long b)
    {
        if (b == 0) throw QuotientByZero(a);
        if ((ulong)(a | b) <= uint.MaxValue) return (uint)a / (uint)b;
        return b == -1 ? checked(-a) : a / b;
    }

    /// <summary>Raw int64 CEILING quotient, as FloorFixnumL: the one that does not fit (most-negative / -1) throws
    /// OverflowException.</summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static long CeilingFixnumL(long a, long b)
    {
        if (b == 0) throw QuotientByZero(a);
        if ((ulong)(a | b) <= uint.MaxValue) { uint ua = (uint)a, ub = (uint)b; uint uq = ua / ub; return (ua != uq * ub) ? (long)uq + 1 : uq; }
        if (b == -1) return checked(-a);
        long q = Math.DivRem(a, b, out long r);
        if (r != 0 && ((r ^ b) >= 0)) q++;
        return q;
    }

    /// <summary>Raw int64 ROUND quotient (to even on a tie), as FloorFixnumL.</summary>
    public static long RoundFixnumL(long a, long b)
    {
        if (b == 0) throw QuotientByZero(a);
        if (b == -1) return checked(-a);
        long q = Math.DivRem(a, b, out long r);
        if (r != 0)
        {
            ulong ab = b == long.MinValue ? 1UL << 63 : (ulong)Math.Abs(b);
            ulong twice = (ulong)Math.Abs(r) * 2;
            if (twice > ab || (twice == ab && (q & 1) != 0)) q += ((r < 0) != (b < 0)) ? -1 : 1;
        }
        return q;
    }

    /// <summary>The primary value of (ROUND A B) for fixnum operands, boxed. Promotes the one overflowing quotient.</summary>
    public static LispObject RoundFixnumBoxed(long a, long b) =>
        b == -1 && a == long.MinValue ? Bignum.MakeInteger(-(System.Numerics.BigInteger)a)
        : Fixnum.Make(RoundFixnumL(a, b));

    /// <summary>The primary value of (FLOOR A B) / (TRUNCATE A B) for fixnum
    /// operands, boxed. Promotes the one overflowing quotient to a bignum.</summary>
    public static LispObject FloorFixnumBoxed(long a, long b) =>
        b == -1 && a == long.MinValue ? Bignum.MakeInteger(-(System.Numerics.BigInteger)a)
        : Fixnum.Make(FloorFixnumL(a, b));

    /// <summary>The primary value of (CEILING A B) for fixnum operands, boxed: the
    /// truncated quotient, one more when there is a remainder and the operands have
    /// the same sign. Promotes the one overflowing quotient to a bignum.</summary>
    public static LispObject CeilingFixnumBoxed(long a, long b)
    {
        if (b == 0) throw QuotientByZero(a);
        if (b == -1) return a == long.MinValue ? Bignum.MakeInteger(-(System.Numerics.BigInteger)a) : Fixnum.Make(-a);
        long q = a / b;
        long r = a - q * b;
        if (r != 0 && ((r ^ b) >= 0)) q++;
        return Fixnum.Make(q);
    }

    public static LispObject TruncateFixnumBoxed(long a, long b) =>
        b == -1 && a == long.MinValue ? Bignum.MakeInteger(-(System.Numerics.BigInteger)a)
        : Fixnum.Make(TruncateFixnumL(a, b));

    public static LispObject Mod(LispObject a, LispObject b)
    {
        if (a is Fixnum fa && b is Fixnum fb)
        {
            long av = fa.Value, bv = fb.Value;
            if (bv == 0) throw QuotientByZero(av);
            if ((ulong)(av | bv) <= uint.MaxValue) return Fixnum.Make((uint)av % (uint)bv);
            if (bv == -1) return Fixnum.Make(0);
            long r = av % bv;
            if (r != 0 && ((r ^ bv) < 0)) r += bv;
            return Fixnum.Make(r);
        }
        return Arithmetic.Mod(AsReal("MOD", a), AsReal("MOD", b));
    }

    public static LispObject Rem(LispObject a, LispObject b)
    {
        if (a is Fixnum fa && b is Fixnum fb)
        {
            long av = fa.Value, bv = fb.Value;
            if (bv == 0) throw QuotientByZero(av);
            if ((ulong)(av | bv) <= uint.MaxValue) return Fixnum.Make((uint)av % (uint)bv);
            return Fixnum.Make(bv == -1 ? 0 : av % bv);
        }
        return Arithmetic.Rem(AsReal("REM", a), AsReal("REM", b));
    }
    public static LispObject Gcd(LispObject a, LispObject b) => Arithmetic.Gcd(AsNumber("GCD", a), AsNumber("GCD", b));

    // FLOOR/TRUNCATE/CEILING/ROUND each come in two entries over one core. The
    // OP entry returns both values; the OPPRIMARY entry is what the peephole
    // swaps in when the call site is in single-value position, where the MvReturn
    // would be built and unwrapped in consecutive instructions.
    // FLOOR / TRUNCATE / CEILING / ROUND of a float by 1 (the one-argument form): the integer part
    // and the remainder are computed in the float's own format, without the rational arithmetic of the
    // general route. MODE 0 floor, 1 truncate, 2 ceiling, 3 round (to even). False for anything else
    // (another divisor, a ratio, a non-finite float), which takes the general route.
    private static bool FloatByOne(LispObject a, LispObject b, int mode, out LispObject q, out LispObject r)
    {
        q = r = null!;
        if (b is not Fixnum one || one.Value != 1) return false;
        if (a is DoubleFloat da)
        {
            double d = da.Value;
            if (double.IsNaN(d) || double.IsInfinity(d)) return false;
            double t = mode == 0 ? Math.Floor(d) : mode == 1 ? Math.Truncate(d)
                     : mode == 2 ? Math.Ceiling(d) : Math.Round(d, MidpointRounding.ToEven);
            q = Arithmetic.FloatToInteger(t);
            r = new DoubleFloat(t == 0 ? d : d - t);
            return true;
        }
        if (a is SingleFloat sa)
        {
            float f = sa.Value;
            if (float.IsNaN(f) || float.IsInfinity(f)) return false;
            double t = mode == 0 ? Math.Floor(f) : mode == 1 ? Math.Truncate(f)
                     : mode == 2 ? Math.Ceiling(f) : Math.Round(f, MidpointRounding.ToEven);
            q = Arithmetic.FloatToInteger(t);
            r = new SingleFloat(t == 0 ? f : (float)(f - t));
            return true;
        }
        return false;
    }

    // The integer part alone (the single-value call site), with no remainder object.
    private static bool FloatQuotientByOne(LispObject a, LispObject b, int mode, out LispObject q)
    {
        q = null!;
        if (b is not Fixnum one || one.Value != 1) return false;
        double d;
        if (a is DoubleFloat da) d = da.Value;
        else if (a is SingleFloat sa) d = sa.Value;
        else return false;
        if (double.IsNaN(d) || double.IsInfinity(d)) return false;
        double t = mode == 0 ? Math.Floor(d) : mode == 1 ? Math.Truncate(d)
                 : mode == 2 ? Math.Ceiling(d) : Math.Round(d, MidpointRounding.ToEven);
        q = Arithmetic.FloatToInteger(t);
        return true;
    }

    // ROUND of two fixnums (to even), in a long. False when the quotient could overflow or B is 0.
    private static bool TryRoundLong(long a, long b, out long q, out long r)
    {
        q = r = 0;
        if (b == 0 || (a == long.MinValue && b == -1)) return false;
        q = a / b;
        r = a % b;
        if (r != 0)
        {
            ulong ab = b == long.MinValue ? 1UL << 63 : (ulong)Math.Abs(b);
            ulong twice = (ulong)Math.Abs(r) * 2;
            if (twice > ab || (twice == ab && (q & 1) != 0))
            {
                bool neg = (r < 0) != (b < 0);
                q += neg ? -1 : 1;
                r -= neg ? -b : b;
            }
        }
        return true;
    }

    private static (LispObject Q, LispObject R) CeilingParts(LispObject a, LispObject b)
    {
        if (FloatByOne(a, b, 2, out var fq, out var fr)) return (fq, fr);
        return Arithmetic.Ceiling(AsReal("CEILING", a), AsReal("CEILING", b));
    }

    private static (LispObject Q, LispObject R) RoundParts(LispObject a, LispObject b)
    {
        if (a is Fixnum fa && b is Fixnum fb && TryRoundLong(fa.Value, fb.Value, out long rq, out long rr))
            return (Fixnum.Make(rq), Fixnum.Make(rr));
        if (FloatByOne(a, b, 3, out var fq, out var fr)) return (fq, fr);
        return Arithmetic.Round(AsReal("ROUND", a), AsReal("ROUND", b));
    }

    private static (LispObject Q, LispObject R) FloorParts(LispObject a, LispObject b)
    {
        if (FloatByOne(a, b, 0, out var fq, out var fr)) return (fq, fr);
        if (a is Fixnum fa && b is Fixnum fb)
        {
            long av = fa.Value, bv = fb.Value;
            if (bv == 0) throw QuotientByZero(av);
            if (bv == -1) return (Arithmetic.Negate(fa), Fixnum.Make(0));
            long q = Math.DivRem(av, bv, out long r);
            if (r != 0 && ((r ^ bv) < 0)) { q--; r += bv; }
            return (Fixnum.Make(q), Fixnum.Make(r));
        }
        return Arithmetic.Floor(AsReal("FLOOR", a), AsReal("FLOOR", b));
    }
    public static LispObject FloorOp(LispObject a, LispObject b)
    {
        var (q, r) = FloorParts(a, b);
        return MultipleValues.Values2(q, r);
    }
    public static LispObject FloorOpPrimary(LispObject a, LispObject b)
    {
        if (a is Fixnum pfa && b is Fixnum pfb) return FloorFixnumBoxed(pfa.Value, pfb.Value);
        if (FloatQuotientByOne(a, b, 0, out var fq)) return fq;
        if ((a is Ratio || b is Ratio) && SmallRational.TryDivide(a, b, 0, false, out var sqp, out _)) return sqp;
        var (q, r) = FloorParts(a, b);
        return MultipleValues.Values2Primary(q, r);
    }
    // The four rounding operations at the tail of a body whose caller passed a value mode (see
    // MultipleValues.TakeMode): PRIMARY returns the quotient alone, a capture publishes both values.
    public static LispObject FloorOpMode(LispObject a, LispObject b, int mode)
    {
        if (mode == MultipleValues.ModePrimary) return FloorOpPrimary(a, b);
        var (q, r) = FloorParts(a, b);
        return MultipleValues.Values2Mode(q, r, mode);
    }
    public static LispObject TruncateOpMode(LispObject a, LispObject b, int mode)
    {
        if (mode == MultipleValues.ModePrimary) return TruncateOpPrimary(a, b);
        var (q, r) = TruncateParts(a, b);
        return MultipleValues.Values2Mode(q, r, mode);
    }
    public static LispObject CeilingOpMode(LispObject a, LispObject b, int mode)
    {
        if (mode == MultipleValues.ModePrimary) return CeilingOpPrimary(a, b);
        var (q, r) = CeilingParts(a, b);
        return MultipleValues.Values2Mode(q, r, mode);
    }
    public static LispObject RoundOpMode(LispObject a, LispObject b, int mode)
    {
        if (mode == MultipleValues.ModePrimary) return RoundOpPrimary(a, b);
        var (q, r) = RoundParts(a, b);
        return MultipleValues.Values2Mode(q, r, mode);
    }
    public static LispObject FloorOpPair(LispObject a, LispObject b)
    {
        var (q, r) = FloorParts(a, b);
        return MultipleValues.Values2Pair(q, r);
    }

    private static (LispObject Q, LispObject R) TruncateParts(LispObject a, LispObject b)
    {
        if (FloatByOne(a, b, 1, out var fq, out var fr)) return (fq, fr);
        if (a is Fixnum fa && b is Fixnum fb)
        {
            long av = fa.Value, bv = fb.Value;
            if (bv == 0) throw QuotientByZero(av);
            if (bv == -1) return (Arithmetic.Negate(fa), Fixnum.Make(0));
            long q = av / bv;
            long r = av - q * bv;
            return (Fixnum.Make(q), Fixnum.Make(r));
        }
        return Arithmetic.Truncate(AsReal("TRUNCATE", a), AsReal("TRUNCATE", b));
    }
    public static LispObject TruncateOp(LispObject a, LispObject b)
    {
        var (q, r) = TruncateParts(a, b);
        return MultipleValues.Values2(q, r);
    }
    public static LispObject TruncateOpPrimary(LispObject a, LispObject b)
    {
        if (a is Fixnum pfa && b is Fixnum pfb) return TruncateFixnumBoxed(pfa.Value, pfb.Value);
        if (FloatQuotientByOne(a, b, 1, out var fq)) return fq;
        if ((a is Ratio || b is Ratio) && SmallRational.TryDivide(a, b, 1, false, out var sqp, out _)) return sqp;
        var (q, r) = TruncateParts(a, b);
        return MultipleValues.Values2Primary(q, r);
    }
    public static LispObject TruncateOpPair(LispObject a, LispObject b)
    {
        var (q, r) = TruncateParts(a, b);
        return MultipleValues.Values2Pair(q, r);
    }

    public static LispObject CeilingOp(LispObject a, LispObject b)
    {
        var (q, r) = CeilingParts(a, b);
        return MultipleValues.Values2(q, r);
    }
    public static LispObject CeilingOpPrimary(LispObject a, LispObject b)
    {
        if (a is Fixnum pfa && b is Fixnum pfb) return CeilingFixnumBoxed(pfa.Value, pfb.Value);
        if (FloatQuotientByOne(a, b, 2, out var fq)) return fq;
        if ((a is Ratio || b is Ratio) && SmallRational.TryDivide(a, b, 2, false, out var sqp, out _)) return sqp;
        var (q, r) = CeilingParts(a, b);
        return MultipleValues.Values2Primary(q, r);
    }
    public static LispObject CeilingOpPair(LispObject a, LispObject b)
    {
        var (q, r) = CeilingParts(a, b);
        return MultipleValues.Values2Pair(q, r);
    }
    public static LispObject RoundOp(LispObject a, LispObject b)
    {
        var (q, r) = RoundParts(a, b);
        return MultipleValues.Values2(q, r);
    }
    public static LispObject RoundOpPrimary(LispObject a, LispObject b)
    {
        if (a is Fixnum pfa && b is Fixnum pfb && TryRoundLong(pfa.Value, pfb.Value, out long pq, out _))
            return Fixnum.Make(pq);
        if (FloatQuotientByOne(a, b, 3, out var fq)) return fq;
        if ((a is Ratio || b is Ratio) && SmallRational.TryDivide(a, b, 3, false, out var sqp, out _)) return sqp;
        var (q, r) = RoundParts(a, b);
        return MultipleValues.Values2Primary(q, r);
    }
    public static LispObject RoundOpPair(LispObject a, LispObject b)
    {
        var (q, r) = RoundParts(a, b);
        return MultipleValues.Values2Pair(q, r);
    }
    public static LispObject Lcm(LispObject a, LispObject b) => Arithmetic.Lcm(AsNumber("LCM", a), AsNumber("LCM", b));

    /// <summary>The integer an integral float stands for: the first value of
    /// FLOOR, TRUNCATE, CEILING or ROUND of a float, given the float already
    /// rounded. An infinity or NaN signals as the generic entry does.</summary>
    public static LispObject FloatIntegerS(float t) =>
        float.IsInfinity(t) || float.IsNaN(t)
            ? Arithmetic.Truncate(new SingleFloat(t), Fixnum.Make(1)).quotient
            : Arithmetic.FloatToInteger(t);

    public static LispObject FloatIntegerD(double t) =>
        double.IsInfinity(t) || double.IsNaN(t)
            ? Arithmetic.Truncate(new DoubleFloat(t), Fixnum.Make(1)).quotient
            : Arithmetic.FloatToInteger(t);

    // Two-argument double rounding with the generic entries for non-finite quotients.
    private static LispObject FloatQuotientD(double a, double b, int mode)
    {
        double div = a / b;
        if (double.IsNaN(div) || double.IsInfinity(div))
        {
            var da = new DoubleFloat(a);
            var db = new DoubleFloat(b);
            return mode switch
            {
                0 => FloorParts(da, db).Q,
                1 => TruncateParts(da, db).Q,
                2 => CeilingParts(da, db).Q,
                _ => RoundParts(da, db).Q,
            };
        }
        double q = mode switch
        {
            0 => Math.Floor(div),
            1 => Math.Truncate(div),
            2 => Math.Ceiling(div),
            _ => Math.Round(div, MidpointRounding.ToEven),
        };
        return Arithmetic.FloatToInteger(q);
    }

    public static LispObject FloorQuotientD(double a, double b) => FloatQuotientD(a, b, 0);
    public static LispObject TruncateQuotientD(double a, double b) => FloatQuotientD(a, b, 1);
    public static LispObject CeilingQuotientD(double a, double b) => FloatQuotientD(a, b, 2);
    public static LispObject RoundQuotientD(double a, double b) => FloatQuotientD(a, b, 3);

    // FLOAT without and with a prototype, callable without an argument array.
    public static LispObject FloatDefault(LispObject x)
    {
        var n = AsNumber("FLOAT", x);
        if (n is SingleFloat || n is DoubleFloat) return n;
        return new SingleFloat(Arithmetic.ToSingleChecked(n, "FLOAT"));
    }

    public static LispObject FloatDouble(LispObject x) =>
        new DoubleFloat(Arithmetic.ToDoubleChecked(AsNumber("FLOAT", x), "FLOAT"));

    public static LispObject FloatSingle(LispObject x) =>
        new SingleFloat(Arithmetic.ToSingleChecked(AsNumber("FLOAT", x), "FLOAT"));

    // FLOAT-DIGITS: the format's digit count, a cached fixnum.
    public static LispObject FloatDigits(LispObject x) =>
        Fixnum.Make(FloatFormatDigits("FLOAT-DIGITS", x));

    // SCALE-FLOAT, raw and boxed. The scale saturates beyond the range either
    // format can use, as the registered entry does.
    private static int ScaleFloatCount(LispObject o)
    {
        if (o is not Fixnum && o is not Bignum)
            throw new LispErrorException(new LispTypeError(
                "SCALE-FLOAT: scale is not an integer", o, Startup.Sym("INTEGER")));
        return o is Fixnum f
            ? (int)Compat.Clamp(f.Value, -100000L, 100000L)
            : (((Bignum)o).Value.Sign < 0 ? -100000 : 100000);
    }

    public static LispObject ScaleFloat(LispObject x, LispObject n)
    {
        int k = ScaleFloatCount(n);
        return x switch
        {
            SingleFloat sf => new SingleFloat((float)Compat.ScaleB(sf.Value, k)),
            DoubleFloat df => new DoubleFloat(Compat.ScaleB(df.Value, k)),
            _ => throw new LispErrorException(new LispTypeError(
                     "SCALE-FLOAT: argument is not a float", x, Startup.Sym("FLOAT"))),
        };
    }

    public static LispObject ScaleFloatD(double x, long n) =>
        new DoubleFloat(Compat.ScaleB(x, (int)Compat.Clamp(n, -100000L, 100000L)));

    public static LispObject ScaleFloatS(float x, long n) =>
        new SingleFloat((float)Compat.ScaleB(x, (int)Compat.Clamp(n, -100000L, 100000L)));

    // COMPLEX of one or two numbers, direct so no argument array is built.
    public static LispObject MakeComplex1(LispObject real) =>
        Arithmetic.MakeComplexPublic(RealPartArg(real), Fixnum.Make(0));

    public static LispObject MakeComplex2(LispObject real, LispObject imag) =>
        Arithmetic.MakeComplexPublic(RealPartArg(real), RealPartArg(imag));

    /// <summary>A part of a complex is a real (CLHS COMPLEX): a complex argument would make a complex
    /// whose part is a complex.</summary>
    internal static Number RealPartArg(LispObject x)
    {
        var n = AsNumber("COMPLEX", x);
        if (n is LispComplex)
            throw new LispErrorException(new LispTypeError("COMPLEX: the argument must be a real", x, Startup.Sym("REAL")));
        return n;
    }

    // Helper: extract integer value as BigInteger (handles Fixnum and Bignum)
    internal static System.Numerics.BigInteger GetBigInt(LispObject a) =>
        a is Fixnum f ? (System.Numerics.BigInteger)f.Value :
        a is Bignum b ? b.Value :
        throw new LispErrorException(new LispTypeError("not an integer", a));

    // --- 64-bit modular integer lane --------------------------------------
    // The compiler computes an integer expression whose value is known to lie
    // in [0, 2^64) -- (ldb (byte 64 0) (+ a b)), (logand x #xFFFFFFFFFFFFFFFF),
    // a 64-bit rotate -- in a raw int64 holding the value's bits, so that an
    // (unsigned-byte 64) at or above 2^63 does not become a bignum at every
    // intermediate step. These are its entries.

    /// <summary>The low 64 bits of integer A, as an int64. Two's complement,
    /// so this is A modulo 2^64 for every integer: +, -, *, LOGAND, LOGIOR,
    /// LOGXOR, LOGNOT and a left shift of it agree with the same operation on
    /// A in the low 64 bits.</summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static long Low64(LispObject a) => a is Fixnum f ? f.Value : Low64Slow(a);

    private static long Low64Slow(LispObject a)
    {
        if (a is Bignum b)
        {
            var v = b.Value;
            if (v.Sign > 0 && v <= ulong.MaxValue) return (long)(ulong)v;
            return (long)(ulong)(v & ulong.MaxValue);
        }
        throw new LispErrorException(new LispTypeError("not an integer", a));
    }

    /// <summary>The high 64 bits of the 128-bit product of the unsigned words A and B,
    /// as the bits of an int64.</summary>
    public static long MulHiU64(long a, long b)
    {
#if NETSTANDARD2_0
        ulong x = (ulong)a, y = (ulong)b;
        ulong x0 = x & 0xFFFFFFFFUL, x1 = x >> 32, y0 = y & 0xFFFFFFFFUL, y1 = y >> 32;
        ulong p00 = x0 * y0, p01 = x0 * y1, p10 = x1 * y0, p11 = x1 * y1;
        ulong mid = (p00 >> 32) + (p01 & 0xFFFFFFFFUL) + (p10 & 0xFFFFFFFFUL);
        return (long)(p11 + (p01 >> 32) + (p10 >> 32) + (mid >> 32));
#else
        return (long)System.Math.BigMul((ulong)a, (ulong)b, out _);
#endif
    }

    /// <summary>The high 64 bits of the 128-bit two's-complement product of the int64
    /// values A and B, as the bits of an int64: the field (ldb (byte 64 64) (* a b)).</summary>
    public static long MulHiS64(long a, long b)
    {
#if NETSTANDARD2_0
        long hi = MulHiU64(a, b);
        if (a < 0) hi -= b;
        if (b < 0) hi -= a;
        return hi;
#else
        return System.Math.BigMul(a, b, out _);
#endif
    }

    /// <summary>The low SIZE bits of the word V (SIZE in [0, 64]), as the bits of an int64:
    /// (mask-field (byte size 0) v) for a value in [0, 2^64).</summary>
    public static long MaskLow64(long v, long size)
    {
        return size >= 64 ? v : v & ((1L << (int)size) - 1);
    }

    /// <summary>(mask-field (byte SIZE 0) V) for any integer V and SIZE in [0, 64].</summary>
    public static LispObject MaskFieldLow(LispObject v, LispObject size)
    {
        long n = ((Fixnum)size).Value;
        if (n >= 64 && v is Fixnum f0 && f0.Value >= 0) return v;
        System.Numerics.BigInteger b = v is Fixnum f ? f.Value
            : v is Bignum bg ? bg.Value
            : throw new LispErrorException(new LispTypeError("not an integer", v));
        var r = b & ((System.Numerics.BigInteger.One << (int)n) - 1);
        return Bignum.MakeInteger(r);
    }

    /// <summary>The two's-complement reading of the low BITS bits (32 or 64) of the
    /// integer A: what (logior (ldb (byte BITS-1 0) a) (- (mask-field (byte 1 BITS-1) a)))
    /// means for any integer.</summary>
    public static LispObject SignWrap(LispObject a, int bits)
    {
        long low = Low64(a);
        return Fixnum.Make(bits == 32 ? (long)(int)low : low);
    }

    /// <summary>(LOGAND X MASK) for a literal MASK in [0, 2^62): the raw int64 of X's low bits. X is any integer; a
    /// fixnum is masked as it is, a bignum by its two's complement bits, and anything else is the type error LOGAND
    /// signals. The store of an encoder's code into an octet vector (see COMPILE-%AREF-SET-FORM) reads it.</summary>
    public static long LogandMaskL(LispObject x, long mask)
    {
        if (x is Fixnum f) return f.Value & mask;
        if (x is Bignum b) return (long)(b.Value & new System.Numerics.BigInteger(mask));
        return ((Fixnum)Logand2(x, Fixnum.Make(mask))).Value;
    }

    /// <summary>LDB with a byte specifier known only at run time: a fixnum
    /// field of a fixnum here, anything else by the Lisp definition.</summary>
    public static LispObject Ldb(LispObject spec, LispObject x)
    {
        if (x is Bignum && spec is Cons bc && bc.Car is Fixnum bs && bs.Value >= 0 && bs.Value <= 62)
            return LdbField(x, (int)bs.Value, bc.Cdr);
        if (spec is Cons c && c.Car is Fixnum s && c.Cdr is Fixnum p && x is Fixnum f
            && s.Value >= 0 && p.Value >= 0)
        {
            long v = p.Value >= 63 ? (f.Value < 0 ? -1 : 0) : f.Value >> (int)p.Value;
            if (s.Value < 63) return Fixnum.Make(v & ((1L << (int)s.Value) - 1));
            if (v >= 0) return Fixnum.Make(v);
        }
        return ((LispFunction)Startup.Sym("LDB").Function!).Invoke2(spec, x);
    }

    /// <summary>(LDB (BYTE SIZE POS) X) with SIZE and POS known only at run time, and no byte specifier made:
    /// a SIZE from 0 to 62 reads the field as LdbField does, anything else is the definition.</summary>
    public static LispObject LdbSized(LispObject size, LispObject pos, LispObject x)
    {
        if (size is Fixnum s && s.Value >= 0 && s.Value <= 62)
            return LdbField(x, (int)s.Value, pos);
        // BYTE checks its arguments (non-negative integers) as the definition does
        var spec = ((LispFunction)Startup.Sym("BYTE").Function!).Invoke2(size, pos);
        return Ldb(spec, x);
    }

    /// <summary>(LDB (BYTE SIZE POS) X) for SIZE up to 62: the field of a fixnum by a shift and a mask, and of a
    /// bignum by reading the bytes that hold it (two's complement, the sign extended past its end), where the
    /// definition shifts the whole integer right and masks it, a bignum of the same size and a second one for
    /// the mask. Anything else, a POS that is no non-negative fixnum, or a SIZE past 62, takes the definition.</summary>
    public static LispObject LdbField(LispObject x, int size, LispObject pos)
    {
        if (pos is Fixnum pf && pf.Value >= 0 && size >= 0 && size <= 62)
        {
            long p = pf.Value;
            ulong mask = (1UL << size) - 1;
            if (x is Fixnum f)
            {
                long v = p >= 63 ? (f.Value < 0 ? -1 : 0) : f.Value >> (int)p;
                return Fixnum.Make((long)((ulong)v & mask));
            }
            if (x is Bignum bn && p < int.MaxValue / 2)
                return Fixnum.Make((long)(BigWindow(bn.Value, (int)p) & mask));
        }
        return LdbSlow(x, size, pos);
    }

    [MethodImpl(MethodImplOptions.NoInlining)]
    private static LispObject LdbSlow(LispObject x, int size, LispObject pos)
    {
        // BYTE rejects a position that is no non-negative integer, which a bare (size . pos) would not.
        // The definition of LDB, not Runtime.Ldb: that one comes back here for such a byte.
        var spec = ((LispFunction)Startup.Sym("BYTE").Function!).Invoke2(Fixnum.Make(size), pos);
        return ((LispFunction)Startup.Sym("LDB").Function!).Invoke2(spec, x);
    }

    /// <summary>The integer square root of N >= 0: the largest R with R*R &lt;= N. The square root with
    /// remainder is taken on a quarter of the bits, recursively, and finished by one division of half the
    /// size (Zimmermann's Karatsuba square root), where Newton's method from the bit length starts with one
    /// correct bit and divides the whole number about log2(bits) times.</summary>
    public static System.Numerics.BigInteger IsqrtBig(System.Numerics.BigInteger n)
    {
        SqrtRem(n, out var s, out _);
        return s;
    }

    private static void SqrtRem(System.Numerics.BigInteger n, out System.Numerics.BigInteger s, out System.Numerics.BigInteger rest)
    {
        if (n < (System.Numerics.BigInteger)(1L << 62))
        {
            long v = (long)n;
            long x = (long)System.Math.Sqrt((double)v);
            while (x * x > v) x--;
            while ((x + 1) * (x + 1) <= v) x++;
            s = x;
            rest = v - x * x;
            return;
        }
        long bits = (long)n.GetBitLength();
        int l = (int)((bits + 3) / 4);
        // The recursion needs the top quarter to be at least a quarter of its range: shift by two bits when the
        // number is one or two bits short of 4*l.
        int t = bits <= 4L * l - 2 ? 1 : 0;
        var m = n << (2 * t);
        var mask = (System.Numerics.BigInteger.One << l) - 1;
        SqrtRem(m >> (2 * l), out var s1, out var r1);
        var a1 = (m >> l) & mask;
        var a0 = m & mask;
        var q = System.Numerics.BigInteger.DivRem((r1 << l) + a1, s1 << 1, out var u);
        var sm = (s1 << l) + q;
        var remm = (u << l) + a0 - q * q;
        if (remm.Sign < 0)
        {
            remm += (sm << 1) - 1;
            sm -= 1;
        }
        if (t == 0) { s = sm; rest = remm; return; }
        s = sm >> t;
        rest = n - s * s;
    }

    /// <summary>The 64 bits of B (two's complement, sign extended without end) starting at bit POS.</summary>
    private static ulong BigWindow(System.Numerics.BigInteger b, int pos)
    {
#if NET8_0_OR_GREATER
        if (s_bigWindowFast) return BigWindowFast(b, pos);
#endif
        return BigWindowBytes(b, pos);
    }

    /// <summary>BigWindow through the byte image of B (a copy of the whole number).</summary>
    private static ulong BigWindowBytes(System.Numerics.BigInteger b, int pos)
    {
        int byteStart = pos >> 3;
        int shift = pos & 7;
#if NETSTANDARD2_0
        var bytes = b.ToByteArray();
        int n = bytes.Length;
        byte fill = b.Sign < 0 ? (byte)0xFF : (byte)0;
        ulong w = 0;
        for (int i = 0; i < 8; i++)
        {
            int at = byteStart + i;
            w |= (ulong)(at < n ? bytes[at] : fill) << (8 * i);
        }
        if (shift != 0)
        {
            ulong hi = (ulong)(byteStart + 8 < n ? bytes[byteStart + 8] : fill);
            w = (w >> shift) | (hi << (64 - shift));
        }
        return w;
#else
        int n = b.GetByteCount();
        byte fill = b.Sign < 0 ? (byte)0xFF : (byte)0;
        byte[]? rented = null;
        System.Span<byte> buf = n <= 512 ? stackalloc byte[512] : new System.Span<byte>(rented = System.Buffers.ArrayPool<byte>.Shared.Rent(n));
        try
        {
            b.TryWriteBytes(buf, out int written);
            ulong w = 0;
            for (int i = 0; i < 8; i++)
            {
                int at = byteStart + i;
                w |= (ulong)(at < written ? buf[at] : fill) << (8 * i);
            }
            if (shift != 0)
            {
                ulong hi = (ulong)(byteStart + 8 < written ? buf[byteStart + 8] : fill);
                w = (w >> shift) | (hi << (64 - shift));
            }
            return w;
        }
        finally { if (rented != null) System.Buffers.ArrayPool<byte>.Shared.Return(rented); }
#endif
    }

#if NET8_0_OR_GREATER
    // BigInteger keeps a number beyond int32 as its sign (+1 / -1) and the little-endian 32-bit limbs of
    // its magnitude. The field accessors read them in place, so a window of a bignum costs a few loads where
    // the byte image copies the whole number. The first use checks the layout against the byte image; any
    // difference (a runtime that keeps its numbers otherwise) turns the fast path off.
    [System.Runtime.CompilerServices.UnsafeAccessor(System.Runtime.CompilerServices.UnsafeAccessorKind.Field, Name = "_bits")]
    private static extern ref uint[]? BigBits(ref System.Numerics.BigInteger b);

    [System.Runtime.CompilerServices.UnsafeAccessor(System.Runtime.CompilerServices.UnsafeAccessorKind.Field, Name = "_sign")]
    private static extern ref int BigSign(ref System.Numerics.BigInteger b);

    // Checked on the first bignum window read, not at class initialisation: the check
    // builds BigInteger lists and compiles their generic code, which every start-up
    // would otherwise pay for.
    private static int s_bigWindowFastState;   // 0 unchecked, 1 usable, 2 not usable
    private static bool s_bigWindowFast
    {
        get
        {
            int st = s_bigWindowFastState;
            if (st == 0) s_bigWindowFastState = st = BigWindowSelfTest() ? 1 : 2;
            return st == 1;
        }
    }

    private static ulong BigWindowFast(System.Numerics.BigInteger b, int pos)
    {
        uint[]? m = BigBits(ref b);
        if (m == null) return BigWindowBytes(b, pos);   // a value of 32 bits or less
        bool neg = BigSign(ref b) < 0;
        int i = pos >> 5, sh = pos & 31;
        int len = m.Length;
        ulong l0 = i < len ? m[i] : 0, l1 = i + 1 < len ? m[i + 1] : 0, l2 = i + 2 < len ? m[i + 2] : 0;
        ulong w = (l0 | (l1 << 32)) >> sh;
        if (sh != 0) w |= l2 << (64 - sh);
        if (!neg) return w;
        // Two's complement of a negative number is the complement of its magnitude less one: the borrow
        // reaches the window only when every bit of the magnitude below POS is zero.
        bool lowZero = true;
        for (int k = 0; k < i && k < len; k++)
            if (m[k] != 0) { lowZero = false; break; }
        if (lowZero && i < len && sh != 0 && (m[i] & ((1u << sh) - 1)) != 0) lowZero = false;
        if (lowZero && i >= len) lowZero = false;   // the magnitude has bits, all of them below POS
        return ~(w - (lowZero ? 1UL : 0UL));
    }

    private static bool BigWindowSelfTest()
    {
        try
        {
            var rnd = new System.Random(12345);
            var vals = new System.Collections.Generic.List<System.Numerics.BigInteger>();
            var one = System.Numerics.BigInteger.One;
            foreach (int bits in new[] { 63, 64, 65, 96, 128, 200, 521, 1024 })
            {
                var v = (one << bits) + rnd.NextInt64();
                vals.Add(v); vals.Add(-v); vals.Add(one << bits); vals.Add(-(one << bits));
                vals.Add((one << bits) - 1); vals.Add(-((one << bits) - 1));
            }
            foreach (var v in vals)
                foreach (int pos in new[] { 0, 1, 7, 8, 31, 32, 33, 63, 64, 65, 100, 127, 128, 200, 521, 700, 1100 })
                    if (BigWindowFast(v, pos) != BigWindowBytes(v, pos)) return false;
            return true;
        }
        catch (System.Exception) { return false; }
    }
#endif

    /// <summary>DPB with a byte specifier known only at run time.</summary>
    public static LispObject Dpb(LispObject value, LispObject spec, LispObject x)
    {
        if (spec is Cons c && c.Car is Fixnum s && c.Cdr is Fixnum p
            && value is Fixnum v && x is Fixnum f
            && s.Value >= 0 && p.Value >= 0 && s.Value + p.Value <= 63)
        {
            long mask = ((1L << (int)s.Value) - 1) << (int)p.Value;
            return Fixnum.Make((f.Value & ~mask) | ((v.Value << (int)p.Value) & mask));
        }
        return ((LispFunction)Startup.Sym("DPB").Function!).Invoke3(value, spec, x);
    }

    /// <summary>True when A is an integer in [0, 2^64), so that its bits are
    /// its value.</summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static bool IsU64(LispObject a) =>
        a is Fixnum f ? f.Value >= 0 : IsU64Big(a);

    private static bool IsU64Big(LispObject a) =>
        a is Bignum b && b.Value.Sign > 0 && b.Value <= ulong.MaxValue;

    /// <summary>The integer in [0, 2^64) whose bits BITS holds.</summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static LispObject BoxU64(long bits) =>
        bits >= 0 ? Fixnum.Make(bits) : BoxU64Big(bits);

    private static LispObject BoxU64Big(long bits) =>
        new Bignum(new System.Numerics.BigInteger((ulong)bits));

    /// <summary>Left shift of the 64-bit value BITS by COUNT (non-negative),
    /// modulo 2^64; 64 or more gives 0.</summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static long ShlU64(long bits, long count) =>
        count >= 64 ? 0 : bits << (int)count;

    /// <summary>Logical right shift of the 64-bit value BITS by COUNT
    /// (non-negative); 64 or more gives 0.</summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static long ShrU64(long bits, long count) =>
        count >= 64 ? 0 : (long)((ulong)bits >> (int)count);

    /// <summary>The 32-bit value X (in [0, 2^32)) rotated left by COUNT mod 32.</summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static long RotateLeft32(long x, long count) =>
        Compat.RotateLeft((uint)x, (int)count & 31);

    /// <summary>The 64-bit value BITS rotated left by COUNT mod 64.</summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static long RotateLeft64(long bits, long count) =>
        (long)Compat.RotateLeft((ulong)bits, (int)count & 63);

    /// <summary>ROTATE-BYTE as in sb-rotate-byte: the bits of INTEGER in the
    /// field SPEC rotated left by COUNT (right when negative), the other bits
    /// unchanged.</summary>
    public static LispObject RotateByte(LispObject count, LispObject spec, LispObject integer)
    {
        if (spec is not Cons c || c.Car is not Fixnum s || c.Cdr is not Fixnum p
            || s.Value < 0 || p.Value < 0)
            throw new LispErrorException(new LispTypeError("ROTATE-BYTE: not a byte specifier", spec));
        if (count is not (Fixnum or Bignum))
            throw new LispErrorException(new LispTypeError("ROTATE-BYTE: not an integer", count, Startup.Sym("INTEGER")));
        if (integer is not (Fixnum or Bignum))
            throw new LispErrorException(new LispTypeError("ROTATE-BYTE: not an integer", integer, Startup.Sym("INTEGER")));
        long size = s.Value, pos = p.Value;
        if (size == 0) return integer;
        int k = count is Fixnum cf
            ? (int)(((cf.Value % size) + size) % size)
            : (int)(long)(((((Bignum)count).Value % size) + size) % size);
        if (k == 0) return integer;
        if (integer is Fixnum f && size + pos <= 63)
        {
            ulong mask = (1UL << (int)size) - 1;
            ulong field = ((ulong)f.Value >> (int)pos) & mask;
            ulong rot = ((field << k) | (field >> (int)(size - k))) & mask;
            return Fixnum.Make((f.Value & ~(long)(mask << (int)pos)) | (long)(rot << (int)pos));
        }
        var x = integer is Fixnum xf ? new System.Numerics.BigInteger(xf.Value) : ((Bignum)integer).Value;
        var bmask = (System.Numerics.BigInteger.One << (int)size) - 1;
        var bfield = (x >> (int)pos) & bmask;
        var brot = ((bfield << k) | (bfield >> (int)(size - k))) & bmask;
        return MakeInteger((x & ~(bmask << (int)pos)) | (brot << (int)pos));
    }

    // Helper: return Fixnum if result fits in long, else Bignum
    private static LispObject MakeInteger(System.Numerics.BigInteger n) => Bignum.MakeInteger(n);

    // Binary bitwise operations: avoid LispObject[] allocation for common 2-arg case
    /// <summary>The value of a non-negative integer of at most 64 bits, without a BigInteger operation.</summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    private static bool TryU64(LispObject o, out ulong v)
    {
        if (o is Fixnum f) { v = (ulong)f.Value; return f.Value >= 0; }
        if (o is Bignum b && b.Value.Sign > 0 && b.Value.GetBitLength() <= 64) { v = (ulong)b.Value; return true; }
        v = 0;
        return false;
    }

    private static LispObject MakeU64(ulong v)
        => v <= long.MaxValue ? Fixnum.Make((long)v) : new Bignum(new System.Numerics.BigInteger(v));

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static LispObject Logior2(LispObject a, LispObject b)
    {
        if (a is Fixnum fa && b is Fixnum fb)
            return Fixnum.Make(fa.Value | fb.Value);
        if (TryU64(a, out var ua) && TryU64(b, out var ub)) return MakeU64(ua | ub);
        if (IsPlainInteger(a) && IsPlainInteger(b))
            return MakeInteger(GetBigInt(a) | GetBigInt(b));
        return FlagsEnumOps.Or2(a, b);   // a [Flags] enum, or the not-an-integer error
    }
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static LispObject Logand2(LispObject a, LispObject b)
    {
        if (a is Bignum wideA && TryU64(b, out var maskB) && b is Bignum) return MakeU64(BigWindow(wideA.Value, 0) & maskB);
        if (b is Bignum wideB && TryU64(a, out var maskA) && a is Bignum) return MakeU64(BigWindow(wideB.Value, 0) & maskA);
        if (a is Fixnum fa)
        {
            if (b is Fixnum fb) return Fixnum.Make(fa.Value & fb.Value);
            if (fa.Value >= 0 && b is Bignum bb) return Fixnum.Make(Compat.LowBits(bb.Value) & fa.Value);
        }
        else if (b is Fixnum fb && fb.Value >= 0 && a is Bignum ba)
            return Fixnum.Make(Compat.LowBits(ba.Value) & fb.Value);
        if (IsPlainInteger(a) && IsPlainInteger(b))
            return MakeInteger(GetBigInt(a) & GetBigInt(b));
        return FlagsEnumOps.And2(a, b);
    }
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static LispObject Logxor2(LispObject a, LispObject b)
    {
        if (a is Fixnum fa && b is Fixnum fb)
            return Fixnum.Make(fa.Value ^ fb.Value);
        if (TryU64(a, out var ua) && TryU64(b, out var ub)) return MakeU64(ua ^ ub);
        if (IsPlainInteger(a) && IsPlainInteger(b))
            return MakeInteger(GetBigInt(a) ^ GetBigInt(b));
        return FlagsEnumOps.Xor2(a, b);
    }

    // Bitwise logical operations: fixnum fast paths avoid BigInteger allocation
    public static LispObject Logior(LispObject[] args)
    {
        if (args.Length == 2 && args[0] is Fixnum f0 && args[1] is Fixnum f1)
            return Fixnum.Make(f0.Value | f1.Value);
        // All-fixnum fast path
        bool allFixnum = true;
        long result = 0;
        foreach (var a in args)
        {
            if (a is Fixnum f) result |= f.Value;
            else { allFixnum = false; break; }
        }
        if (allFixnum) return Fixnum.Make(result);
        var big = System.Numerics.BigInteger.Zero;
        foreach (var a in args)
        {
            if (a is LispDotNetObject) return FlagsEnumOps.Or(args);   // a [Flags] enum, or the error
            big |= GetBigInt(a);
        }
        return MakeInteger(big);
    }
    public static LispObject Logand(LispObject[] args)
    {
        if (args.Length == 2 && args[0] is Fixnum f0 && args[1] is Fixnum f1)
            return Fixnum.Make(f0.Value & f1.Value);
        bool allFixnum = true;
        long result = -1; // identity for AND
        foreach (var a in args)
        {
            if (a is Fixnum f) result &= f.Value;
            else { allFixnum = false; break; }
        }
        if (allFixnum) return Fixnum.Make(result);
        bool masked = false, allInteger = true;
        result = -1;
        foreach (var a in args)
        {
            if (a is Fixnum f) { result &= f.Value; if (f.Value >= 0) masked = true; }
            else if (a is Bignum b) result &= Compat.LowBits(b.Value);
            else { allInteger = false; break; }
        }
        if (masked && allInteger) return Fixnum.Make(result);
        var big = new System.Numerics.BigInteger(-1);
        foreach (var a in args)
        {
            if (a is LispDotNetObject) return FlagsEnumOps.And(args);   // a [Flags] enum, or the error
            big &= GetBigInt(a);
        }
        return MakeInteger(big);
    }
    public static LispObject Logxor(LispObject[] args)
    {
        if (args.Length == 2 && args[0] is Fixnum f0 && args[1] is Fixnum f1)
            return Fixnum.Make(f0.Value ^ f1.Value);
        bool allFixnum = true;
        long result = 0;
        foreach (var a in args)
        {
            if (a is Fixnum f) result ^= f.Value;
            else { allFixnum = false; break; }
        }
        if (allFixnum) return Fixnum.Make(result);
        var big = System.Numerics.BigInteger.Zero;
        foreach (var a in args)
        {
            if (a is LispDotNetObject) return FlagsEnumOps.Xor(args);   // a [Flags] enum, or the error
            big ^= GetBigInt(a);
        }
        return MakeInteger(big);
    }
    /// <summary>LOGTEST: true when the two integers share a 1 bit.</summary>
    public static LispObject Logtest(LispObject a, LispObject b)
    {
        a = Primary(a); b = Primary(b);
        // Two fixnums: one AND, no BigInteger.
        if (a is Fixnum fa && b is Fixnum fb)
            return (fa.Value & fb.Value) != 0 ? T.Instance : Nil.Instance;
        if (!IsPlainInteger(a) || !IsPlainInteger(b))
            return FlagsEnumOps.Test(a, b);
        var ai = GetBigInt(a);
        var bi = GetBigInt(b);
        return (ai & bi) != System.Numerics.BigInteger.Zero ? T.Instance : Nil.Instance;
    }

    // Sealed-class tests only, so the integer paths pay nothing for the enum support.
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    private static bool IsPlainInteger(LispObject a) => a is Fixnum || a is Bignum;

    public static LispObject Lognot(LispObject a) =>
        a is Fixnum f ? Fixnum.Make(~f.Value)
        : FlagsEnumOps.IsEnum(a) ? FlagsEnumOps.Not(a)
        : MakeInteger(~GetBigInt(a));

    /// <summary>LOGCOUNT: the number of 1 bits of a non-negative integer, of 0
    /// bits of a negative one (two's complement), by population count rather
    /// than one generic subtract-and-mask step per bit.</summary>
    public static LispObject Logcount(LispObject a)
    {
        if (a is Fixnum f)
        {
            long v = f.Value < 0 ? ~f.Value : f.Value;
            return Fixnum.Make(Compat.PopCount((ulong)v));
        }
        if (a is Bignum b)
        {
            var v = b.Value.Sign < 0 ? -b.Value - 1 : b.Value;
            long count = 0;
            foreach (var by in v.ToByteArray())
                count += Compat.PopCount(by);
            return Fixnum.Make(count);
        }
        throw new LispErrorException(new LispTypeError("LOGCOUNT: not an integer", a, Startup.Sym("INTEGER")));
    }
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    /// <summary>
    /// Left-shift a native int64 by a non-negative constant count, promoting to
    /// Bignum on overflow. Used by compile-ash-fast for fixnum-typed bases so a
    /// raw CIL `shl` (which masks count mod 64 and silently overflows) is never
    /// emitted. count must be >= 0 (caller guarantees; negative shifts use SHR).
    /// </summary>
    public static LispObject AshLeftLong(long value, int count)
    {
        if (value == 0 || count == 0) return Fixnum.Make(value);
        if (count < 63)
        {
            if (value > 0 && value <= (long.MaxValue >> count)) return Fixnum.Make(value << count);
            if (value < 0 && value >= (long.MinValue >> count)) return Fixnum.Make(value << count);
        }
        // count >= 63 or the shift would overflow int64: do it in BigInteger.
        return Bignum.MakeInteger((System.Numerics.BigInteger)value << count);
    }

    public static LispObject Ash(LispObject integer, LispObject count)
    {
        integer = Primary(integer); count = Primary(count);
        // Fixnum fast path: avoid BigInteger allocation for common case
        if (integer is Fixnum fi && count is Fixnum fc)
        {
            long n = fi.Value;
            long c = fc.Value;
            if (n == 0) return Fixnum.Make(0);
            if (c >= 0 && c < 63)
            {
                // Check for overflow: if shifting would exceed long range, fall through to BigInteger
                if (c == 0) return integer;
                int shift = (int)c;
                // Safe if high bits won't be lost
                if (n > 0 && n <= (long.MaxValue >> shift))
                    return Fixnum.Make(n << shift);
                if (n < 0 && n >= (long.MinValue >> shift))
                    return Fixnum.Make(n << shift);
                // Fall through to BigInteger path
            }
            else if (c < 0 && c > -64)
            {
                return Fixnum.Make(n >> (int)(-c));
            }
            else if (c <= -64)
            {
                return n < 0 ? Fixnum.Make(-1) : Fixnum.Make(0);
            }
        }
        if (integer is Bignum && count is Fixnum cu && TryU64(integer, out var ux))
        {
            long cc = cu.Value;
            if (cc <= -64) return Fixnum.Make(0);
            if (cc < 0) return MakeU64(ux >> (int)(-cc));
        }
        System.Numerics.BigInteger bn = integer is Fixnum fi2 ? fi2.Value :
            integer is Bignum bi ? bi.Value :
            throw new LispErrorException(new LispTypeError("ASH: not an integer", integer));
        System.Numerics.BigInteger bc = count is Fixnum fc2 ? fc2.Value :
            count is Bignum bci ? bci.Value :
            throw new LispErrorException(new LispTypeError("ASH: count not an integer", count));
        if (bn.IsZero) return Fixnum.Make(0);
        System.Numerics.BigInteger result;
        if (bc >= 0)
        {
            if (bc > int.MaxValue)
                throw new LispErrorException(new LispError("ASH: shift count too large"));
            result = bn << (int)bc;
        }
        else
        {
            if (-bc > int.MaxValue)
                return bn < 0 ? Fixnum.Make(-1) : Fixnum.Make(0);
            result = bn >> (int)(-bc);
        }
        if (result >= long.MinValue && result <= long.MaxValue)
            return Fixnum.Make((long)result);
        return Bignum.MakeInteger(result);
    }
    public static LispObject IntegerLength(LispObject obj)
    {
        if (obj is Fixnum f)
        {
            long v = f.Value < 0 ? ~f.Value : f.Value;
            // Bit length by halving; System.Numerics.BitOperations is not in netstandard2.0.
            ulong u = (ulong)v;
            int bits = 0;
            if (u >= 1UL << 32) { bits += 32; u >>= 32; }
            if (u >= 1UL << 16) { bits += 16; u >>= 16; }
            if (u >= 1UL << 8) { bits += 8; u >>= 8; }
            if (u >= 1UL << 4) { bits += 4; u >>= 4; }
            if (u >= 1UL << 2) { bits += 2; u >>= 2; }
            if (u >= 1UL << 1) { bits += 1; u >>= 1; }
            return Fixnum.Make(bits + (int)u);
        }
        System.Numerics.BigInteger n = obj switch
        {
            Bignum b => b.Value,
            _ => throw new LispErrorException(new LispTypeError("INTEGER-LENGTH: not an integer", obj, Startup.Sym("INTEGER")))
        };
        if (n.IsZero) return Fixnum.Make(0);
        if (n < 0) n = ~n;
        return Fixnum.Make((int)n.GetBitLength());
    }

    /// <summary>EVENP / ODDP of an integer already known to be one (the compiler tests INTEGERP first).</summary>
    public static LispObject IntegerEvenp(LispObject n)
        => (n is Fixnum f ? (f.Value & 1L) == 0 : n is Bignum b ? b.Value.IsEven : ModTwoIsZero(n)) ? T.Instance : Nil.Instance;

    private static bool ModTwoIsZero(LispObject n) => Mod(n, Fixnum.Make(2)) is Fixnum m && m.Value == 0;

    public static LispObject Logbitp(LispObject index, LispObject integer)
    {
        // A small index into a fixnum, or into a bignum: the bit is the parity of the integer shifted down.
        if (index is Fixnum fidx && fidx.Value >= 0 && fidx.Value <= int.MaxValue)
        {
            int bi0 = (int)fidx.Value;
            if (integer is Fixnum fn)
                return ((bi0 >= 63 ? (fn.Value < 0 ? 1L : 0L) : (fn.Value >> bi0) & 1L) != 0) ? T.Instance : Nil.Instance;
            if (integer is Bignum bn)
                return (bn.Value >> bi0).IsEven ? Nil.Instance : T.Instance;
        }
        System.Numerics.BigInteger bitIdx = index is Fixnum fi ? fi.Value :
            index is Bignum bi ? bi.Value :
            throw new LispErrorException(new LispTypeError("LOGBITP: not a non-negative integer", index));
        var n = GetBigInt(integer);
        if (bitIdx < 0)
            throw new LispErrorException(new LispTypeError("LOGBITP: index must be non-negative", index));
        if (bitIdx > int.MaxValue)
            // For very large bit index, the sign bit determines the result
            return n < 0 ? T.Instance : Nil.Instance;
        return (n & (System.Numerics.BigInteger.One << (int)bitIdx)) != 0 ? T.Instance : Nil.Instance;
    }

    // CL documentation storage: (symbol, doc-type-string) -> LispObject
    // ConcurrentDictionary: (setf documentation) on separate threads writes this
    // while documentation reads it: a plain Dictionary corrupts under concurrent write.
    private static System.Collections.Concurrent.ConcurrentDictionary<(string sym, string docType), LispObject>? _lz__docs;
    private static System.Collections.Concurrent.ConcurrentDictionary<(string sym, string docType), LispObject> _docs => System.Threading.Volatile.Read(ref _lz__docs) ?? System.Threading.Interlocked.CompareExchange(ref _lz__docs, new(), null) ?? _lz__docs!;

    // Function docstrings from [LispDoc] attributes, keyed by the symbol itself
    // (Symbol does not override Equals, so this is an identity table). Keying by
    // the bare name would hand the docstring to every same-named symbol in any
    // other package, including shadowing and uninterned ones.
    private static readonly System.Collections.Concurrent.ConcurrentDictionary<Symbol, LispObject> _functionDocs = new();

    // Called by GeneratedDocs.Register() (source-generated from [LispDoc] attributes),
    // after every built-in function has been registered. LISPNAME must be
    // package-qualified ("PKG:NAME") and name an existing symbol: a name that does
    // not resolve is a mistake in the attribute, so it fails startup rather than
    // dropping the docstring without a word.
    internal static void SetFunctionDoc(string lispName, string docstring)
    {
        int colon = lispName.IndexOf(':');
        if (colon <= 0)
            throw new InvalidOperationException($"[LispDoc(\"{lispName}\")]: the name must be package-qualified (PKG:NAME)");
        var pkgName = lispName.Substring(0, colon);
        var symName = lispName.Substring(colon + 1).TrimStart(':');
        var pkg = Package.FindPackage(pkgName)
            ?? throw new InvalidOperationException($"[LispDoc(\"{lispName}\")]: no package named {pkgName}");
        var (sym, status) = pkg.FindSymbol(symName);
        if (status == SymbolStatus.None)
            throw new InvalidOperationException($"[LispDoc(\"{lispName}\")]: no symbol {symName} in package {pkgName}");
        _functionDocs[sym] = new LispString(docstring);
    }

    // Logical pathname translations: host name (uppercase) -> list of (from to) translation rules
    // ConcurrentDictionary: (setf logical-pathname-translations) writes this while
    // pathname translation reads it; concurrent write corrupts a plain Dictionary.
    internal static readonly System.Collections.Concurrent.ConcurrentDictionary<string, LispObject> _logicalPathnameTranslations = new(StringComparer.OrdinalIgnoreCase);

    public static LispObject LogicalPathnameTranslations(LispObject host)
    {
        var hostName = host is LispString s ? s.Value : host is LispVector v && v.IsCharVector ? v.ToCharString() : host.ToString();
        hostName = hostName.ToUpperInvariant();
        // CLHS: host must name a logical host that has already been defined.
        // Libraries probe for a host by catching this error, so returning NIL
        // here silently skips their initialization.
        if (!_logicalPathnameTranslations.TryGetValue(hostName, out var val))
            throw new LispErrorException(new LispTypeError(
                $"LOGICAL-PATHNAME-TRANSLATIONS: logical host not yet defined: {hostName}",
                host, Startup.Sym("LOGICAL-HOST")));
        return val;
    }

    /// <summary>
    /// The logical host SYS, which SBCL and other implementations predefine and
    /// portable code probes for (e.g. (logical-pathname "SYS:SRC;")). It names
    /// the dotcl installation: SYS:CONTRIB; is the contrib tree REQUIRE loads
    /// from, and SYS:SRC; the directory above it (the source tree in a
    /// development checkout, the package root when installed). Where no contrib
    /// tree is found, the runtime's own directory stands in.
    /// </summary>
    internal static void DefineSysLogicalHost()
    {
        if (_logicalPathnameTranslations.ContainsKey("SYS")) return;
        string root = ContribParent(Array.Empty<LispObject>()) is LispPathname rp
            ? rp.ToNamestring()
            : AppContext.BaseDirectory;
        root = root.Replace('\\', '/');
        if (!root.EndsWith('/')) root += "/";
        LispObject Rule(string from, string to)
            => List(new LispString(from), LispPathname.FromString(to));
        _logicalPathnameTranslations["SYS"] = List(
            Rule("SYS:CONTRIB;**;*.*.*", root + "contrib/**/*.*"),
            Rule("SYS:SRC;**;*.*.*", root + "**/*.*"));
    }

    public static LispObject SetLogicalPathnameTranslations(LispObject host, LispObject translations)
    {
        var hostName = host is LispString s ? s.Value : host is LispVector v && v.IsCharVector ? v.ToCharString() : host.ToString();
        hostName = hostName.ToUpperInvariant();
        _logicalPathnameTranslations[hostName] = translations;
        return translations;
    }

    /// <summary>
    /// Check if a string looks like a logical pathname (contains ":" with all-uppercase host before it).
    /// </summary>
    public static bool IsLogicalPathnameString(string s)
    {
        int colonPos = s.IndexOf(':');
        if (colonPos <= 0) return false;
        string host = s[..colonPos];
        // Check if host name has translations registered
        return _logicalPathnameTranslations.ContainsKey(host.ToUpperInvariant());
    }

    /// <summary>
    /// CLHS 19.3.1: a logical pathname namestring must carry a host, and that host
    /// must already be defined as a logical host. Without the second half a
    /// "HOST:NAME" string for an unknown host silently becomes a file name.
    /// </summary>
    private static void CheckLogicalPathnameNamestring(string str, LispObject thing)
    {
        int colonPos = str.IndexOf(':');
        if (colonPos <= 0)
            throw new LispErrorException(new LispTypeError(
                "LOGICAL-PATHNAME: not a valid logical pathname namestring", thing,
                Startup.Sym("LOGICAL-PATHNAME")));
        if (!_logicalPathnameTranslations.ContainsKey(str[..colonPos]))
            throw new LispErrorException(new LispTypeError(
                $"LOGICAL-PATHNAME: logical host not yet defined: {str[..colonPos].ToUpperInvariant()}",
                thing, Startup.Sym("LOGICAL-PATHNAME")));
        if (!IsLogicalNamestringSyntax(str[(str.IndexOf(':') + 1)..]))
            throw new LispErrorException(new LispTypeError(
                "LOGICAL-PATHNAME: not a valid logical pathname namestring (CLHS 19.3.1)", thing,
                Startup.Sym("LOGICAL-PATHNAME")));
    }

    /// <summary>The text after the host of a logical namestring (CLHS 19.3.1): an optional leading ;, then
    /// directory words each ended by ;, then name[.type[.version]]. A word is letters, digits, - and *
    /// (nothing else, and not empty); a version is a positive integer, * or NEWEST.</summary>
    private static bool IsLogicalNamestringSyntax(string rest)
    {
        static bool Word(string w)
        {
            if (w.Length == 0) return false;
            foreach (char c in w)
                if (!((c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c == '-' || c == '*'))
                    return false;
            return true;
        }
        if (rest.StartsWith(';')) rest = rest[1..];
        var parts = rest.Split(';');
        for (int i = 0; i < parts.Length - 1; i++)
            if (!Word(parts[i])) return false;
        var file = parts[^1];
        if (file.Length == 0) return true;
        var pieces = file.Split('.');
        if (pieces.Length > 3) return false;
        foreach (var p in pieces)
            if (!Word(p)) return false;
        if (pieces.Length == 3)
        {
            var v = pieces[2];
            if (v == "*" || v.Equals("NEWEST", StringComparison.OrdinalIgnoreCase)) return true;
            if (!v.All(ch => ch >= '0' && ch <= '9') || v.TrimStart('0').Length == 0) return false;
        }
        return true;
    }

    public static LispObject LogicalPathname(LispObject thing)
    {
        if (thing is LispLogicalPathname) return thing;
        if (thing is LispString s)
        {
            CheckLogicalPathnameNamestring(s.Value, thing);
            return LispLogicalPathname.FromLogicalString(s.Value);
        }
        if (thing is LispVector v && v.IsCharVector)
        {
            string str = v.ToCharString();
            CheckLogicalPathnameNamestring(str, thing);
            return LispLogicalPathname.FromLogicalString(str);
        }
        if (thing is LispFileStream fs)
        {
            // Check if stream was opened with a logical pathname
            if (fs.OriginalPathname is LispLogicalPathname lp) return lp;
            // CLHS: stream: the associated pathname must be a logical pathname
            var p = LispPathname.FromString(fs.FilePath);
            if (p is LispLogicalPathname lp2) return lp2;
            // Check if the file path looks like a logical pathname
            if (IsLogicalPathnameString(fs.FilePath))
                return LispLogicalPathname.FromLogicalString(fs.FilePath);
            throw new LispErrorException(new LispTypeError(
                "LOGICAL-PATHNAME: stream's pathname is not a logical pathname", thing,
                Startup.Sym("LOGICAL-PATHNAME")));
        }
        // Non-file streams (string streams, etc.) are not valid
        if (thing is LispStream)
            throw new LispErrorException(new LispTypeError(
                "LOGICAL-PATHNAME: not a valid argument", thing,
                Startup.Sym("LOGICAL-PATHNAME")));
        // Physical pathnames and other types are not valid
        throw new LispErrorException(new LispTypeError(
            "LOGICAL-PATHNAME: cannot convert to logical pathname", thing,
            Startup.Sym("LOGICAL-PATHNAME")));
    }

    public static LispObject TranslateLogicalPathname(LispObject pathname) => TranslateLogicalPathname(pathname, 0);

    // The result of a rule can itself be a logical pathname (a translation into another logical host);
    // CLHS 19.4 has TRANSLATE-LOGICAL-PATHNAME go on until the result is physical.
    private static LispObject TranslateLogicalPathname(LispObject pathname, int depth)
    {
        if (depth > 64)
            throw new LispErrorException(new LispError("TRANSLATE-LOGICAL-PATHNAME: the translations of the logical hosts loop") { ConditionTypeName = "FILE-ERROR" });
        if (pathname is LispString s)
        {
            if (IsLogicalPathnameString(s.Value))
                pathname = LispLogicalPathname.FromLogicalString(s.Value);
            else
                return LispPathname.FromString(s.Value);
        }
        if (pathname is LispVector v && v.IsCharVector)
        {
            var str = v.ToCharString();
            if (IsLogicalPathnameString(str))
                pathname = LispLogicalPathname.FromLogicalString(str);
            else
                return LispPathname.FromString(str);
        }

        if (pathname is not LispLogicalPathname lp)
            return pathname is LispPathname ? pathname : LispPathname.FromString(pathname.ToString());

        // Get host translations
        var hostStr = lp.Host is LispString hs ? hs.Value : "";
        if (!_logicalPathnameTranslations.TryGetValue(hostStr.ToUpperInvariant(), out var translations) || translations is Nil)
        {
            throw new LispErrorException(new LispError($"No logical pathname translations for host \"{hostStr}\"") { ConditionTypeName = "FILE-ERROR" });
        }

        // Find matching translation rule
        var cur = translations;
        while (cur is Cons c)
        {
            if (c.Car is Cons rule)
            {
                // rule = (from-wildcard to-wildcard): elements may be strings or pathnames
                var fromObj = rule.Car;
                var toObj = (rule.Cdr is Cons cdr2) ? cdr2.Car : null;
                if (toObj == null) { cur = c.Cdr; continue; }

                // Resolve from-pattern to a logical pathname wildcard
                LispLogicalPathname? fromPn = fromObj as LispLogicalPathname;
                if (fromPn == null && fromObj is LispString fStr)
                {
                    var fVal = fStr.Value;
                    if (!fVal.Contains(':')) fVal = hostStr + ":" + fVal;
                    fromPn = LispLogicalPathname.FromLogicalString(fVal);
                }

                // Resolve to-pattern to a pathname: a physical one, or a logical one (another host)
                LispPathname? toPn = toObj as LispPathname;
                if (toPn == null && toObj is LispString tStr)
                    toPn = IsLogicalPathnameString(tStr.Value)
                        ? LispLogicalPathname.FromLogicalString(tStr.Value)
                        : LispPathname.FromString(tStr.Value);

                if (fromPn != null && toPn != null && LogicalPathnameMatchesWildcard(lp, fromPn))
                {
                    var res = TranslateWithPattern(lp, toPn, LiteralDirectoryPrefixLength(fromPn));
                    return res is LispLogicalPathname ? TranslateLogicalPathname(res, depth + 1) : res;
                }
            }
            cur = c.Cdr;
        }

        throw new LispErrorException(new LispError($"No matching translation for logical pathname \"{lp}\"") { ConditionTypeName = "FILE-ERROR" });
    }

    private static bool LogicalPathnameMatchesWildcard(LispLogicalPathname lp, LispLogicalPathname wildcard)
    {
        // Host must match
        if (wildcard.Host is LispString wh && lp.Host is LispString lh)
            if (!string.Equals(wh.Value, lh.Value, StringComparison.OrdinalIgnoreCase)) return false;

        if (!WildComponentMatches(lp.NameComponent, wildcard.NameComponent)) return false;
        if (!WildComponentMatches(lp.TypeComponent, wildcard.TypeComponent)) return false;
        return WildDirectoryMatches(lp.DirectoryComponent, wildcard.DirectoryComponent);
    }

    private static bool WildComponentMatches(LispObject? actual, LispObject? pattern)
    {
        if (pattern is Symbol ps && ps.Name is "WILD") return true;
        if (pattern is null || pattern is Nil) return actual is null || actual is Nil;
        if (actual is LispString a && pattern is LispString p)
            return string.Equals(a.Value, p.Value, StringComparison.OrdinalIgnoreCase);
        return false;
    }

    private static bool WildDirectoryMatches(LispObject? actual, LispObject? pattern)
    {
        // Collect components (skip leading :absolute/:relative keyword)
        static List<LispObject> GetComps(LispObject? d)
        {
            var list = new List<LispObject>();
            if (d is not Cons) return list;
            var cur = (LispObject)((Cons)d).Cdr; // skip :absolute/:relative
            while (cur is Cons c) { list.Add(c.Car); cur = c.Cdr; }
            return list;
        }

        var ac = GetComps(actual);
        var pc = GetComps(pattern);
        return MatchDirLists(ac, 0, pc, 0);
    }

    private static bool MatchDirLists(List<LispObject> ac, int ai, List<LispObject> pc, int pi)
    {
        while (pi < pc.Count)
        {
            var p = pc[pi];
            if (p is Symbol ps && ps.Name == "WILD-INFERIORS")
            {
                // ** can match zero or more components
                for (int k = ai; k <= ac.Count; k++)
                    if (MatchDirLists(ac, k, pc, pi + 1)) return true;
                return false;
            }
            if (ai >= ac.Count) return false;
            if (!WildComponentMatches(ac[ai], p)) return false;
            ai++; pi++;
        }
        return ai == ac.Count;
    }

    /// <summary>How many directory components the from-wildcard of a
    /// translation names literally before its first wild one: "SRC;**;" has 1.
    /// Those components are what the rule matched on, so they are not part of
    /// what the to-wildcard's ** stands for.</summary>
    private static int LiteralDirectoryPrefixLength(LispLogicalPathname from)
    {
        int n = 0;
        if (from.DirectoryComponent is Cons fd)
            for (var cur = fd.Cdr; cur is Cons c; cur = c.Cdr)
            {
                if (c.Car is not LispString) break;
                n++;
            }
        return n;
    }

    private static LispPathname TranslateWithPattern(LispLogicalPathname logical, LispPathname toPattern,
                                                     int skipDirectories = 0)
    {
        // Replace wild components in toPattern with actual components from logical pathname
        // For the common case: **;*.*.* -> /abs/path/sandbox/**/*.*
        // CLTEST:foo.txt (dir=nil, name=FOO, type=TXT)
        // -> /abs/path/sandbox/foo.txt

        LispObject? dir = toPattern.DirectoryComponent;
        LispObject? name = toPattern.NameComponent;
        LispObject? type = toPattern.TypeComponent;

        // Replace :wild-inferiors in to-directory with logical's directory components
        if (dir is Cons dirCons)
        {
            var resultDirs = new List<LispObject>();
            var cur = (LispObject)dirCons;
            while (cur is Cons dc)
            {
                if (dc.Car is Symbol ws && ws.Name == "WILD-INFERIORS")
                {
                    // Insert logical pathname's directory components here (without :absolute/:relative), lowercased
                    if (logical.DirectoryComponent is Cons logDir)
                    {
                        var logCur = (LispObject)logDir.Cdr; // skip :absolute/:relative
                        // ... and the components the from-wildcard spelled out:
                        // FOO:SRC;A;B.LISP under ("FOO:SRC;**;*.*.*" "/x/**/*.*")
                        // is /x/a/b.lisp, not /x/src/a/b.lisp.
                        for (int k = 0; k < skipDirectories && logCur is Cons sk; k++)
                            logCur = sk.Cdr;
                        while (logCur is Cons lc)
                        {
                            var comp = lc.Car is LispString ds
                                ? (LispObject)new LispString(ds.Value.ToLowerInvariant())
                                : lc.Car;
                            resultDirs.Add(comp);
                            logCur = lc.Cdr;
                        }
                    }
                }
                else
                {
                    resultDirs.Add(dc.Car);
                }
                cur = dc.Cdr;
            }
            dir = Runtime.List(resultDirs.ToArray());
        }

        // Replace :wild name/type with logical's components (lowercased for physical).
        // CLHS TRANSLATE-PATHNAME: a to-wildcard piece of nil also takes the source
        // piece, so a translation whose right-hand side is a bare directory such as
        // ("*.*.*" #P"/tmp/") keeps the file name instead of dropping it.
        static bool TakesSource(LispObject? c)
            => c is null || c is Nil || (c is Symbol s && s.Name == "WILD");
        if (TakesSource(name))
        {
            if (logical.NameComponent is LispString logName)
                name = new LispString(logName.Value.ToLowerInvariant());
            else
                name = logical.NameComponent;
        }
        if (TakesSource(type))
        {
            if (logical.TypeComponent is LispString logType)
                type = new LispString(logType.Value.ToLowerInvariant());
            else
                type = logical.TypeComponent;
        }

        if (toPattern is LispLogicalPathname)
            return new LispLogicalPathname(toPattern.Host, toPattern.Device, dir, name, type, toPattern.Version);
        return new LispPathname(toPattern.Host, toPattern.Device, dir, name, type, toPattern.Version);
    }

    // Variable docstrings, keyed by the symbol itself (an identity table, like
    // _functionDocs), so a same-named symbol of another package, or an uninterned
    // one, does not answer them. This is the one store for them: a compiled
    // DEFVAR/DEFPARAMETER/DEFCONSTANT writes it through SetVariableDocumentation,
    // and (SETF DOCUMENTATION) of kind VARIABLE writes it through
    // %SET-VARIABLE-DOCUMENTATION, so the last writer wins and NIL clears it.
    private static readonly System.Collections.Concurrent.ConcurrentDictionary<Symbol, LispObject> _variableDocs = new();

    // Called by compiled DEFVAR code (shipped fasls included): keep this signature.
    public static LispObject SetVariableDocumentation(LispObject sym, LispObject doc)
    {
        if (sym is Symbol s)
        {
            if (doc is Nil) _variableDocs.TryRemove(s, out _);
            else _variableDocs[s] = doc;
        }
        return doc;
    }

    public static LispObject GetVariableDocumentation(LispObject sym)
    {
        if (sym is Symbol s && _variableDocs.TryGetValue(s, out var doc))
            return doc;
        return Nil.Instance;
    }

    /// <summary>Fallback used by the Lisp DOCUMENTATION GF (function method) to surface
    /// docstrings registered from [LispDoc] attributes / SetFunctionDoc, mirroring the
    /// variable path. Only the very symbol the attribute names answers.</summary>
    public static LispObject GetFunctionDocumentation(LispObject sym)
    {
        if (sym is Symbol s && _functionDocs.TryGetValue(s, out var doc))
            return doc;
        return Nil.Instance;
    }

    public static LispObject Documentation(LispObject obj, LispObject docType)
    {
        string? symName = obj is Symbol s ? s.Name : null;
        if (symName != null)
        {
            var key = (symName, docType.ToString().ToUpperInvariant());
            if (_docs.TryGetValue(key, out var doc)) return doc;
        }
        return Nil.Instance;
    }

    /// <summary>MIN and MAX calls answered from two fixnums without the generic comparison (tests read it).</summary>
    public static long MinMaxFixnumHits;

    public static LispObject Min(LispObject a, LispObject b)
    {
        if (a is Fixnum fa && b is Fixnum fb) { MinMaxFixnumHits++; return fa.Value <= fb.Value ? a : b; }
        return Arithmetic.Compare(AsReal("MIN", a), AsReal("MIN", b)) <= 0 ? a : b;
    }

    public static LispObject Max(LispObject a, LispObject b)
    {
        if (a is Fixnum fa && b is Fixnum fb) { MinMaxFixnumHits++; return fa.Value >= fb.Value ? a : b; }
        return Arithmetic.Compare(AsReal("MAX", a), AsReal("MAX", b)) >= 0 ? a : b;
    }

    // MIN / MAX of two raw doubles, choosing the operand Min / Max choose.
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static double MinDouble(double a, double b) => a.CompareTo(b) <= 0 ? a : b;

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static double MaxDouble(double a, double b) => a.CompareTo(b) >= 0 ? a : b;

    // CLHS 12.1.4.4: any double-float argument or complex part makes the result double.
    static bool NumberHasDoublePart(Number n) =>
        n is DoubleFloat || n is DoubleComplex
        || (n is LispComplex c
            && (c.Real is DoubleFloat || c.Imaginary is DoubleFloat));

    static bool IsZeroReal(Number n) => n switch
    {
        Fixnum f => f.Value == 0,
        Bignum b => b.Value.IsZero,
        Ratio r => r.Numerator.IsZero,
        SingleFloat s => s.Value == 0.0f,
        DoubleFloat d => d.Value == 0.0,
        _ => false
    };

    static bool IsZeroNumber(Number n) =>
        IsZeroReal(n)
        || (n is LispComplex c && IsZeroReal(c.Real) && IsZeroReal(c.Imaginary));

    // Float complex result; keepComplex preserves a zero imaginary part.
    static LispObject FloatComplexResult(System.Numerics.Complex c, bool single, bool keepComplex)
    {
        if (single)
        {
            if (!keepComplex && c.Imaginary == 0.0)
                return new SingleFloat((float)c.Real);
            return new BoxedComplex(new SingleFloat((float)c.Real),
                                    new SingleFloat((float)c.Imaginary));
        }
        if (!keepComplex && c.Imaginary == 0.0)
            return new DoubleFloat(c.Real);
        return new DoubleComplex(c.Real, c.Imaginary);
    }

    /// <summary>ln |n| of a bignum or ratio. A ratio within a factor of two of 1 goes through
    /// log1p of its distance from 1, since the difference of the two logs would cancel.</summary>
    static double LogMagnitudeExact(Number n)
    {
        if (n is Bignum bg)
            return System.Numerics.BigInteger.Log(System.Numerics.BigInteger.Abs(bg.Value));
        if (n is Ratio r)
        {
            var num = System.Numerics.BigInteger.Abs(r.Numerator);
            var den = r.Denominator;
            var diff = num - den;
            if (!diff.IsZero)
            {
                double lnDiff = System.Numerics.BigInteger.Log(System.Numerics.BigInteger.Abs(diff)) - System.Numerics.BigInteger.Log(den);
                if (lnDiff < -0.69)
                {
                    double x = System.Math.Exp(lnDiff);
                    if (diff.Sign < 0) x = -x;
                    double u = 1.0 + x;
                    return u == 1.0 ? x : System.Math.Log(u) * x / (u - 1.0);
                }
            }
            else return 0.0;
            return System.Numerics.BigInteger.Log(num) - System.Numerics.BigInteger.Log(den);
        }
        return System.Math.Log(System.Math.Abs(Arithmetic.ToDouble(n)));
    }

    static System.Numerics.Complex LogComplex(Number n, out bool complex)
    {
        if (n is Bignum || n is Ratio)
        {
            double ln = LogMagnitudeExact(n);
            if (Arithmetic.Compare(n, Fixnum.Make(0)) < 0)
            {
                complex = true;
                return new System.Numerics.Complex(ln, System.Math.PI);
            }
            complex = false;
            return new System.Numerics.Complex(ln, 0.0);
        }
        if (n is LispComplex lc)
        {
            complex = true;
            return Arithmetic.ComplexLog(Arithmetic.ToSystemComplex(lc));
        }
        double d = Arithmetic.ToDouble(n);
        if (d < 0)
        {
            complex = true;
            return new System.Numerics.Complex(System.Math.Log(-d), System.Math.PI);
        }
        complex = false;
        return new System.Numerics.Complex(System.Math.Log(d), 0.0);
    }

    // CLHS 12.2.5: the negative-axis side follows the sign of a zero imaginary part.
    static System.Numerics.Complex ClSqrt(System.Numerics.Complex z)
    {
        if (z.Imaginary != 0.0)
            return System.Numerics.Complex.Sqrt(z);
        if (z.Real < 0.0)
            return new System.Numerics.Complex(0.0, Compat.CopySign(System.Math.Sqrt(-z.Real), z.Imaginary));
        return new System.Numerics.Complex(z.Real == 0.0 ? 0.0 : System.Math.Sqrt(z.Real), z.Imaginary);
    }

    internal static void RegisterArithmeticBuiltins()
    {
        // FLOAT function
        Emitter.CilAssembler.RegisterFunction("FLOAT", new LispFunction(args => {
            Runtime.CheckArityMin("FLOAT", args, 1);
            Runtime.CheckArityMax("FLOAT", args, 2);
            var num = args[0];
            // CL spec: (float x) with no prototype returns x unchanged if already a float
            if (args.Length == 1) {
                if (num is SingleFloat || num is DoubleFloat) return num;
                // Not a float: convert to single-float by default
                return num switch {
                    Fixnum f => (LispObject)new SingleFloat((float)f.Value),
                    Bignum b => (LispObject)new SingleFloat(Arithmetic.ToSingleChecked(b, "FLOAT")),
                    Ratio r => (LispObject)new SingleFloat(Arithmetic.ToSingleChecked(r, "FLOAT")),
                    LispDecimal d => (LispObject)new SingleFloat((float)d.Value),
                    _ => throw new LispErrorException(new LispTypeError("FLOAT: not a number", num, Startup.Sym("REAL")))
                };
            }
            // With prototype: convert to match prototype type
            if (args[1] is not (SingleFloat or DoubleFloat))
                throw new LispErrorException(new LispTypeError("FLOAT: the prototype must be a float", args[1], Startup.Sym("FLOAT")));
            bool wantDouble = args[1] is DoubleFloat;
            return num switch {
                Fixnum f => wantDouble ? (LispObject)new DoubleFloat((double)f.Value)
                                       : new SingleFloat((float)f.Value),
                Bignum b => wantDouble ? (LispObject)new DoubleFloat(Arithmetic.ToDoubleChecked(b, "FLOAT"))
                                       : new SingleFloat(Arithmetic.ToSingleChecked(b, "FLOAT")),
                Ratio r => wantDouble ? (LispObject)new DoubleFloat(Arithmetic.ToDoubleChecked(r, "FLOAT"))
                                      : new SingleFloat(Arithmetic.ToSingleChecked(r, "FLOAT")),
                SingleFloat sf => wantDouble ? (LispObject)new DoubleFloat((double)sf.Value) : sf,
                DoubleFloat df => wantDouble ? df : (LispObject)new SingleFloat((float)df.Value),
                LispDecimal d => wantDouble ? (LispObject)new DoubleFloat((double)d.Value)
                                            : new SingleFloat((float)d.Value),
                _ => throw new LispErrorException(new LispTypeError("FLOAT: not a number", num, Startup.Sym("REAL")))
            };
        }, "FLOAT"));

        // PARSE-INTEGER
        Emitter.CilAssembler.RegisterFunction("PARSE-INTEGER",
            new LispFunction(args => Runtime.ParseInteger(args)));

        // UPGRADED-COMPLEX-PART-TYPE
        Emitter.CilAssembler.RegisterFunction("UPGRADED-COMPLEX-PART-TYPE",
            new LispFunction(args => Runtime.UpgradedComplexPartType(args)));

        // COMPLEXP, COMPLEX, REALPART, IMAGPART
        Startup.RegisterUnary("COMPLEXP", Runtime.Complexp);
        Emitter.CilAssembler.RegisterFunction("COMPLEX", new LispFunction(Runtime.Complex, "COMPLEX", -1));
        Startup.RegisterUnary("REALPART", Runtime.Realpart);
        Startup.RegisterUnary("IMAGPART", Runtime.Imagpart);

        // NUMERATOR, DENOMINATOR, RATIONAL
        Startup.RegisterUnary("NUMERATOR", obj => obj switch {
            Ratio { IsSmall: true } sr => Fixnum.Make(sr.NumL),
            Ratio r => (LispObject)Bignum.MakeInteger(r.Numerator),
            Fixnum f => f,
            Bignum b => b,
            _ => throw new LispErrorException(new LispTypeError("NUMERATOR: not rational", obj))
        });
        Startup.RegisterUnary("DENOMINATOR", obj => obj switch {
            Ratio { IsSmall: true } sr => Fixnum.Make(sr.DenL),
            Ratio r => (LispObject)Bignum.MakeInteger(r.Denominator),
            Fixnum => Fixnum.Make(1),
            Bignum => Fixnum.Make(1),
            _ => throw new LispErrorException(new LispTypeError("DENOMINATOR: not rational", obj))
        });
        Startup.RegisterUnary("RATIONAL", obj => obj switch {
            Fixnum f => f,
            Bignum b => b,
            Ratio r => r,
            SingleFloat sf => Runtime.DoubleToRational((double)sf.Value),
            DoubleFloat df => Runtime.DoubleToRational(df.Value),
            LispDecimal d => d.ToRational(),   // exact; a decimal is always rational
            _ => throw new LispErrorException(new LispTypeError("RATIONAL: not real", obj))
        });

        // SQRT
        Startup.RegisterUnary("SQRT", obj => {
            var n = Runtime.AsNumber("SQRT", obj);
            if (n is LispComplex lc)
            {
                var z = ClSqrt(Arithmetic.ToSystemComplex(lc));
                return FloatComplexResult(z, !NumberHasDoublePart(n), keepComplex: true);
            }
            // The conversion to double may overflow (an error); a rational's sign is its own, a tiny
            // negative one must still give a complex root.
            double d = Arithmetic.ToDoubleChecked(n, "SQRT");
            bool negativeRational = n is Bignum nb ? nb.Value.Sign < 0 : n is Ratio nr && nr.Numerator.Sign < 0;
            if (d < 0 || negativeRational) {
                d = -System.Math.Abs(d);
                var im = System.Math.Sqrt(-d);
                CheckSingleResult(im, n, "SQRT", obj);
                if (obj is DoubleFloat) return new DoubleComplex(0.0, im);
                return Arithmetic.MakeComplexPublic(new SingleFloat(0.0f), new SingleFloat((float)im));
            }
            var root = System.Math.Sqrt(d);
            CheckSingleResult(root, n, "SQRT", obj);
            return Startup.MakeFloat(root, obj);
        });

        // LOG
        // The natural logarithm of |N| for a real N, also when it is too large for a double
        // (a bignum, or the numerator or denominator of a ratio): an integer's log is
        // taken from its bits, not from a conversion that overflows to infinity.
        static double LogOfRealMagnitude(Number n) => LogMagnitudeExact(n);
        static bool IsHugeCapable(Number n) => n is Bignum || n is Ratio;

        Emitter.CilAssembler.RegisterFunction("LOG", new LispFunction(args => {
            if (args.Length == 0 || args.Length > 2)
                throw new LispErrorException(new LispProgramError($"LOG: wrong number of arguments: {args.Length}"));
            var n = Runtime.AsNumber("LOG", args[0]);
            if (args.Length == 1)
            {
                bool single = !NumberHasDoublePart(n);
                if (n is LispComplex lc)
                {
                    var z = Arithmetic.ComplexLog(Arithmetic.ToSystemComplex(lc));
                    return FloatComplexResult(z, single, keepComplex: true);
                }
                if (IsHugeCapable(n))
                {
                    double lnAbs = LogOfRealMagnitude(n);
                    if (Arithmetic.Compare(n, Fixnum.Make(0)) < 0)
                        return FloatComplexResult(new System.Numerics.Complex(lnAbs, System.Math.PI), single, keepComplex: true);
                    return Startup.MakeFloat(lnAbs, args[0]);
                }
                double d = Arithmetic.ToDouble(n);
                if (d < 0)
                {
                    var z = new System.Numerics.Complex(System.Math.Log(-d), System.Math.PI);
                    return FloatComplexResult(z, single, keepComplex: true);
                }
                return Startup.MakeFloat(System.Math.Log(d), args[0]);
            }
            var baseNumber = Runtime.AsNumber("LOG", args[1]);
            bool useSingle = !(NumberHasDoublePart(n) || NumberHasDoublePart(baseNumber));
            // SBCL takes a base of exact 2 as log2, not as a quotient of natural logs.
            if (baseNumber is Fixnum { Value: 2 } && n is SingleFloat or DoubleFloat)
            {
                double x = Arithmetic.ToDouble(n);
                if (x < 0.0)
                {
                    var z = new System.Numerics.Complex(Compat.Log2(-x), System.Math.PI / System.Math.Log(2.0));
                    return FloatComplexResult(z, n is SingleFloat, keepComplex: true);
                }
                double q = Compat.Log2(x);
                return n is SingleFloat ? (LispObject)new SingleFloat((float)q) : new DoubleFloat(q);
            }
            // CLHS 12.2.3: a base of zero returns zero, even for (log 0 0).
            if (IsZeroNumber(baseNumber))
                return useSingle ? (LispObject)new SingleFloat(0.0f) : new DoubleFloat(0.0);
            // log 1 = 0 divides by zero (SBCL: DIVISION-BY-ZERO), not NaN.
            if (baseNumber is Fixnum { Value: 1 })
                throw DivisionByZero("LOG", args);
            if ((IsHugeCapable(n) || IsHugeCapable(baseNumber)) && n is not LispComplex && baseNumber is not LispComplex
                && Arithmetic.Compare(n, Fixnum.Make(0)) > 0 && Arithmetic.Compare(baseNumber, Fixnum.Make(0)) > 0)
            {
                double q = LogOfRealMagnitude(n) / LogOfRealMagnitude(baseNumber);
                return useSingle ? (LispObject)new SingleFloat((float)q) : new DoubleFloat(q);
            }
            bool nComplex;
            var lnN = LogComplex(n, out nComplex);
            bool baseComplex;
            var lnBase = LogComplex(baseNumber, out baseComplex);
            if (!nComplex && !baseComplex)
            {
                double q = (n is Ratio || n is Bignum || baseNumber is Ratio || baseNumber is Bignum)
                    ? lnN.Real / lnBase.Real
                    : System.Math.Log(Arithmetic.ToDouble(n), Arithmetic.ToDouble(baseNumber));
                return useSingle ? (LispObject)new SingleFloat((float)q) : new DoubleFloat(q);
            }
            return FloatComplexResult(lnN / lnBase, useSingle, keepComplex: true);
        }, "LOG", -1));

        // EXP
        Startup.RegisterUnary("EXP", obj => {
            var n = Runtime.AsNumber("EXP", obj);
            if (n is LispComplex lc)
            {
                var z = System.Numerics.Complex.Exp(Arithmetic.ToSystemComplex(lc));
                return FloatComplexResult(z, !NumberHasDoublePart(n), keepComplex: true);
            }
            // Underflow flushes to 0.0 (masked trap, as SBCL/CCL/ECL). Overflow
            // signals through %EXP-CHECKED, which (safety 3) code calls.
            return Startup.MakeFloat(System.Math.Exp(Arithmetic.ToDoubleArg(n, "EXP")), obj);
        });

        // Trig functions: SIN, COS, TAN, ASIN, ACOS
        Startup.RegisterUnary("SIN", obj => {
            var n = Runtime.AsNumber("SIN", obj);
            if (n is LispComplex lc)
            {
                var z = System.Numerics.Complex.Sin(Arithmetic.ToSystemComplex(lc));
                return FloatComplexResult(z, !NumberHasDoublePart(n), keepComplex: true);
            }
            return Startup.MakeFloat(System.Math.Sin(Arithmetic.ToDoubleArg(n, "SIN")), obj);
        });
        Startup.RegisterUnary("COS", obj => {
            var n = Runtime.AsNumber("COS", obj);
            if (n is LispComplex lc)
            {
                var z = System.Numerics.Complex.Cos(Arithmetic.ToSystemComplex(lc));
                return FloatComplexResult(z, !NumberHasDoublePart(n), keepComplex: true);
            }
            return Startup.MakeFloat(System.Math.Cos(Arithmetic.ToDoubleArg(n, "COS")), obj);
        });
        Startup.RegisterUnary("TAN", obj => {
            var n = Runtime.AsNumber("TAN", obj);
            if (n is LispComplex lc)
            {
                var z = System.Numerics.Complex.Tan(Arithmetic.ToSystemComplex(lc));
                return FloatComplexResult(z, !NumberHasDoublePart(n), keepComplex: true);
            }
            return Startup.MakeFloat(System.Math.Tan(Arithmetic.ToDoubleArg(n, "TAN")), obj);
        });
        Startup.RegisterUnary("ASIN", obj => {
            var n = Runtime.AsNumber("ASIN", obj);
            if (n is LispComplex lc)
            {
                var z = Arithmetic.AsinComplex(Arithmetic.ToSystemComplex(lc));
                return FloatComplexResult(z, !NumberHasDoublePart(n), keepComplex: true);
            }
            double x = Arithmetic.ToDoubleArg(n, "ASIN");
            // |x|>1: the CLHS principal value; the complex formula cancels at large |x|.
            if (System.Math.Abs(x) > 1.0)
            {
                double ax = System.Math.Abs(x);
                double a = Compat.Asinh(System.Math.Sqrt(ax - 1.0) * System.Math.Sqrt(ax + 1.0));
                var z = x > 0 ? new System.Numerics.Complex(System.Math.PI / 2, -a)
                              : new System.Numerics.Complex(-System.Math.PI / 2, a);
                return FloatComplexResult(z, !NumberHasDoublePart(n), keepComplex: true);
            }
            return Startup.MakeFloat(System.Math.Asin(x), obj);
        });
        Startup.RegisterUnary("ACOS", obj => {
            var n = Runtime.AsNumber("ACOS", obj);
            if (n is LispComplex lc)
            {
                var z = Arithmetic.AcosComplex(Arithmetic.ToSystemComplex(lc));
                return FloatComplexResult(z, !NumberHasDoublePart(n), keepComplex: true);
            }
            double x = Arithmetic.ToDoubleArg(n, "ACOS");
            if (System.Math.Abs(x) > 1.0)
            {
                double ax = System.Math.Abs(x);
                double a = Compat.Asinh(System.Math.Sqrt(ax - 1.0) * System.Math.Sqrt(ax + 1.0));
                var z = x > 0 ? new System.Numerics.Complex(0.0, a)
                              : new System.Numerics.Complex(System.Math.PI, -a);
                return FloatComplexResult(z, !NumberHasDoublePart(n), keepComplex: true);
            }
            return Startup.MakeFloat(System.Math.Acos(x), obj);
        });

        // ATAN (1 or 2 args)
        Emitter.CilAssembler.RegisterFunction("ATAN", new LispFunction(args => {
            if (args.Length < 1 || args.Length > 2)
                throw new LispErrorException(new LispProgramError($"ATAN: expected 1 or 2 arguments, got {args.Length}"));
            var n = args.Length > 1 ? Runtime.AsReal("ATAN", args[0]) : Runtime.AsNumber("ATAN", args[0]);
            if (n is LispComplex lc) {
                if (args.Length > 1) throw new LispErrorException(new LispProgramError("ATAN: complex argument not allowed with two arguments"));
                {
                    var z = Arithmetic.AtanComplex(Arithmetic.ToSystemComplex(lc));
                    return FloatComplexResult(z, !NumberHasDoublePart(n), keepComplex: true);
                }
            }
            bool atanDouble = args[0] is DoubleFloat || (args.Length > 1 && args[1] is DoubleFloat);
            double y = atanDouble ? Arithmetic.ToDoubleChecked(n, "ATAN") : Arithmetic.ToDoubleArg(n, "ATAN");
            if (args.Length > 1) {
                var xn = Runtime.AsReal("ATAN", args[1]);
                double x = atanDouble ? Arithmetic.ToDoubleChecked(xn, "ATAN") : Arithmetic.ToDoubleArg(xn, "ATAN");
                // 2-arg ATAN: result type follows the widest float type of the two args
                bool isDouble = args[0] is DoubleFloat || args[1] is DoubleFloat;
                return isDouble ? new DoubleFloat(System.Math.Atan2(y, x)) : (LispObject)new SingleFloat((float)System.Math.Atan2(y, x));
            }
            return Startup.MakeFloat(System.Math.Atan(y), args[0]);
        }, "ATAN", -1));

        // Hyperbolic: SINH, COSH, TANH
        Startup.RegisterUnary("SINH", obj => {
            var n = Runtime.AsNumber("SINH", obj);
            if (n is LispComplex lc)
            {
                var z = System.Numerics.Complex.Sinh(Arithmetic.ToSystemComplex(lc));
                return FloatComplexResult(z, !NumberHasDoublePart(n), keepComplex: true);
            }
            return Startup.MakeFloat(System.Math.Sinh(Arithmetic.ToDoubleArg(n, "SINH")), obj);
        });
        Startup.RegisterUnary("COSH", obj => {
            var n = Runtime.AsNumber("COSH", obj);
            if (n is LispComplex lc)
            {
                var z = System.Numerics.Complex.Cosh(Arithmetic.ToSystemComplex(lc));
                return FloatComplexResult(z, !NumberHasDoublePart(n), keepComplex: true);
            }
            return Startup.MakeFloat(System.Math.Cosh(Arithmetic.ToDoubleArg(n, "COSH")), obj);
        });
        Startup.RegisterUnary("TANH", obj => {
            var n = Runtime.AsNumber("TANH", obj);
            if (n is LispComplex lc)
            {
                var z = System.Numerics.Complex.Tanh(Arithmetic.ToSystemComplex(lc));
                return FloatComplexResult(z, !NumberHasDoublePart(n), keepComplex: true);
            }
            return Startup.MakeFloat(System.Math.Tanh(Arithmetic.ToDoubleArg(n, "TANH")), obj);
        });

        // ASINH, ACOSH, ATANH
        Startup.RegisterUnary("ASINH", obj => {
            var n = Runtime.AsNumber("ASINH", obj);
            if (n is LispComplex lc)
            {
                var z = Arithmetic.ToSystemComplex(lc);
                var r = Arithmetic.AsinhComplex(z);
                return FloatComplexResult(r, !NumberHasDoublePart(n), keepComplex: true);
            }
            return Startup.MakeFloat(Compat.Asinh(Arithmetic.ToDoubleArg(n, "ASINH")), obj);
        });
        Startup.RegisterUnary("ACOSH", obj => {
            var n = Runtime.AsNumber("ACOSH", obj);
            // CLHS: acosh(z) = log(z + sqrt(z-1)*sqrt(z+1)). The factored sqrt picks the
            // right branch where sqrt(z*z-1) does not (e.g. acosh(-2) real part > 0,
            // acosh(0.5) real part exactly 0).
            if (n is LispComplex lc)
            {
                var z = Arithmetic.ToSystemComplex(lc);
                return FloatComplexResult(Arithmetic.AcoshComplex(z), !NumberHasDoublePart(n), keepComplex: true);
            }
            double d = Arithmetic.ToDoubleArg(n, "ACOSH");
            // On (-1, 1) the real part is exactly zero; the general formula leaves rounding
            // noise there.
            if (d > -1.0 && d < 1.0)
                return FloatComplexResult(new System.Numerics.Complex(
                                              0.0, 2.0 * System.Math.Atan(System.Math.Sqrt(1.0 - d)
                                                                           / System.Math.Sqrt(1.0 + d))),
                                          !NumberHasDoublePart(n), keepComplex: true);
            if (d < 1.0)
                return FloatComplexResult(Arithmetic.AcoshComplex(new System.Numerics.Complex(d, 0)),
                                          !NumberHasDoublePart(n), keepComplex: true);
            return Startup.MakeFloat(Compat.Acosh(d), obj);
        });
        Startup.RegisterUnary("ATANH", obj => {
            var n = Runtime.AsNumber("ATANH", obj);
            // CLHS: atanh(z) = (log(1+z) - log(1-z))/2. Separated logs keep the branch
            // correct on the real cut |x|>1 where (1+z)/(1-z) flips the sign of zero.
            if (n is LispComplex lc)
            {
                var z = Arithmetic.ToSystemComplex(lc);
                return FloatComplexResult(Arithmetic.AtanhComplex(z), !NumberHasDoublePart(n), keepComplex: true);
            }
            double d = Arithmetic.ToDoubleArg(n, "ATANH");
            if (System.Math.Abs(d) > 1.0)
            {
                double x = System.Math.Abs(d);
                double re;
                double rho = 4.0 / System.Math.Sqrt(double.MaxValue);
                double theta = System.Math.Sqrt(double.MaxValue) / 4.0;
                if (x <= theta)
                {
                    double t = rho;
                    re = 0.25 * Compat.Log1p(4.0 * x / ((1.0 - x) * (1.0 - x) + t * t));
                    if (d < 0.0) re = -re;
                }
                else
                {
                    re = 1.0 / d;
                }
                return FloatComplexResult(new System.Numerics.Complex(re, System.Math.PI / 2),
                                          !NumberHasDoublePart(n), keepComplex: true);
            }
            return Startup.MakeFloat(Compat.Atanh(d), obj);
        });

        // CIS: (cis x) => (complex (cos x) (sin x)), only accepts real
        Startup.RegisterUnary("CIS", obj => {
            double d = Arithmetic.ToDoubleArg(Runtime.AsReal("CIS", obj), "CIS");
            if (obj is DoubleFloat)
                return Arithmetic.MakeComplexPublic(new DoubleFloat(System.Math.Cos(d)), new DoubleFloat(System.Math.Sin(d)));
            return Arithmetic.MakeComplexPublic(new SingleFloat((float)System.Math.Cos(d)), new SingleFloat((float)System.Math.Sin(d)));
        });

        // ISQRT
        Startup.RegisterUnary("ISQRT", obj => {
            if (obj is not (Fixnum or Bignum))
                throw new LispErrorException(new LispTypeError("ISQRT: argument is not a non-negative integer", obj, Startup.Sym("UNSIGNED-BYTE")));
            var num = Runtime.AsNumber("ISQRT", obj);
            System.Numerics.BigInteger n;
            if (num is Fixnum f)
            {
                if (f.Value >= 0) return Fixnum.Make(Runtime.IsqrtFixnumL(f.Value));
                n = f.Value;
            }
            else if (num is Bignum b) n = b.Value;
            else throw new LispErrorException(new LispTypeError("ISQRT: argument is not a non-negative integer", obj, Startup.Sym("UNSIGNED-BYTE")));
            if (n < 0) throw new LispErrorException(new LispTypeError("ISQRT: argument must be a non-negative integer", obj, Startup.Sym("UNSIGNED-BYTE")));
            if (n == 0) return Fixnum.Make(0);
            return (LispObject)Bignum.MakeInteger(Runtime.IsqrtBig(n));
        });

        // PHASE
        Startup.RegisterUnary("PHASE", obj => {
            var n = Runtime.AsNumber("PHASE", obj);
            if (n is DoubleComplex dc)
                return new DoubleFloat(System.Math.Atan2(dc.ImagValue, dc.RealValue));
            if (n is LispComplex c) {
                double angle = System.Math.Atan2(Arithmetic.ToDouble(c.Imaginary), Arithmetic.ToDouble(c.Real));
                // Complex phase type follows the parts' type
                if (c.Real is DoubleFloat || c.Imaginary is DoubleFloat) return new DoubleFloat(angle);
                return new SingleFloat((float)angle);
            }
            double pv = Arithmetic.ToDouble(n);
            double val = (pv > 0 || (pv == 0 && System.BitConverter.DoubleToInt64Bits(pv) >= 0)) ? 0.0 : System.Math.PI;
            return Startup.MakeFloat(val, obj);
        });

        // ABS, SIGNUM
        Startup.RegisterUnary("ABS", Runtime.Abs);
        Startup.RegisterUnary("SIGNUM", obj => {
            var n = Runtime.AsNumber("SIGNUM", obj);
            if (n is LispComplex lc) {
                double r = Arithmetic.ToDouble(lc.Real);
                double i = Arithmetic.ToDouble(lc.Imaginary);
                if (r == 0.0 && i == 0.0) return obj;
                double mag = System.Math.Sqrt(r*r + i*i);
                if (lc.Real is DoubleFloat || lc.Imaginary is DoubleFloat)
                    return Arithmetic.MakeComplexPublic(new DoubleFloat(r/mag), new DoubleFloat(i/mag));
                return Arithmetic.MakeComplexPublic(new SingleFloat((float)(r/mag)), new SingleFloat((float)(i/mag)));
            }
            if (n is Fixnum fx) {
                long v = fx.Value;
                if (v == 0) return obj;
                if (v == long.MinValue) return Fixnum.Make(-1);
                return Fixnum.Make(v > 0 ? 1 : -1);
            }
            if (n is SingleFloat sf) {
                float fv = sf.Value;
                if (fv == 0.0f) return obj;
                return new SingleFloat(fv > 0 ? 1.0f : -1.0f);
            }
            if (n is DoubleFloat df) {
                double dv = df.Value;
                if (dv == 0.0) return obj;
                return new DoubleFloat(dv > 0 ? 1.0 : -1.0);
            }
            if (Arithmetic.IsNumericEqual(n, Fixnum.Make(0))) return obj;
            return Arithmetic.Divide(n, (Number)Runtime.Abs(obj));
        });

        // Arithmetic: /, /=, MOD, REM
        Emitter.CilAssembler.RegisterFunction("/",
            new LispFunction(args => Runtime.DivideN(args), "/", -1));
        Emitter.CilAssembler.RegisterFunction("/=",
            new LispFunction(args => Runtime.NumNotEqualN(args), "/=", -1));
        Startup.RegisterBinary("MOD", Runtime.Mod);
        Startup.RegisterBinary("REM", Runtime.Rem);

        // INTEGER-LENGTH: number of bits needed to represent integer
        Startup.RegisterUnary("INTEGER-LENGTH", obj => {
            System.Numerics.BigInteger n = obj switch {
                Fixnum f => f.Value,
                Bignum b => b.Value,
                _ => throw new LispErrorException(new LispTypeError("INTEGER-LENGTH: not an integer", obj, Startup.Sym("INTEGER")))
            };
            if (n.IsZero) return Fixnum.Make(0);
            if (n < 0) n = ~n;
            return Fixnum.Make((int)n.GetBitLength());
        });

        // Floor/Ceiling/Truncate/Round: (func number &optional divisor) -> (values quotient remainder)
        foreach (var (fname, fop) in new (string, Func<Number, Number, (Number, Number)>)[] {
            ("FLOOR",    Arithmetic.Floor),
            ("TRUNCATE", Arithmetic.Truncate),
        })
        {
            var capturedOp = fop;
            var capturedName = fname;
            Emitter.CilAssembler.RegisterFunction(capturedName, new LispFunction(args => {
                Runtime.CheckArityMin(capturedName, args, 1);
                Runtime.CheckArityMax(capturedName, args, 2);
                var a = Runtime.AsReal(capturedName, args[0]);
                var b = args.Length > 1 ? Runtime.AsReal(capturedName, args[1]) : Fixnum.Make(1);
                var (q, r) = capturedOp(a, b);
                return MultipleValues.Values2(q, r);
            }, capturedName, -1));
        }
        Emitter.CilAssembler.RegisterFunction("CEILING", new LispFunction(args => {
            Runtime.CheckArityMin("CEILING", args, 1);
            Runtime.CheckArityMax("CEILING", args, 2);
            var a = Runtime.AsReal("CEILING", args[0]);
            var b = args.Length > 1 ? Runtime.AsReal("CEILING", args[1]) : Fixnum.Make(1);
            var (q, r) = Arithmetic.Ceiling(a, b);
            return MultipleValues.Values2(q, r);
        }, "CEILING", -1));
        Emitter.CilAssembler.RegisterFunction("ROUND", new LispFunction(args => {
            Runtime.CheckArityMin("ROUND", args, 1);
            Runtime.CheckArityMax("ROUND", args, 2);
            var a = Runtime.AsReal("ROUND", args[0]);
            var b = args.Length > 1 ? Runtime.AsReal("ROUND", args[1]) : Fixnum.Make(1);
            var (q, r) = Arithmetic.Round(a, b);
            return MultipleValues.Values2(q, r);
        }, "ROUND", -1));
        // FFloor/FCeiling/FTruncate/FRound: float versions
        foreach (var (fname, fop) in new (string, Func<Number, Number, (Number, Number)>)[] {
            ("FFLOOR",    Arithmetic.FFloor),
            ("FTRUNCATE", Arithmetic.FTruncate),
            ("FCEILING",  Arithmetic.FCeiling),
            ("FROUND",    Arithmetic.FRound),
        })
        {
            var capturedOp = fop;
            var capturedName = fname;
            Emitter.CilAssembler.RegisterFunction(capturedName, new LispFunction(args => {
                Runtime.CheckArityMin(capturedName, args, 1);
                Runtime.CheckArityMax(capturedName, args, 2);
                var a = Runtime.AsReal(capturedName, args[0]);
                var b = args.Length > 1 ? Runtime.AsReal(capturedName, args[1]) : Fixnum.Make(1);
                var (q, r) = capturedOp(a, b);
                return MultipleValues.Values2(q, r);
            }, capturedName, -1));
        }

        // RANDOM as callable function (for funcall/apply)
        Emitter.CilAssembler.RegisterFunction("RANDOM", new LispFunction(args => {
            Runtime.CheckArityMin("RANDOM", args, 1);
            Runtime.CheckArityMax("RANDOM", args, 2);
            return args.Length >= 2 ? Runtime.Random2(args[0], args[1]) : Runtime.Random(args[0]);
        }));

        // LOGNOT, ASH, LOGBITP
        Startup.RegisterUnary("LOGNOT", Runtime.Lognot);
        Startup.RegisterUnary("LOGCOUNT", Runtime.Logcount);
        Startup.RegisterBinary("ASH", Runtime.Ash);
        Startup.RegisterBinary("LOGBITP", Runtime.Logbitp);
        // BOOLE function
        static long booleOp(LispObject x) => x switch {
            Fixnum f => f.Value, _ => throw new LispErrorException(new LispTypeError("BOOLE", x)) };
        Emitter.CilAssembler.RegisterFunction("BOOLE", new LispFunction(args => {
            Runtime.CheckArityExact("BOOLE", args, 3);
            long op = booleOp(args[0]);
            if (op < 0 || op > 15)
                throw new LispErrorException(new LispTypeError("BOOLE", args[0]));
            if (args[1] is Fixnum fa && args[2] is Fixnum fb) {
                long a = fa.Value, b = fb.Value;
                return Fixnum.Make(op switch {
                    0 => 0L, 1 => -1L, 2 => a, 3 => b, 4 => ~a, 5 => ~b,
                    6 => a & b, 7 => a | b, 8 => a ^ b, 9 => ~(a ^ b),
                    10 => ~(a & b), 11 => ~(a | b), 12 => ~a & b, 13 => a & ~b,
                    14 => ~a | b, _ => a | ~b });
            }
            // At least one bignum: the result can exceed 64 bits, so combine
            // as arbitrary-precision two's complement integers.
            if (args[1] is not (Fixnum or Bignum)) throw new LispErrorException(new LispTypeError("BOOLE", args[1]));
            if (args[2] is not (Fixnum or Bignum)) throw new LispErrorException(new LispTypeError("BOOLE", args[2]));
            var x = Runtime.GetBigInt(args[1]);
            var y = Runtime.GetBigInt(args[2]);
            return Runtime.MakeInteger(op switch {
                0 => System.Numerics.BigInteger.Zero, 1 => System.Numerics.BigInteger.MinusOne,
                2 => x, 3 => y, 4 => ~x, 5 => ~y,
                6 => x & y, 7 => x | y, 8 => x ^ y, 9 => ~(x ^ y),
                10 => ~(x & y), 11 => ~(x | y), 12 => ~x & y, 13 => x & ~y,
                14 => ~x | y, _ => x | ~y });
        }));
        var logiorFn = new LispFunction(Runtime.Logior);
        logiorFn.SetDirectDelegate((Func<LispObject, LispObject, LispObject>)Runtime.Logior2);
        Emitter.CilAssembler.RegisterFunction("LOGIOR", logiorFn);
        var logandFn = new LispFunction(Runtime.Logand);
        logandFn.SetDirectDelegate((Func<LispObject, LispObject, LispObject>)Runtime.Logand2);
        Emitter.CilAssembler.RegisterFunction("LOGAND", logandFn);
        var logxorFn = new LispFunction(Runtime.Logxor);
        logxorFn.SetDirectDelegate((Func<LispObject, LispObject, LispObject>)Runtime.Logxor2);
        Emitter.CilAssembler.RegisterFunction("LOGXOR", logxorFn);
        Startup.RegisterBinary("LOGTEST", Runtime.Logtest);

        // *random-state* and make-random-state
        var defaultRandomState = new LispRandomState();
        var randomStateSym = Startup.InternExport("*RANDOM-STATE*");
        randomStateSym.IsSpecial = true;
        randomStateSym.Value = defaultRandomState;
        Emitter.CilAssembler.RegisterFunction("MAKE-RANDOM-STATE",
            new LispFunction(args => {
                if (args.Length > 1)
                    throw new LispErrorException(new LispProgramError("MAKE-RANDOM-STATE: too many arguments"));
                var currentRS = (LispRandomState)DynamicBindings.Get(randomStateSym);
                if (args.Length == 0 || args[0] is Nil)
                    return new LispRandomState(currentRS); // copy current *random-state*
                if (args[0] is T)
                    return new LispRandomState(); // fresh random seed
                if (args[0] is LispRandomState rs)
                    return new LispRandomState(rs); // copy given state
                throw new LispErrorException(new LispTypeError("MAKE-RANDOM-STATE: invalid argument", args[0],
                    Runtime.List(Startup.Sym("OR"), Startup.Sym("RANDOM-STATE"), Startup.Sym("BOOLEAN"))));
            }, "MAKE-RANDOM-STATE", -1));
        Startup.RegisterUnary("RANDOM-STATE-P", obj => obj is LispRandomState ? (LispObject)T.Instance : Nil.Instance);

        // EXPT: exponentiation
        Startup.RegisterBinary("EXPT", Runtime.Expt);

        // LCM: n-ary least common multiple
        Emitter.CilAssembler.RegisterFunction("LCM", new LispFunction(args => {
            if (args.Length == 0) return Fixnum.Make(1);
            // Type-check all arguments are integers
            foreach (var arg in args)
                if (arg is not Fixnum && arg is not Bignum)
                    throw new LispErrorException(new LispTypeError("LCM: argument is not an integer", arg, Startup.Sym("INTEGER")));
            if (args.Length == 1) return Runtime.Abs(args[0]);
            LispObject result = args[0];
            for (int i = 1; i < args.Length; i++)
                result = Runtime.Lcm(result, args[i]);
            return result;
        }, "LCM"));

        // GCD: n-ary greatest common divisor
        var gcdFn = new LispFunction(args => {
            if (args.Length == 0) return Fixnum.Make(0);
            // Type-check all arguments are integers
            foreach (var arg in args)
                if (arg is not Fixnum && arg is not Bignum)
                    throw new LispErrorException(new LispTypeError("GCD: argument is not an integer", arg, Startup.Sym("INTEGER")));
            if (args.Length == 1) return Runtime.Abs(args[0]);
            LispObject result = args[0];
            for (int i = 1; i < args.Length; i++)
                result = Runtime.Gcd(result, args[i]);
            return result;
        }, "GCD");
        gcdFn.SetDirectDelegate((Func<LispObject, LispObject, LispObject>)((a, b) =>
        {
            if (a is not Fixnum && a is not Bignum)
                throw new LispErrorException(new LispTypeError("GCD: argument is not an integer", a, Startup.Sym("INTEGER")));
            if (b is not Fixnum && b is not Bignum)
                throw new LispErrorException(new LispTypeError("GCD: argument is not an integer", b, Startup.Sym("INTEGER")));
            return Runtime.Gcd(a, b);
        }));
        Emitter.CilAssembler.RegisterFunction("GCD", gcdFn);

        // MIN: n-ary minimum (1+ args required)
        var minFn = new LispFunction(args => {
            if (args.Length == 0)
                throw new LispErrorException(new LispProgramError("MIN: too few arguments: 0 (expected at least 1)"));
            LispObject result = args[0];
            Runtime.AsReal("MIN", result); // type check
            for (int i = 1; i < args.Length; i++)
                result = Runtime.Min(result, args[i]);
            return result;
        }, "MIN", -1);
        // Direct entries for one to three arguments: (reduce #'min ...), (apply #'min ...)
        // and (funcall #'min a b) then build no argument array.
        minFn.SetDirectDelegate((Func<LispObject, LispObject>)(a => { Runtime.AsReal("MIN", a); return a; }));
        minFn.SetDirectDelegate((Func<LispObject, LispObject, LispObject>)Runtime.Min);
        minFn.SetDirectDelegate((Func<LispObject, LispObject, LispObject, LispObject>)((a, b, c) => Runtime.Min(Runtime.Min(a, b), c)));
        Emitter.CilAssembler.RegisterFunction("MIN", minFn);

        // MAX: n-ary maximum (1+ args required)
        var maxFn = new LispFunction(args => {
            if (args.Length == 0)
                throw new LispErrorException(new LispProgramError("MAX: too few arguments: 0 (expected at least 1)"));
            LispObject result = args[0];
            Runtime.AsReal("MAX", result); // type check
            for (int i = 1; i < args.Length; i++)
                result = Runtime.Max(result, args[i]);
            return result;
        }, "MAX", -1);
        // Direct entries for one to three arguments: (reduce #'max ...), (apply #'max ...)
        // and (funcall #'max a b) then build no argument array.
        maxFn.SetDirectDelegate((Func<LispObject, LispObject>)(a => { Runtime.AsReal("MAX", a); return a; }));
        maxFn.SetDirectDelegate((Func<LispObject, LispObject, LispObject>)Runtime.Max);
        maxFn.SetDirectDelegate((Func<LispObject, LispObject, LispObject, LispObject>)((a, b, c) => Runtime.Max(Runtime.Max(a, b), c)));
        Emitter.CilAssembler.RegisterFunction("MAX", maxFn);

        // INTEGER-DECODE-FLOAT: (integer-decode-float f) => (values significand exponent sign)
        Emitter.CilAssembler.RegisterFunction("INTEGER-DECODE-FLOAT",
            new LispFunction(args => {
                // A single-float must be decoded from its OWN 24-bit representation,
                // not promoted to double (which yields a 53-bit mantissa and a tiny
                // exponent). That broke anything relying on the true ulp: e.g.
                // rationalize's rounding interval on single-floats.
                if (args[0] is not (SingleFloat or DoubleFloat))
                    throw new LispErrorException(new LispTypeError("INTEGER-DECODE-FLOAT: not a float", args[0], Startup.Sym("FLOAT")));
                if (args[0] is SingleFloat sfv)
                {
                    float f = sfv.Value;
                    if (float.IsNaN(f) || float.IsInfinity(f))
                        throw new LispErrorException(new LispError(
                            "INTEGER-DECODE-FLOAT: argument is not a finite float (NaN or infinity)")
                        { ConditionTypeName = "FLOATING-POINT-INVALID-OPERATION" });
                    // BitConverter.SingleToInt32Bits is .NET Core 2.0+ (absent in
                    // netstandard2.0, the emit-free runtime target). GetBytes+ToInt32
                    // round-trips through the same endianness, so it is an equivalent
                    // raw IEEE-754 bit reinterpret.
                    int sbits = BitConverter.ToInt32(BitConverter.GetBytes(f), 0);
                    int ssign = (sbits < 0) ? -1 : 1;
                    int sexp = (sbits >> 23) & 0xFF;
                    int smant = sbits & 0x7FFFFF;
                    if (sexp == 0) { sexp = smant == 0 ? 0 : -149; }
                    else { smant |= (1 << 23); sexp = sexp - 127 - 23; }
                    return MultipleValues.Values(new Fixnum(smant), new Fixnum(sexp), new Fixnum(ssign));
                }
                double d = Runtime.ObjToDouble(args[0]);
                // NaN/Inf have no (significand * radix^exponent * sign) decomposition;
                // the 0x7FF exponent field would yield garbage. SBCL signals
                // FLOATING-POINT-INVALID-OPERATION; cl-store relies on this to route
                // non-finite floats through its special-float codes.
                if (double.IsNaN(d) || double.IsInfinity(d))
                    throw new LispErrorException(new LispError(
                        "INTEGER-DECODE-FLOAT: argument is not a finite float (NaN or infinity)")
                    { ConditionTypeName = "FLOATING-POINT-INVALID-OPERATION" });
                long bits = BitConverter.DoubleToInt64Bits(d);
                int sign = (bits < 0) ? -1 : 1;
                int exponent = (int)((bits >> 52) & 0x7FFL);
                long mantissa = bits & 0xFFFFFFFFFFFFFL;
                if (exponent == 0) { // denormalized (or zero, whose exponent is 0 as in SBCL)
                    exponent = mantissa == 0 ? 0 : -1074;
                } else {
                    mantissa |= (1L << 52);
                    exponent = exponent - 1023 - 52;
                }
                return MultipleValues.Values(new Fixnum(mantissa), new Fixnum(exponent), new Fixnum(sign));
            }, "INTEGER-DECODE-FLOAT", 1).WithArgCount(1, 1));

        // DECODE-FLOAT: (decode-float f) => (values significand exponent sign)
        Emitter.CilAssembler.RegisterFunction("DECODE-FLOAT",
            new LispFunction(args => {
                if (args[0] is not (SingleFloat or DoubleFloat))
                    throw new LispErrorException(new LispTypeError("DECODE-FLOAT: not a float", args[0], Startup.Sym("FLOAT")));
                double d = Runtime.ObjToDouble(args[0]);
                // Non-finite floats have no valid decode; signal like SBCL.
                if (double.IsNaN(d) || double.IsInfinity(d))
                    throw new LispErrorException(new LispError(
                        "DECODE-FLOAT: argument is not a finite float (NaN or infinity)")
                    { ConditionTypeName = "FLOATING-POINT-INVALID-OPERATION" });
                // CLHS: significand and sign are floats of the SAME format as the argument.
                bool single = args[0] is SingleFloat;
                LispObject MakeF(double v) => single ? new SingleFloat((float)v) : (LispObject)new DoubleFloat(v);
                // Use the sign BIT, not (d < 0): -0.0 < 0 is false in IEEE, which dropped
                // the sign of -0.0. Matches float-sign / integer-decode-float.
                double signVal = Compat.IsNegative(d) ? -1.0 : 1.0;
                d = Math.Abs(d);
                if (d == 0.0) {
                    return MultipleValues.Values(MakeF(0.0), new Fixnum(0), MakeF(signVal));
                }
                // Exponent from the bits, significand by scaleB. Dividing by a
                // separately built 2^exponent failed at the top of the range:
                // 2^1024 is not a double, so every value >= 2^1023 decoded to a
                // 0.0 significand.
                long bits = BitConverter.DoubleToInt64Bits(d);
                int biased = (int)((bits >> 52) & 0x7FF);
                int exponent = biased != 0
                    ? biased - 1022
                    : BitLength(bits & 0xFFFFFFFFFFFFFL) - 1074;
                double significand = Compat.ScaleB(d, -exponent);
                return MultipleValues.Values(MakeF(significand), new Fixnum(exponent), MakeF(signVal));
            }, "DECODE-FLOAT", 1).WithArgCount(1, 1));

        // SCALE-FLOAT: FLOAT * 2^SCALE with a single rounding. Multiplying by a
        // separately built 2^SCALE loses the answer whenever that power of two is
        // itself out of range (2^-149 as a single, 2^128, 2^1074 as a double) even
        // though the product is representable, so the exponent is applied with
        // scaleB. A single is scaled in double precision, which holds every single
        // value exactly across the single range, and then rounded once to single.
        Emitter.CilAssembler.RegisterFunction("SCALE-FLOAT",
            new LispFunction(args => {
                if (args[1] is not Fixnum && args[1] is not Bignum)
                    throw new LispErrorException(new LispTypeError(
                        "SCALE-FLOAT: scale is not an integer", args[1], Startup.Sym("INTEGER")));
                // A bignum scale saturates: any |scale| beyond a few thousand
                // already over- or underflows both formats.
                int n = args[1] is Fixnum fx
                    ? (int)Compat.Clamp(fx.Value, -100000L, 100000L)
                    : (((Bignum)args[1]).Value.Sign < 0 ? -100000 : 100000);
                switch (args[0])
                {
                    case SingleFloat sf:
                        return new SingleFloat((float)Compat.ScaleB(sf.Value, n));
                    case DoubleFloat df:
                        return new DoubleFloat(Compat.ScaleB(df.Value, n));
                    default:
                        throw new LispErrorException(new LispTypeError(
                            "SCALE-FLOAT: argument is not a float", args[0], Startup.Sym("FLOAT")));
                }
            }, "SCALE-FLOAT", 2).WithArgCount(2, 2));

        // FLOAT-RADIX: always 2 for IEEE floats
        Emitter.CilAssembler.RegisterFunction("FLOAT-RADIX",
            new LispFunction(args => {
                var fr = Runtime.Primary(args[0]);
                if (fr is not SingleFloat && fr is not DoubleFloat)
                    throw new LispErrorException(new LispTypeError("FLOAT-RADIX: not a float: " + Runtime.FormatObject(fr, true), fr, Startup.Sym("FLOAT")));
                return new Fixnum(2);
            }, "FLOAT-RADIX", 1).WithArgCount(1, 1));

        // FLOAT-DIGITS: how many digits the argument's FORMAT holds -- 24 for a
        // single, 53 for a double. It answered 53 for every argument, so a single
        // float claimed a double's mantissa and a non-float got an answer at all.
        Emitter.CilAssembler.RegisterFunction("FLOAT-DIGITS",
            new LispFunction(args => new Fixnum(FloatFormatDigits("FLOAT-DIGITS", args[0])),
                             "FLOAT-DIGITS", 1).WithArgCount(1, 1));

        // FLOAT-PRECISION: how many digits this VALUE actually carries. That is
        // the format's digit count for a normal float, fewer for a denormal (whose
        // leading zeros are not significant), and zero for a zero.
        Emitter.CilAssembler.RegisterFunction("FLOAT-PRECISION",
            new LispFunction(args => new Fixnum(FloatValuePrecision(args[0])), "FLOAT-PRECISION", 1).WithArgCount(1, 1));

        // FLOAT-SIGN: (float-sign f1 &optional f2) => the sign of f1 on the
        // magnitude of f2 (1 by default), IN F2'S FORMAT. Returning a double
        // whatever came in made (float-sign 1.5) answer 1.0d0 where every other
        // implementation answers 1.0.
        Emitter.CilAssembler.RegisterFunction("FLOAT-SIGN",
            new LispFunction(args => {
                if (args.Length < 1 || args.Length > 2)
                    throw new LispErrorException(new LispProgramError(
                        "FLOAT-SIGN: takes 1 or 2 arguments"));
                double f1 = FloatArgValue("FLOAT-SIGN", args[0]);
                // A negative zero is negative here: its sign bit is what the
                // function reports, and 0.0 < 0 is false.
                bool neg = f1 < 0 || (f1 == 0.0 && double.IsNegativeInfinity(1.0 / f1));
                if (args.Length == 1)
                    return args[0] is SingleFloat
                        ? (LispObject)new SingleFloat(neg ? -1.0f : 1.0f)
                        : new DoubleFloat(neg ? -1.0 : 1.0);
                double f2 = FloatArgValue("FLOAT-SIGN", args[1]);
                double signed = neg ? -Math.Abs(f2) : Math.Abs(f2);
                // The result is the sign of the first argument carried on the
                // magnitude of the second, which is a product of the two -- so
                // float contagion applies and a double on EITHER side wins.
                return (args[0] is DoubleFloat || args[1] is DoubleFloat)
                    ? (LispObject)new DoubleFloat(signed)
                    : new SingleFloat((float)signed);
            }, "FLOAT-SIGN", -1));
    }


}

/// <summary>
/// Raw float arithmetic for compiled code at (safety 3). An infinite
/// result of finite operands signals FLOATING-POINT-OVERFLOW; an infinite
/// operand propagates and a quotient by zero stays the IEEE infinity. The cold
/// path only throws, so nothing has to stay live across it.
/// </summary>
public static class FloatLane
{
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static double AddD(double a, double b)
    {
        double r = a + b;
        if (!(System.Math.Abs(r) <= double.MaxValue)
            && (double.IsNaN(r) ? !double.IsNaN(a) && !double.IsNaN(b) : !double.IsInfinity(a) && !double.IsInfinity(b)))
            throw Fault('+', a, b, r);
        return r;
    }

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static float AddS(float a, float b)
    {
        float r = a + b;
        if (!(System.Math.Abs(r) <= float.MaxValue)
            && (float.IsNaN(r) ? !float.IsNaN(a) && !float.IsNaN(b) : !float.IsInfinity(a) && !float.IsInfinity(b)))
            throw Fault('+', a, b, r);
        return r;
    }

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static double SubtractD(double a, double b)
    {
        double r = a - b;
        if (!(System.Math.Abs(r) <= double.MaxValue)
            && (double.IsNaN(r) ? !double.IsNaN(a) && !double.IsNaN(b) : !double.IsInfinity(a) && !double.IsInfinity(b)))
            throw Fault('-', a, b, r);
        return r;
    }

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static float SubtractS(float a, float b)
    {
        float r = a - b;
        if (!(System.Math.Abs(r) <= float.MaxValue)
            && (float.IsNaN(r) ? !float.IsNaN(a) && !float.IsNaN(b) : !float.IsInfinity(a) && !float.IsInfinity(b)))
            throw Fault('-', a, b, r);
        return r;
    }

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static double MultiplyD(double a, double b)
    {
        double r = a * b;
        if (!(System.Math.Abs(r) <= double.MaxValue)
            && (double.IsNaN(r) ? !double.IsNaN(a) && !double.IsNaN(b) : !double.IsInfinity(a) && !double.IsInfinity(b)))
            throw Fault('*', a, b, r);
        return r;
    }

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static float MultiplyS(float a, float b)
    {
        float r = a * b;
        if (!(System.Math.Abs(r) <= float.MaxValue)
            && (float.IsNaN(r) ? !float.IsNaN(a) && !float.IsNaN(b) : !float.IsInfinity(a) && !float.IsInfinity(b)))
            throw Fault('*', a, b, r);
        return r;
    }

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static double DivideD(double a, double b)
    {
        double r = a / b;
        if (!(System.Math.Abs(r) <= double.MaxValue)
            && (double.IsNaN(r) ? !double.IsNaN(a) && !double.IsNaN(b) : !double.IsInfinity(a) && !double.IsInfinity(b)))
            throw Fault('/', a, b, r);
        return r;
    }

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static float DivideS(float a, float b)
    {
        float r = a / b;
        if (!(System.Math.Abs(r) <= float.MaxValue)
            && (float.IsNaN(r) ? !float.IsNaN(a) && !float.IsNaN(b) : !float.IsInfinity(a) && !float.IsInfinity(b)))
            throw Fault('/', a, b, r);
        return r;
    }

    /// <summary>True for an infinity or a NaN.</summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static bool NonFiniteD(double r) => !(System.Math.Abs(r) <= double.MaxValue);

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static bool NonFiniteS(float r) => !(System.Math.Abs(r) <= float.MaxValue);

    /// <summary>A double narrowed to a single-float, as FLOAT does.</summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static float NarrowD(double d)
    {
        float f = (float)d;
        if (float.IsInfinity(f) && !double.IsInfinity(d))
            throw Runtime.FloatingPointOverflow("FLOAT", new DoubleFloat(d), new SingleFloat(1f));
        return f;
    }

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static double SinhD(double x)
    {
        double r = System.Math.Sinh(x);
        if (System.Math.Abs(r) > double.MaxValue && !double.IsInfinity(x)) throw Runtime.FloatingPointOverflow("SINH", new DoubleFloat(x));
        return r;
    }

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static double CoshD(double x)
    {
        double r = System.Math.Cosh(x);
        if (System.Math.Abs(r) > double.MaxValue && !double.IsInfinity(x)) throw Runtime.FloatingPointOverflow("COSH", new DoubleFloat(x));
        return r;
    }

    /// <summary>The condition of OP on A and B giving R, a NaN or an infinity
    /// from operands that are not: FLOATING-POINT-INVALID-OPERATION for a NaN,
    /// DIVISION-BY-ZERO for a quotient by zero, else FLOATING-POINT-OVERFLOW.</summary>
    [MethodImpl(MethodImplOptions.NoInlining)]
    internal static LispErrorException Fault(char op, double a, double b, double r)
        => Runtime.FloatFault(op.ToString(), new DoubleFloat(a), new DoubleFloat(b), double.IsNaN(r), op == '/' && b == 0.0);

    [MethodImpl(MethodImplOptions.NoInlining)]
    internal static LispErrorException Fault(char op, float a, float b, float r)
        => Runtime.FloatFault(op.ToString(), new SingleFloat(a), new SingleFloat(b), float.IsNaN(r), op == '/' && b == 0f);

    /// <summary>LOG of a double declared to have a DOUBLE-FLOAT logarithm, at
    /// (safety 3): zero signals DIVISION-BY-ZERO.</summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static double LogD(double x)
    {
        if (x == 0.0) throw Runtime.DivisionByZero("LOG", new DoubleFloat(x));
        return Runtime.LogDoubleChecked(x);
    }

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static double SinD(double x)
    {
        double r = System.Math.Sin(x);
        if (double.IsNaN(r) && !double.IsNaN(x)) throw Runtime.FloatInvalid("SIN", new DoubleFloat(x));
        return r;
    }

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static double CosD(double x)
    {
        double r = System.Math.Cos(x);
        if (double.IsNaN(r) && !double.IsNaN(x)) throw Runtime.FloatInvalid("COS", new DoubleFloat(x));
        return r;
    }

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static double TanD(double x)
    {
        double r = System.Math.Tan(x);
        if (double.IsNaN(r) && !double.IsNaN(x)) throw Runtime.FloatInvalid("TAN", new DoubleFloat(x));
        return r;
    }
}

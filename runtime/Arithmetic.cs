using System.Numerics;
using System.Runtime.CompilerServices;

namespace DotCL;

public static class Arithmetic
{
    // --- Addition ---
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static Number Add(Number a, Number b)
    {
        // Fixnum fast path: avoid BigInteger when result fits in long
        if (a is Fixnum fa && b is Fixnum fb)
        {
            long av = fa.Value, bv = fb.Value, r = av + bv;
            // Overflow check: sign of result must be consistent
            if (((av ^ bv) < 0) || ((av ^ r) >= 0))
                return Fixnum.Make(r);
            return AddIntegers(a, b);
        }

        // SingleFloat fast path: common in numeric code
        if (a is SingleFloat sfa && b is SingleFloat sfb)
            return new SingleFloat(sfa.Value + sfb.Value);

        // DoubleFloat fast path
        if (a is DoubleFloat da && b is DoubleFloat db)
            return new DoubleFloat(da.Value + db.Value);

        // Complex contagion
        if (a is LispComplex || b is LispComplex)
            return AddComplex(a, b);

        // Float contagion
        if (a is DoubleFloat || b is DoubleFloat)
            return new DoubleFloat(ToDoubleChecked(a, "+") + ToDoubleChecked(b, "+"));
        if (a is SingleFloat || b is SingleFloat)
            return new SingleFloat(ToSingleChecked(a, "+") + ToSingleChecked(b, "+"));

        // Exact arithmetic
        return AddExact(a, b);
    }

    [MethodImpl(MethodImplOptions.NoInlining)]
    private static Number AddComplex(Number a, Number b)
    {
        if (TryDoubleParts(a, out double aar, out double aai)
            && TryDoubleParts(b, out double abr, out double abi))
            return new DoubleComplex(aar + abr, aai + abi);
        var ac = AsComplex(a);
        var bc = AsComplex(b);
        return MakeComplex(Add(ac.Real, bc.Real), Add(ac.Imaginary, bc.Imaginary));
    }

    [MethodImpl(MethodImplOptions.NoInlining)]
    private static Number AddExact(Number a, Number b)
    {
        if (a is Bignum or Fixnum && b is Bignum or Fixnum)
            return Bignum.MakeInteger(IntValue(a) + IntValue(b));

        var (an, ad) = AsRational(a);
        var (bn, bd) = AsRational(b);
        if (BothExact(a, b)) return RationalAddSub(an, ad, bn, bd, false);
        return (Number)Ratio.Make(an * bd + bn * ad, ad * bd);
    }

    // --- Subtraction ---
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static Number Subtract(Number a, Number b)
    {
        // Fixnum fast path
        if (a is Fixnum fa && b is Fixnum fb)
        {
            long av = fa.Value, bv = fb.Value, r = av - bv;
            if (((av ^ bv) >= 0) || ((av ^ r) >= 0))
                return Fixnum.Make(r);
            return SubtractIntegers(a, b);
        }

        // SingleFloat fast path
        if (a is SingleFloat sfa && b is SingleFloat sfb)
            return new SingleFloat(sfa.Value - sfb.Value);

        // DoubleFloat fast path
        if (a is DoubleFloat da && b is DoubleFloat db)
            return new DoubleFloat(da.Value - db.Value);

        if (a is LispComplex || b is LispComplex)
            return SubtractComplex(a, b);

        if (a is DoubleFloat || b is DoubleFloat)
            return new DoubleFloat(ToDoubleChecked(a, "-") - ToDoubleChecked(b, "-"));
        if (a is SingleFloat || b is SingleFloat)
            return new SingleFloat(ToSingleChecked(a, "-") - ToSingleChecked(b, "-"));

        return SubtractExact(a, b);
    }

    [MethodImpl(MethodImplOptions.NoInlining)]
    private static Number SubtractComplex(Number a, Number b)
    {
        if (TryDoubleParts(a, out double sar, out double sai)
            && TryDoubleParts(b, out double sbr, out double sbi))
            return new DoubleComplex(sar - sbr, sai - sbi);
        var ac = AsComplex(a);
        var bc = AsComplex(b);
        return MakeComplex(Subtract(ac.Real, bc.Real), Subtract(ac.Imaginary, bc.Imaginary));
    }

    [MethodImpl(MethodImplOptions.NoInlining)]
    private static Number SubtractExact(Number a, Number b)
    {
        if (a is Bignum or Fixnum && b is Bignum or Fixnum)
            return Bignum.MakeInteger(IntValue(a) - IntValue(b));

        var (an, ad) = AsRational(a);
        var (bn, bd) = AsRational(b);
        if (BothExact(a, b)) return RationalAddSub(an, ad, bn, bd, true);
        return (Number)Ratio.Make(an * bd - bn * ad, ad * bd);
    }

    // --- Multiplication ---
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static Number Multiply(Number a, Number b)
    {
        if (a is Fixnum fa && b is Fixnum fb)
        {
            long hi = Compat.BigMul(fa.Value, fb.Value, out long lo);
            if (hi == (lo >> 63)) return Fixnum.Make(lo);
            return MultiplyIntegers(a, b);
        }
        if (a is Bignum or Fixnum && b is Bignum or Fixnum)
            return MultiplyIntegers(a, b);

        // SingleFloat fast path
        if (a is SingleFloat sfa && b is SingleFloat sfb)
            return new SingleFloat(sfa.Value * sfb.Value);

        // DoubleFloat fast path
        if (a is DoubleFloat da && b is DoubleFloat db)
            return new DoubleFloat(da.Value * db.Value);

        if (a is LispComplex || b is LispComplex)
            return MultiplyComplex(a, b);

        if (a is DoubleFloat || b is DoubleFloat)
            return new DoubleFloat(ToDoubleChecked(a, "*") * ToDoubleChecked(b, "*"));
        if (a is SingleFloat || b is SingleFloat)
            return new SingleFloat(ToSingleChecked(a, "*") * ToSingleChecked(b, "*"));

        return MultiplyRational(a, b);
    }

    // Out of line for the reason given at Divide.
    [MethodImpl(MethodImplOptions.NoInlining)]
    private static Number MultiplyComplex(Number a, Number b)
    {
        // A real factor scales each part. Going through the (a+bi)(c+di) form
        // with an imaginary part of zero instead multiplies that zero by the
        // other part, and 0 * infinity is NaN: (* 1 #C(inf 0.0)) came back as
        // #C(inf NaN). It also loses a signed zero, since 0*x + 0*y is +0.0
        // whatever the signs were. Scaling keeps both.
        if (a is not LispComplex && b is LispComplex bsc)
        {
            if (TryDoubleParts(a, out double sar, out _)
                && TryDoubleParts(bsc, out double sbr, out double sbi))
                return new DoubleComplex(sar * sbr, sar * sbi);
            return MakeComplex(Multiply(a, bsc.Real), Multiply(a, bsc.Imaginary));
        }
        if (b is not LispComplex && a is LispComplex asc)
        {
            if (TryDoubleParts(asc, out double ascr, out double asci)
                && TryDoubleParts(b, out double sbr, out _))
                return new DoubleComplex(ascr * sbr, asci * sbr);
            return MakeComplex(Multiply(asc.Real, b), Multiply(asc.Imaginary, b));
        }
        // All-double: the general form below boxes each of the four products
        // and both of the sums, seven allocations to produce one result. It
        // is the same formula over the same doubles rounded at the same
        // points, so this answers bit-identically without the intermediates.
        if (TryDoubleParts(a, out double mar, out double mai)
            && TryDoubleParts(b, out double mbr, out double mbi))
            return new DoubleComplex(mar * mbr - mai * mbi,
                                     mar * mbi + mai * mbr);
        var ac = AsComplex(a);
        var bc = AsComplex(b);
        // (a+bi)(c+di) = (ac-bd) + (ad+bc)i
        return MakeComplex(
            Subtract(Multiply(ac.Real, bc.Real), Multiply(ac.Imaginary, bc.Imaginary)),
            Add(Multiply(ac.Real, bc.Imaginary), Multiply(ac.Imaginary, bc.Real)));
    }

    [MethodImpl(MethodImplOptions.NoInlining)]
    private static Number MultiplyRational(Number a, Number b)
    {
        var (an, ad) = AsRational(a);
        var (bn, bd) = AsRational(b);
        if (BothExact(a, b)) return RationalMultiply(an, ad, bn, bd);
        return (Number)Ratio.Make(an * bn, ad * bd);
    }

    [MethodImpl(MethodImplOptions.NoInlining)]
    internal static Number AddIntegers(LispObject a, LispObject b) =>
        Bignum.MakeInteger(IntValue(a) + IntValue(b));

    [MethodImpl(MethodImplOptions.NoInlining)]
    internal static Number SubtractIntegers(LispObject a, LispObject b) =>
        Bignum.MakeInteger(IntValue(a) - IntValue(b));

    [MethodImpl(MethodImplOptions.NoInlining)]
    internal static Number MultiplyIntegers(LispObject a, LispObject b) =>
        Bignum.MakeInteger(MultiplyBig(IntValue(a), IntValue(b)));

    internal static BigInteger MultiplyBig(BigInteger x, BigInteger y)
    {
#if !NETSTANDARD2_0
        var mx = BigInteger.Abs(x);
        var my = BigInteger.Abs(y);
        long lx = mx.GetBitLength(), ly = my.GetBitLength();
        long words = ((lx + 31) >> 5) * ((ly + 31) >> 5);
        if (lx <= MulWordsMax * 64 && ly <= MulWordsMax * 64 && words >= 9)
        {
            BigInteger r;
            if (lx <= 128 && ly <= 128) r = Multiply128(mx, my);
            else if (words >= 80 && lx > 32 && ly > 32) r = MultiplyWords(mx, my, lx, ly);
            else return x * y;
            return (x.Sign ^ y.Sign) < 0 ? -r : r;
        }
#endif
        return x * y;
    }

#if !NETSTANDARD2_0
    // BigInteger multiplies in 32-bit limbs; the 64-bit-limb paths win at 9 or
    // more such limb products for 128 bits, and at 80 or more for wider operands.
    [SkipLocalsInit]
    private static BigInteger Multiply128(BigInteger x, BigInteger y)
    {
        UInt128 a = (UInt128)x, b = (UInt128)y;
        ulong a0 = (ulong)a, a1 = (ulong)(a >> 64), b0 = (ulong)b, b1 = (ulong)(b >> 64);
        UInt128 p00 = (UInt128)a0 * b0, p01 = (UInt128)a0 * b1, p10 = (UInt128)a1 * b0;
        UInt128 mid = (p00 >> 64) + (ulong)p01 + (ulong)p10;
        UInt128 hi = (mid >> 64) + (p01 >> 64) + (p10 >> 64) + (UInt128)a1 * b1;
        Span<ulong> r = stackalloc ulong[4];
        r[0] = (ulong)p00;
        r[1] = (ulong)mid;
        r[2] = (ulong)hi;
        r[3] = (ulong)(hi >> 64);
        return new BigInteger(System.Runtime.InteropServices.MemoryMarshal.AsBytes(r), isUnsigned: true);
    }

    private const int MulWordsMax = 32;

    [SkipLocalsInit]
    private static BigInteger MultiplyWords(BigInteger x, BigInteger y, long lx, long ly)
    {
        Span<ulong> a = stackalloc ulong[MulWordsMax];
        Span<ulong> b = stackalloc ulong[MulWordsMax];
        Span<ulong> r = stackalloc ulong[2 * MulWordsMax];
        int na = (int)((lx + 63) >> 6), nb = (int)((ly + 63) >> 6);
        a.Clear(); b.Clear(); r.Slice(0, na + nb).Clear();
        x.TryWriteBytes(System.Runtime.InteropServices.MemoryMarshal.AsBytes(a), out _, isUnsigned: true);
        y.TryWriteBytes(System.Runtime.InteropServices.MemoryMarshal.AsBytes(b), out _, isUnsigned: true);
        for (int i = 0; i < na; i++)
        {
            ulong carry = 0, ai = a[i];
            for (int j = 0; j < nb; j++)
            {
                ulong hi = Math.BigMul(ai, b[j], out ulong lo);
                lo += carry;
                hi += lo < carry ? 1UL : 0UL;
                ulong t = r[i + j] + lo;
                hi += t < lo ? 1UL : 0UL;
                r[i + j] = t;
                carry = hi;
            }
            r[i + nb] = carry;
        }
        return new BigInteger(System.Runtime.InteropServices.MemoryMarshal.AsBytes(r.Slice(0, na + nb)), isUnsigned: true);
    }
#endif

#if !NETSTANDARD2_0
    private const int RemWordsMax = 32;

    /// <summary>x % y (the sign of x), with 64-bit limbs when |y| has 2 to 32
    /// limbs and |x| at least 2 more and at most 64: Knuth's algorithm D, each
    /// quotient limb estimated with a precomputed reciprocal of the divisor's top
    /// limb. A quotient of one or two limbs is left to BigInteger, which needs no
    /// reciprocal.</summary>
    internal static BigInteger RemainderBig(BigInteger x, BigInteger y)
    {
        if (y.IsZero) return x % y;
        var mx = BigInteger.Abs(x);
        var my = BigInteger.Abs(y);
        long lx = mx.GetBitLength(), ly = my.GetBitLength();
        int m = (int)((lx + 63) >> 6), n = (int)((ly + 63) >> 6);
        if (n == 1 && TryOneWordRemainder(mx, (ulong)my, out var rem))
            return x.Sign < 0 ? -(BigInteger)rem : (BigInteger)rem;
        if (n < 2 || n > RemWordsMax || m > 2 * RemWordsMax || m - n < 2)
            return x % y;
        var r = RemainderWords(mx, my, m, n);
        return x.Sign < 0 ? -r : r;
    }

    /// <summary>The remainder of non-negative X of at most two 64-bit limbs by the one-word D, in one 128-bit
    /// division. Longer dividends return false: BigInteger reduces them faster (measured: at 3 limbs and more the
    /// 128-bit remainder per limb is slower than BigInteger's own, the more so for a divisor under 2^32).</summary>
    private static bool TryOneWordRemainder(BigInteger x, ulong d, out ulong rem)
    {
        rem = 0;
        if (x.GetBitLength() > 128) return false;
        rem = (ulong)((UInt128)x % d);
        return true;
    }

    [SkipLocalsInit]
    private static BigInteger RemainderWords(BigInteger x, BigInteger y, int m, int n)
    {
        Span<ulong> u = stackalloc ulong[2 * RemWordsMax + 1];
        Span<ulong> v = stackalloc ulong[RemWordsMax];
        u.Slice(0, m + 1).Clear(); v.Slice(0, n).Clear();
        x.TryWriteBytes(System.Runtime.InteropServices.MemoryMarshal.AsBytes(u.Slice(0, m)), out _, isUnsigned: true);
        y.TryWriteBytes(System.Runtime.InteropServices.MemoryMarshal.AsBytes(v.Slice(0, n)), out _, isUnsigned: true);
        int s = System.Numerics.BitOperations.LeadingZeroCount(v[n - 1]);
        if (s != 0)
        {
            for (int i = n - 1; i > 0; i--) v[i] = (v[i] << s) | (v[i - 1] >> (64 - s));
            v[0] <<= s;
            u[m] = u[m - 1] >> (64 - s);
            for (int i = m - 1; i > 0; i--) u[i] = (u[i] << s) | (u[i - 1] >> (64 - s));
            u[0] <<= s;
        }
        ulong d = v[n - 1], d2 = v[n - 2];
        ulong inv = Reciprocal(d);
        for (int j = m - n; j >= 0; j--)
        {
            ulong uh = u[j + n], ul = u[j + n - 1];
            ulong qhat, rhat;
            bool rbig = false;
            if (uh >= d)
            {
                qhat = ulong.MaxValue;
                rhat = ul + d;
                rbig = rhat < ul;
            }
            else
            {
                qhat = Div2By1(uh, ul, d, inv, out rhat);
            }
            while (!rbig)
            {
                UInt128 lhs = (UInt128)qhat * d2;
                UInt128 rhs = ((UInt128)rhat << 64) | u[j + n - 2];
                if (lhs <= rhs) break;
                qhat--;
                ulong r2 = rhat + d;
                rbig = r2 < rhat;
                rhat = r2;
            }
            ulong carry = 0;
            for (int i = 0; i < n; i++)
            {
                UInt128 p = (UInt128)qhat * v[i] + carry;
                ulong plo = (ulong)p;
                carry = (ulong)(p >> 64);
                ulong t = u[i + j] - plo;
                carry += t > u[i + j] ? 1UL : 0UL;
                u[i + j] = t;
            }
            ulong top = u[j + n];
            u[j + n] = top - carry;
            if (carry > top)
            {
                ulong c = 0;
                for (int i = 0; i < n; i++)
                {
                    ulong a = u[i + j], b = v[i];
                    ulong t = a + b;
                    ulong c1 = t < a ? 1UL : 0UL;
                    ulong t2 = t + c;
                    ulong c2 = t2 < t ? 1UL : 0UL;
                    u[i + j] = t2;
                    c = c1 + c2;
                }
                u[j + n] += c;
            }
        }
        if (s != 0)
        {
            for (int i = 0; i < n - 1; i++) u[i] = (u[i] >> s) | (u[i + 1] << (64 - s));
            u[n - 1] >>= s;
        }
        return new BigInteger(System.Runtime.InteropServices.MemoryMarshal.AsBytes(u.Slice(0, n)), isUnsigned: true);
    }

    /// <summary>floor((2^128 - 1) / d) mod 2^64 for a normalized d, as
    /// (~d : 2^64 - 1) / d in two 64 by 32 bit steps (Hacker's Delight, divlu).</summary>
    private static ulong Reciprocal(ulong d)
    {
        const ulong b = 1UL << 32;
        ulong u1 = ~d;
        ulong vn1 = d >> 32, vn0 = d & 0xFFFFFFFF;
        ulong q1 = u1 / vn1, rhat = u1 - q1 * vn1;
        while (q1 >= b || q1 * vn0 > ((rhat << 32) | 0xFFFFFFFF))
        {
            q1--; rhat += vn1;
            if (rhat >= b) break;
        }
        ulong un21 = (u1 << 32) + 0xFFFFFFFF - q1 * d;
        ulong q0 = un21 / vn1;
        rhat = un21 - q0 * vn1;
        while (q0 >= b || q0 * vn0 > ((rhat << 32) | 0xFFFFFFFF))
        {
            q0--; rhat += vn1;
            if (rhat >= b) break;
        }
        return (q1 << 32) + q0;
    }

    /// <summary>(uh:ul) / d for a normalized d and uh &lt; d, with inv = floor((2^128 - 1) / d) mod 2^64
    /// (Moller and Granlund, "Improved division by invariant integers", algorithm 4).</summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    private static ulong Div2By1(ulong uh, ulong ul, ulong d, ulong inv, out ulong rem)
    {
        UInt128 q = (UInt128)inv * uh + (((UInt128)uh << 64) | ul);
        ulong q1 = (ulong)(q >> 64) + 1, q0 = (ulong)q;
        ulong r = ul - q1 * d;
        if (r > q0) { q1--; r += d; }
        if (r >= d) { q1++; r -= d; }
        rem = r;
        return q1;
    }
#else
    internal static BigInteger RemainderBig(BigInteger x, BigInteger y) => x % y;
#endif

    // --- Division ---
    // The complex and rational cases are kept out of line: inlined, their
    // BigInteger temporaries gave every caller a frame of several KB that the
    // prolog zeroes on each call, float division included.
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static Number Divide(Number a, Number b)
    {
        if (a is LispComplex || b is LispComplex)
            return DivideComplex(a, b);
        // Mixed float/rational division: the result type is a float, so IEEE
        // applies here as it does in Runtime.Divide -- (/ 1 0.0d0) must not
        // answer differently from (/ 1.0d0 0.0d0).
        if (a is DoubleFloat || b is DoubleFloat)
            return new DoubleFloat(ToDoubleChecked(a, "/") / ToDoubleChecked(b, "/"));
        if (a is SingleFloat || b is SingleFloat)
            return new SingleFloat(ToSingleChecked(a, "/") / ToSingleChecked(b, "/"));
        return DivideRational(a, b);
    }

    [MethodImpl(MethodImplOptions.NoInlining)]
    private static Number DivideComplex(Number a, Number b)
    {
        if (TryDoubleParts(a, out double dar, out double dai)
            && TryDoubleParts(b, out double dbr, out double dbi))
        {
            if (dbr == 0.0 && dbi == 0.0)
                throw new DivideByZeroException("Division by zero");
            var dq = new System.Numerics.Complex(dar, dai)
                     / new System.Numerics.Complex(dbr, dbi);
            return new DoubleComplex(dq.Real, dq.Imaginary);
        }
        var ac = AsComplex(a);
        var bc = AsComplex(b);
        static bool IsFlt(Number n) => n is SingleFloat || n is DoubleFloat;
        bool anyFloat = IsFlt(ac.Real) || IsFlt(ac.Imaginary) || IsFlt(bc.Real) || IsFlt(bc.Imaginary);
        if (anyFloat)
        {
            // Float complex division via System.Numerics (Smith's algorithm): the
            // denominator is scaled, so c^2+d^2 no longer over/underflows for extreme
            // magnitudes. The naive ((c^2+d^2)) form made (/ z (abs z)) for |z|~1e+/-170
            // hit divide-by-zero (denom->0) or NaN (denom->inf). Maxima signum(complex)
            // depends on this.
            var bcx = ToSystemComplex(bc);
            if (bcx.Real == 0.0 && bcx.Imaginary == 0.0)
                throw new DivideByZeroException("Division by zero");
            var q = ToSystemComplex(ac) / bcx;
            bool allSingle = !(ac.Real is DoubleFloat) && !(ac.Imaginary is DoubleFloat)
                          && !(bc.Real is DoubleFloat) && !(bc.Imaginary is DoubleFloat)
                          && (ac.Real is SingleFloat || ac.Imaginary is SingleFloat
                              || bc.Real is SingleFloat || bc.Imaginary is SingleFloat);
            return allSingle
                ? MakeComplex(new SingleFloat((float)q.Real), new SingleFloat((float)q.Imaginary))
                : new DoubleComplex(q.Real, q.Imaginary);
        }
        // Exact (integer/rational) complex division: (a+bi)/(c+di) =
        // ((ac+bd) + (bc-ad)i) / (c^2+d^2). BigInteger arithmetic: no overflow.
        var denom = Add(Multiply(bc.Real, bc.Real), Multiply(bc.Imaginary, bc.Imaginary));
        return MakeComplex(
            Divide(Add(Multiply(ac.Real, bc.Real), Multiply(ac.Imaginary, bc.Imaginary)), denom),
            Divide(Subtract(Multiply(ac.Imaginary, bc.Real), Multiply(ac.Real, bc.Imaginary)), denom));
    }

    [MethodImpl(MethodImplOptions.NoInlining)]
    private static Number DivideRational(Number a, Number b)
    {
        var (an, ad) = AsRational(a);
        var (bn, bd) = AsRational(b);
        // Division is multiplication by the reciprocal, which is the divisor
        // turned upside down -- still a reduced fraction, once the sign is moved
        // to the numerator.
        if (BothExact(a, b))
        {
            if (bn.IsZero) throw new DivideByZeroException("Division by zero");
            var rn = bd;
            var rd = bn;
            if (rd.Sign < 0) { rn = -rn; rd = -rd; }
            return RationalMultiply(an, ad, rn, rd);
        }
        return (Number)Ratio.Make(an * bd, ad * bn);
    }

    // --- Negate ---
    public static Number Negate(Number a)
    {
        return a switch
        {
            Fixnum f => f.Value != long.MinValue ? (Number)Fixnum.Make(-f.Value)
                : (Number)Bignum.MakeInteger(-(System.Numerics.BigInteger)f.Value),
            Bignum b => (Number)Bignum.MakeInteger(-b.Value),
            Ratio => Subtract(Fixnum.Make(0), a),
            SingleFloat sf => new SingleFloat(-sf.Value),
            DoubleFloat df => new DoubleFloat(-df.Value),
            LispDecimal d => Negate(d.ToRational()),   // standard op -> standard (rational) result
            LispComplex c => MakeComplex(Negate(c.Real), Negate(c.Imaginary)),
            _ => throw new NotImplementedException()
        };
    }

    // --- Abs ---
    public static Number Abs(Number a)
    {
        return a switch
        {
            Fixnum f => f.Value >= 0 ? f : (f.Value == long.MinValue ? (Number)new Bignum(-((BigInteger)f.Value)) : Fixnum.Make(System.Math.Abs(f.Value))),
            Bignum b => b.Value >= 0 ? b : new Bignum(BigInteger.Abs(b.Value)),
            Ratio r => r.Numerator >= 0 ? a : (Number)Ratio.Make(-r.Numerator, r.Denominator),
            SingleFloat sf => new SingleFloat(System.Math.Abs(sf.Value)),
            DoubleFloat df => new DoubleFloat(System.Math.Abs(df.Value)),
            LispDecimal d => Abs(d.ToRational()),   // standard op -> standard (rational) result
            // Magnitude via System.Numerics.Complex.Abs, which uses a scaled hypot
            // (max*sqrt(1+(min/max)^2)) so it doesn't over/underflow when re^2/im^2
            // would: e.g. (abs #C(1d170 1d170)) and (abs #C(1d-170 1d-170)) are exact
            // rather than +inf / 0. The naive sqrt(re^2+im^2) squared the magnitude.
            // Only a double part makes the magnitude a double. Rational parts give
            // a single float, because the magnitude is (sqrt (+ (* r r) (* i i)))
            // and SQRT of a rational answers in the default float format -- ABS of
            // a complex rational used to be the one place that said double while
            // SQRT of the same number said single.
            DoubleComplex dc => new DoubleFloat(
                System.Numerics.Complex.Abs(new System.Numerics.Complex(dc.RealValue, dc.ImagValue))),
            LispComplex c => (c.Real is DoubleFloat || c.Imaginary is DoubleFloat)
                ? (Number)new DoubleFloat(System.Numerics.Complex.Abs(ToSystemComplex(c)))
                : new SingleFloat((float)System.Numerics.Complex.Abs(ToSystemComplex(c))),
            _ => throw new NotImplementedException()
        };
    }

    // --- Modular arithmetic ---
    // |v| > 2^63, so |v| > |a| for every fixnum a (most-negative-fixnum is -2^63).
    private static readonly System.Numerics.BigInteger TwoTo63 = System.Numerics.BigInteger.One << 63;
    private static bool OutsideLong(System.Numerics.BigInteger v)
        => v > TwoTo63 || v < -TwoTo63;

    public static Number Mod(Number a, Number b)
    {
        // Fast path: both Fixnum
        if (a is Fixnum fa && b is Fixnum fb)
        {
            long av = fa.Value, bv = fb.Value;
            if (bv == 0) throw Runtime.QuotientByZero(av);
            if (bv == -1) return Fixnum.Make(0);
            long r = av % bv;
            // CL mod: result has same sign as divisor
            if (r != 0 && ((r ^ bv) < 0)) r += bv;
            return Fixnum.Make(r);
        }
        // A fixnum by a bignum: the bignum's magnitude is larger than any fixnum's,
        // so the quotient's floor is 0 (same signs, or a = 0) or -1. No BigInteger
        // division: (mod x (expt 2 64)) is how code keeps a value in 64 bits.
        if (b is Fixnum { Value: 0 }) throw Runtime.QuotientByZero(a, b);
        if (a is Fixnum sa && b is Bignum sb && OutsideLong(sb.Value))
        {
            long av = sa.Value;
            if (av == 0 || (av > 0) == (sb.Value.Sign > 0)) return sa;
            return (Number)Bignum.MakeInteger(sb.Value + av);
        }
#if !NETSTANDARD2_0
        // A bignum by a one-word divisor: reduce 64-bit limbs and box the fixnum once.
        if (a is Bignum ba && b is Fixnum fbd)
        {
            ulong d = fbd.Value < 0 ? (ulong)(-(fbd.Value + 1)) + 1 : (ulong)fbd.Value;
            if (TryOneWordRemainder(BigInteger.Abs(ba.Value), d, out var ur))
            {
                long r = ba.Value.Sign < 0 ? -(long)ur : (long)ur;
                if (r != 0 && ((r ^ fbd.Value) < 0)) r += fbd.Value;
                return Fixnum.Make(r);
            }
        }
#endif
        // A float operand: MOD is the second value of FLOOR, computed the way
        // FLOOR computes it (see FloatRound), but without boxing a quotient
        // that MOD throws away.
        if (IsFloatNum(a) || IsFloatNum(b))
            return FloatRemainder(a, b, false) ?? Floor(a, b).remainder;
        // A ratio operand: the same, exactly. The integer path below reads the
        // numerators only, so (mod 7/2 1) came back as 0.
        if (a is Ratio || b is Ratio)
            return Floor(a, b).remainder;
        var (an, _) = AsRational(a);
        var (bn, _) = AsRational(b);
        var iresult = RemainderBig(an, bn);
        // CL mod: result has same sign as divisor
        if (iresult != 0 && (iresult < 0) != (bn < 0))
            iresult += bn;
        return (Number)Bignum.MakeInteger(iresult);
    }

    public static Number Rem(Number a, Number b)
    {
        // A float operand: REM is the second value of TRUNCATE.
        // A fixnum by a bignum: |a| < |b|, so the truncated quotient is 0.
        if (b is Fixnum { Value: 0 }) throw Runtime.QuotientByZero(a, b);
        if (a is Fixnum && b is Bignum rb && OutsideLong(rb.Value)) return a;
        if (IsFloatNum(a) || IsFloatNum(b))
            return FloatRemainder(a, b, true) ?? Truncate(a, b).remainder;
        if (a is Ratio || b is Ratio)
            return Truncate(a, b).remainder;
        var (an, _) = AsRational(a);
        var (bn, _) = AsRational(b);
        return (Number)Bignum.MakeInteger(RemainderBig(an, bn));
    }

    // IEEE 754 double has an 11-bit exponent field with bias 1023, giving a
    // maximum exponent of 1023. We subtract 3 as a safety margin so that
    // the shifted numerator/denominator still fit comfortably within the
    // representable exponent range before casting to double.
    // 1020 = 1023 (max double exponent) - 3 (safety margin)
    private const int DoubleExponentSafeShift = 1020;

    // Convert BigInteger to double with IEEE 754 round-to-nearest-even.
    // C#'s (double)BigInteger is not guaranteed to be correctly rounded for large values.
    private static double BigIntToDouble(BigInteger value)
    {
        if (value.IsZero) return 0.0;
        bool negative = value.Sign < 0;
        BigInteger abs = negative ? BigInteger.Negate(value) : value;
        int bitLength = (int)abs.GetBitLength();
        double result;
        if (bitLength <= 64)
        {
            // The hardware conversion of a 64-bit unsigned integer rounds to nearest even.
            result = (double)(ulong)abs;
        }
        else
        {
            // The top 64 bits give the 53-bit mantissa, the round bit and 10 more bits; the
            // bits below those 64 matter only when the round bit is set and the 10 are all zero
            // (a possible tie), and are looked at only then.
            int low = bitLength - 64;
            ulong top = (ulong)(abs >> low);
            ulong mantissa = top >> 11;
            bool roundBit = (top & 0x400UL) != 0;
            bool sticky = (top & 0x3FFUL) != 0;
            if (roundBit && !sticky)
                sticky = (abs & ((BigInteger.One << low) - BigInteger.One)) != BigInteger.Zero;
            int shift = low + 11;
            if (roundBit && (sticky || (mantissa & 1UL) != 0))
            {
                mantissa++;
                if (mantissa == (1UL << 53)) { mantissa >>= 1; shift++; }
            }
            result = Compat.ScaleB((double)mantissa, shift);
        }
        return negative ? -result : result;
    }

    /// <summary>A ratio as a single-float. Below 2^-125 the result is a multiple of 2^-149
    /// with fewer than 24 bits, and rounding through a double first would round twice.</summary>
    internal static float RatioToSingle(Ratio r)
    {
        var num = BigInteger.Abs(r.Numerator);
        var den = BigInteger.Abs(r.Denominator);
        if (!num.IsZero && (int)num.GetBitLength() - (int)den.GetBitLength() <= -126)
        {
            var sq = BigInteger.DivRem(num << 149, den, out var srem);
            int cmp = (srem << 1).CompareTo(den);
            if (cmp > 0 || (cmp == 0 && !sq.IsEven)) sq++;
            float sres = (float)Compat.ScaleB((double)(ulong)sq, -149);
            return (r.Numerator.Sign < 0) ^ (r.Denominator.Sign < 0) ? -sres : sres;
        }
        return (float)RatioToDouble(r);
    }

    // Convert BigInteger ratio to double with IEEE 754 round-to-nearest-even.
    // Uses shift-and-divide so subnormals (exponent < -1022) are produced
    // correctly. Naive (double)num / (double)den underflows to 0 whenever
    // num or den overflow double range even if the ratio itself is representable.
    internal static double RatioToDouble(Ratio r)
    {
        var num = r.Numerator;
        var den = r.Denominator;
        if (num.IsZero) return 0.0;
        // Both exact as doubles: one IEEE division rounds the quotient correctly.
        // Bit lengths rather than comparisons with 2^53: a comparison against a long builds a
        // BigInteger for the bound each time, and this is the conversion every mixed
        // ratio / float operation pays.
        if (num.GetBitLength() <= 53 && den.GetBitLength() <= 53)
            return (double)(long)num / (double)(long)den;
        bool negative = (num.Sign < 0) ^ (den.Sign < 0);
        num = BigInteger.Abs(num);
        den = BigInteger.Abs(den);

        int numBits = (int)num.GetBitLength();
        int denBits = (int)den.GetBitLength();

        // A result below 2^-1021 is a multiple of 2^-1074 with fewer than 53 bits: round the
        // quotient to that grid in one step. Rounding to 53 bits first and then scaling
        // down rounds twice, and a value just under a tie came out as the tie.
        if (numBits - denBits <= -1022)
        {
            var sq = BigInteger.DivRem(num << 1074, den, out var srem);
            var twice = srem << 1;
            int cmp = twice.CompareTo(den);
            if (cmp > 0 || (cmp == 0 && !sq.IsEven)) sq++;
            double sres = Compat.ScaleB((double)(ulong)sq, -1074);
            return negative ? -sres : sres;
        }

        // Choose shift so that (num << shift) / den yields a quotient of ~54
        // bits (53 mantissa + 1 guard). For shift < 0 we shift num down and
        // record the dropped low bits for stickiness.
        int shift = 54 - numBits + denBits;
        BigInteger scaledNum;
        BigInteger droppedBits = BigInteger.Zero;
        if (shift >= 0)
        {
            scaledNum = num << shift;
        }
        else
        {
            int ds = -shift;
            droppedBits = num & ((BigInteger.One << ds) - BigInteger.One);
            scaledNum = num >> ds;
        }

        var q = BigInteger.DivRem(scaledNum, den, out var rem);

        // Normalize so q has exactly 54 bits (handles +/-1 bit from estimate)
        int qBits = (int)q.GetBitLength();
        while (qBits < 54)
        {
            q <<= 1;
            rem <<= 1;
            if (rem >= den) { rem -= den; q |= BigInteger.One; }
            shift++;
            qBits++;
        }
        while (qBits > 54)
        {
            if (!q.IsEven) droppedBits = BigInteger.One; // record stickiness
            q >>= 1;
            shift--;
            qBits--;
        }

        // Extract guard bit; sticky is any dropped low bits or nonzero remainder.
        bool guard = !q.IsEven;
        q >>= 1;
        shift--;
        bool sticky = !rem.IsZero || !droppedBits.IsZero;

        // Round to nearest, ties to even.
        if (guard && (sticky || !q.IsEven))
        {
            q++;
            if ((int)q.GetBitLength() > 53)
            {
                // Rounding carried into a 54th bit. Halving q (q >>= 1) must be
                // compensated by shift-- (the result is q * 2^-shift, so a smaller q
                // needs a smaller shift to hold the value): same convention as the
                // guard-bit extraction above. shift++ here turned (2^N-1)/2^N into 0.25.
                q >>= 1;
                shift--;
            }
        }

        if (q.IsZero) return negative ? -0.0 : 0.0;

        // Value is q * 2^-shift. Math.ScaleB handles subnormal range.
        double result = Compat.ScaleB((double)(ulong)q, -shift);
        if (double.IsInfinity(result))
            return negative ? double.NegativeInfinity : double.PositiveInfinity;
        return negative ? -result : result;
    }

    private static double AsDouble(Number n) => n switch
    {
        Fixnum f => (double)f.Value,
        Bignum b => BigIntToDouble(b.Value),
        SingleFloat sf => sf.Value,
        DoubleFloat df => df.Value,
        Ratio r => RatioToDouble(r),
        _ => throw new ArgumentException($"Not a real number: {n}")
    };

    // --- Comparison ---
    public static bool IsNumericEqual(Number a, Number b)
    {
        if (a is Fixnum fa && b is Fixnum fb) return fa.Value == fb.Value;
        // DoubleFloat fast path
        if (a is DoubleFloat da && b is DoubleFloat db) return da.Value == db.Value;
        if (b is Fixnum bf)
        {
            if (a is SingleFloat asf) return FloatEqualsLong(asf.Value, bf.Value);
            if (a is DoubleFloat adf) return FloatEqualsLong(adf.Value, bf.Value);
        }
        if (a is SingleFloat sa && b is SingleFloat sb) return sa.Value == sb.Value;
        return IsNumericEqualSlow(a, b);
    }

    private static bool IsNumericEqualSlow(Number a, Number b)
    {
        if ((a is Ratio || b is Ratio) && SmallRational.TryEqual(a, b, out bool smallEq)) return smallEq;
        if ((a is Bignum && b is Fixnum) || (a is Fixnum && b is Bignum)) return false;
        if (a is LispComplex ca && b is LispComplex cb)
            return IsNumericEqual(ca.Real, cb.Real) && IsNumericEqual(ca.Imaginary, cb.Imaginary);
        if (a is LispComplex || b is LispComplex)
        {
            var ac = AsComplex(a);
            var bc = AsComplex(b);
            return IsNumericEqual(ac.Real, bc.Real) && IsNumericEqual(ac.Imaginary, bc.Imaginary);
        }

        // CL 12.1.4.1: when comparing float with rational, convert float to rational
        bool aFloat = a is SingleFloat || a is DoubleFloat;
        bool bFloat = b is SingleFloat || b is DoubleFloat;
        // A non-finite float (inf/nan) has no rational value; compare as doubles
        // instead of rationalizing (which would throw "cannot be converted").
        if (IsNonFiniteFloat(a, aFloat) || IsNonFiniteFloat(b, bFloat))
        {
            // An infinity is no rational's value, however large the rational is: a bignum past the
            // double range must not be turned into an infinity and found equal to one.
            if (aFloat != bFloat) return false;
            return ToDouble(a) == ToDouble(b);
        }
        // A float against a fixnum: the float equals it only when it is a whole
        // number, and a whole double inside the long range converts exactly, so
        // the comparison needs no rational at all. ZEROP on a float coefficient
        // used to build one (and box it) on every call.
        if (aFloat && b is Fixnum bfx) return FloatEqualsLong(ToDouble(a), bfx.Value);
        if (bFloat && a is Fixnum afx) return FloatEqualsLong(ToDouble(b), afx.Value);
        if (aFloat && !bFloat) {
            // convert a (float) to rational, then compare as rationals
            var ar = FloatToRational(a);
            var (an2, ad2) = AsRational(ar);
            var (bn2, bd2) = AsRational(b);
            return an2 * bd2 == bn2 * ad2;
        }
        if (bFloat && !aFloat) {
            var br = FloatToRational(b);
            var (an2, ad2) = AsRational(a);
            var (bn2, bd2) = AsRational(br);
            return an2 * bd2 == bn2 * ad2;
        }
        if (aFloat && bFloat)
            return ToDouble(a) == ToDouble(b);

        // Two integers compare as themselves. The rational form below multiplies
        // each by the other.s denominator, and an integer.s denominator is 1: a
        // full BigInteger multiply that copies the whole magnitude to produce the
        // number it started with. ZEROP on a bignum coefficient does this.
        if (a is Bignum or Fixnum && b is Bignum or Fixnum)
            return IntValue(a) == IntValue(b);
        var (an, ad) = AsRational(a);
        var (bn, bd) = AsRational(b);
        return an * bd == bn * ad;
    }

    /// <summary>Exact = between a finite double and a long. -2^63 &lt;= d &lt; 2^63 is
    /// the range in which (long)d is exact for a whole d.</summary>
    private static bool FloatEqualsLong(double d, long v)
    {
        if (System.Math.Floor(d) != d) return false;
        if (d < -9.2233720368547758E18 || d >= 9.2233720368547758E18) return false;
        return (long)d == v;
    }

    /// <summary>Sign of I - D for a finite double D, exact: up to 2^53 the long is exact
    /// as a double; beyond that compare in the long range (D truncated, then its fraction).</summary>
    private static int CompareLongToDouble(long i, double d)
    {
        if (i >= -(1L << 53) && i <= (1L << 53))
        {
            double x = i;
            return x < d ? -1 : x > d ? 1 : 0;
        }
        if (d >= 9.2233720368547758E18) return -1;
        if (d < -9.2233720368547758E18) return 1;
        double t = System.Math.Truncate(d);
        long l = (long)t;
        if (i < l) return -1;
        if (i > l) return 1;
        double frac = d - t;
        return frac > 0 ? -1 : frac < 0 ? 1 : 0;
    }

    public static int Compare(Number a, Number b)
    {
        if (a is Fixnum fa && b is Fixnum fb) return fa.Value.CompareTo(fb.Value);
        if ((a is Ratio || b is Ratio) && SmallRational.TryCompare(a, b, out int smallCmp)) return smallCmp;

        // DoubleFloat fast path
        if (a is DoubleFloat da && b is DoubleFloat db)
            return da.Value.CompareTo(db.Value);

        // CL 12.1.4.1: when comparing float with rational, convert float to rational
        bool aFloat = a is SingleFloat || a is DoubleFloat;
        bool bFloat = b is SingleFloat || b is DoubleFloat;
        // A non-finite float (inf/nan) has no rational value; compare as doubles
        // (matching the float/float path) instead of rationalizing (which throws).
        // Two floats compare as doubles whether or not either is finite: the
        // non-finite branch answers with this same expression. Settle it here
        // rather than probing both operands for finiteness first.
        if (aFloat && bFloat)
            return ToDouble(a).CompareTo(ToDouble(b));
        if (IsNonFiniteFloat(a, aFloat) || IsNonFiniteFloat(b, bFloat))
        {
            // An infinity against a rational is above or below it whatever its size: a bignum past the
            // double range must not be turned into an infinity and found equal to one. (NaN never gets
            // here from the ordered comparisons, which test for it first.)
            if (aFloat != bFloat)
            {
                double inf = ToDouble(aFloat ? a : b);
                if (double.IsInfinity(inf)) return (aFloat == (inf > 0)) ? 1 : -1;
            }
            return ToDouble(a).CompareTo(ToDouble(b));
        }
        // A finite float against a fixnum needs no rational: compare in the long range.
        if (aFloat && b is Fixnum cfb) return -CompareLongToDouble(cfb.Value, ToDouble(a));
        if (bFloat && a is Fixnum cfa) return CompareLongToDouble(cfa.Value, ToDouble(b));
        if (aFloat && !bFloat) {
            var ar = FloatToRational(a);
            var (an2, ad2) = AsRational(ar);
            var (bn2, bd2) = AsRational(b);
            return (an2 * bd2).CompareTo(bn2 * ad2);
        }
        if (bFloat && !aFloat) {
            var br = FloatToRational(b);
            var (an2, ad2) = AsRational(a);
            var (bn2, bd2) = AsRational(br);
            return (an2 * bd2).CompareTo(bn2 * ad2);
        }
        if (aFloat && bFloat)
            return ToDouble(a).CompareTo(ToDouble(b));

        // See IsNumericEqualSlow: two integers need no cross-multiplication.
        if (a is Bignum or Fixnum && b is Bignum or Fixnum)
            return IntValue(a).CompareTo(IntValue(b));
        var (an, ad) = AsRational(a);
        var (bn, bd) = AsRational(b);
        return (an * bd).CompareTo(bn * ad);
    }

    /// <summary>True if either operand is a NaN float. The ordering predicates
    /// (&lt; &lt;= &gt; &gt;=) must return false when an operand is NaN; IEEE comparisons
    /// with NaN are "unordered", but Compare() returns a total order (CompareTo
    /// ranks NaN below everything), so callers must check this first.</summary>
    public static bool EitherNaN(Number a, Number b)
        => (a is DoubleFloat da && double.IsNaN(da.Value))
        || (a is SingleFloat sa && float.IsNaN(sa.Value))
        || (b is DoubleFloat db && double.IsNaN(db.Value))
        || (b is SingleFloat sb && float.IsNaN(sb.Value));

    /// <summary>True when N is a float operand whose value is infinite or NaN
    /// (so it has no rational representation). ns2.0-safe (no double.IsFinite).</summary>
    private static bool IsNonFiniteFloat(Number n, bool isFloat)
    {
        if (!isFloat) return false;
        double d = ToDouble(n);
        return double.IsInfinity(d) || double.IsNaN(d);
    }

    /// <summary>Convert a float Number to a rational Number via IEEE 754 decomposition.</summary>
    private static Number FloatToRational(Number n)
    {
        double d = ToDouble(n);
        return (Number)Runtime.DoubleToRational(d);
    }

    // --- Helper: convert Number to rational BigInteger pair, handling floats ---
    private static (BigInteger num, BigInteger den) AsRationalAny(Number n)
    {
        if (n is SingleFloat || n is DoubleFloat)
            return AsRational(FloatToRational(n));
        return AsRational(n);
    }

    // --- Floor / Ceiling / Truncate / Round ---

    /// <summary>
    /// The remainder belonging to a quotient, built from the remainder the
    /// division already produced.
    ///
    /// The four operations below all computed it as a - q*b instead, which is a
    /// multiplication by a quotient that can be thousands of digits wide -- more
    /// work than the division that preceded it. DivRem hands back the remainder
    /// for free, and a rounding adjustment of one moves it by exactly one
    /// divisor, so an addition finishes the job.
    ///
    /// REM and DEN are in the frame the caller normalised to (DEN made positive,
    /// FLIPPED recording whether both were negated). ADJUST is how the caller
    /// moved the truncated quotient: -1, 0 or +1. AD and BD are the denominators
    /// of the two operands, so the exact remainder is the integer one scaled by
    /// 1/(AD*BD).
    ///
    /// Exact operands only. A float operand has to give a float remainder, and
    /// this answers in the rationals.
    /// </summary>
    private static Number ExactRemainder(BigInteger rem, BigInteger den, int adjust,
                                         bool flipped, BigInteger ad, BigInteger bd)
    {
        var r = adjust == 0 ? rem : adjust > 0 ? rem - den : rem + den;
        if (flipped) r = -r;
        if (bd.IsOne)
        {
            // r = an - q*ad*bn (+- ad*bn), so gcd(r, ad) = gcd(an, ad) = 1.
            return ad.IsOne ? (Number)Bignum.MakeInteger(r) : (Number)Ratio.MakeReduced(r, ad);
        }
        var scale = ad * bd;
        return scale.IsOne ? (Number)Bignum.MakeInteger(r) : (Number)Ratio.Make(r, scale);
    }

    /// <summary>True when both operands are exact, so ExactRemainder applies.</summary>
    private static bool BothExact(Number a, Number b) =>
        a is Fixnum or Bignum or Ratio && b is Fixnum or Bignum or Ratio;

    private static bool IsFloatNum(Number n) => n is SingleFloat || n is DoubleFloat;

    private enum RoundMode { Floor, Ceiling, Truncate, Round }

    /// <summary>
    /// FLOOR / CEILING / TRUNCATE / ROUND and their F variants when an operand
    /// is a float: divide in floating point, then round the float quotient.
    ///
    /// Both operands are first taken to the result format (double if either is
    /// a double, else single). The quotient is x / f rounded in that format, and
    /// the remainder is x - f * q, also in that format. So (floor 1d0 0.1d0) is
    /// 10 and 0d0: 1d0 / 0.1d0 rounds to exactly 10d0 even though the true ratio
    /// of the two binary values is a hair under 10. The alternative, rounding the
    /// exact rational ratio, gives 9 and 0.09999999999999998d0, and its remainder
    /// then disagrees with what MOD and REM must return (CLHS: MOD is the second
    /// value of FLOOR, REM of TRUNCATE). This is also what SBCL computes.
    ///
    /// FLOATQUOTIENT selects the F variants: the quotient stays a float (so a
    /// negative quotient that rounds to zero is -0.0). Otherwise the quotient is
    /// the exact integer of the rounded float, and -0.0 does not leak into the
    /// remainder. Returns false when the quotient is not finite (a zero divisor,
    /// or overflow): the caller keeps its exact path for those, which reports a
    /// zero divisor or a non-finite operand as it always has.
    /// </summary>
    private static bool FloatRound(Number a, Number b, RoundMode mode, bool floatQuotient,
                                   out (Number quotient, Number remainder) result)
    {
        result = default;
        if (a is DoubleFloat || b is DoubleFloat)
        {
            double x = ToDouble(a), f = ToDouble(b);
            double div = x / f;
            if (double.IsInfinity(div) || double.IsNaN(div)) return false;
            double q = RoundDouble(div, mode);
            if (floatQuotient)
            {
                result = (new DoubleFloat(q), new DoubleFloat(x - q * f));
                return true;
            }
            result = (FloatToInteger(q), new DoubleFloat(x - f * (q + 0.0)));
            return true;
        }
        else
        {
            float x = ToSingleRounded(a), f = ToSingleRounded(b);
            float div = x / f;
            if (float.IsInfinity(div) || float.IsNaN(div)) return false;
            float q = (float)RoundDouble(div, mode);
            if (floatQuotient)
            {
                float prod = q * f;
                result = (new SingleFloat(q), new SingleFloat(x - prod));
                return true;
            }
            float qz = q + 0.0f;
            float p = f * qz;
            result = (FloatToInteger(q), new SingleFloat(x - p));
            return true;
        }
    }

    // The float remainder without the boxed quotient; NIL when FloatRound declines.
    private static Number? FloatRemainder(Number a, Number b, bool truncate)
    {
        if (a is DoubleFloat || b is DoubleFloat)
        {
            double x = ToDouble(a), f = ToDouble(b);
            double div = x / f;
            if (double.IsInfinity(div) || double.IsNaN(div)) return null;
            double q = truncate ? System.Math.Truncate(div) : System.Math.Floor(div);
            return new DoubleFloat(x - f * (q + 0.0));
        }
        float sx = ToSingle(a), sf = ToSingle(b);
        float sdiv = sx / sf;
        if (float.IsInfinity(sdiv) || float.IsNaN(sdiv)) return null;
        float sq = (float)(truncate ? System.Math.Truncate(sdiv) : System.Math.Floor(sdiv));
        return new SingleFloat(sx - sf * (sq + 0.0f));
    }

    // The value is a float already, so rounding it in double is exact, and a
    // single-precision value comes back unchanged when narrowed again.
    private static double RoundDouble(double d, RoundMode mode) => mode switch
    {
        RoundMode.Floor => Math.Floor(d),
        RoundMode.Ceiling => Math.Ceiling(d),
        RoundMode.Truncate => Math.Truncate(d),
        _ => Math.Round(d, MidpointRounding.ToEven),
    };

    // A rational taken to single-float the way FLOAT takes it.
    private static float ToSingleRounded(Number n) => n switch
    {
        SingleFloat sf => sf.Value,
        Fixnum fx => (float)fx.Value,
        _ => (float)ToDouble(n),
    };

    // The exact integer an integral float stands for.
    internal static Number FloatToInteger(double q)
    {
        if (q > -9.2e18 && q < 9.2e18) return Fixnum.Make((long)q);
        return (Number)Bignum.MakeInteger(new BigInteger(q));
    }

    /// <summary>FLOOR (MODE 0), TRUNCATE (1) or CEILING (2) of two integers (fixnum or bignum, the
    /// divisor not zero) with one BigInteger division, where the general rational path multiplies
    /// both operands by their denominators and builds the remainder from them afterwards.</summary>
    private static (Number quotient, Number remainder) IntegerDivide(Number a, Number b, int mode)
    {
        var av = IntValue(a);
        var bv = IntValue(b);
        if (bv.IsZero) throw Runtime.QuotientByZero(a, b);
        var q = BigInteger.DivRem(av, bv, out var r);
        if (r.Sign != 0 && mode != 1)
        {
            // The remainder takes the dividend's sign; FLOOR rounds a negative quotient down and
            // CEILING a positive one up, which is when the remainder and the divisor differ in sign
            // (FLOOR) or agree (CEILING).
            bool opposite = (r.Sign < 0) != (bv.Sign < 0);
            if (mode == 0 && opposite) { q -= BigInteger.One; r += bv; }
            else if (mode == 2 && !opposite) { q += BigInteger.One; r -= bv; }
        }
        return (Bignum.MakeInteger(q), Bignum.MakeInteger(r));
    }

    public static (Number quotient, Number remainder) Floor(Number a, Number b)
    {
        // Fast path: both Fixnum: avoid BigInteger conversion
        if (a is Fixnum fa && b is Fixnum fb)
        {
            long av = fa.Value, bv = fb.Value;
            if (bv == 0) throw Runtime.QuotientByZero(av);
            // A divisor of -1 divides exactly; negate instead, since
            // most-negative-fixnum / -1 overflows the int64 division.
            if (bv == -1) return (Negate(fa), Fixnum.Make(0));
            long q = Math.DivRem(av, bv, out long r);
            // Floor: round toward negative infinity: adjust if remainder has different sign from divisor
            if (r != 0 && ((r ^ bv) < 0)) { q--; r += bv; }
            return (Fixnum.Make(q), Fixnum.Make(r));
        }
        if ((a is Fixnum || a is Bignum) && (b is Fixnum || b is Bignum)) return IntegerDivide(a, b, 0);
        if (a is Ratio { IsSmall: true } fr1 && b is Fixnum { Value: 1 }) return SmallRational.RoundByOne(fr1, 0);
        if ((a is Ratio || b is Ratio) && SmallRational.TryDivide(a, b, 0, true, out var sq0, out var sr0)) return (sq0, sr0);
        if (b is Fixnum { Value: 0 }) throw Runtime.QuotientByZero(a, b);
        if ((IsFloatNum(a) || IsFloatNum(b)) && FloatRound(a, b, RoundMode.Floor, false, out var fr))
            return fr;
        var (an, ad) = AsRationalAny(a);
        var (bn, bd) = AsRationalAny(b);
        // a/b as rational = (an * bd) / (ad * bn)
        var num = an * bd;
        var den = ad * bn;
        // Ensure denominator is positive for consistent sign handling
        bool flipped = den < 0;
        if (flipped) { num = -num; den = -den; }
        var q2 = BigInteger.DivRem(num, den, out var rem);
        // Floor: if remainder < 0, subtract 1 (round toward negative infinity)
        int adjust = rem < 0 ? -1 : 0;
        q2 += adjust;
        var qn = (Number)Bignum.MakeInteger(q2);
        if (BothExact(a, b)) return (qn, ExactRemainder(rem, den, adjust, flipped, ad, bd));
        var remainder = Subtract(a, Multiply(qn, b));
        return (qn, remainder);
    }

    public static (Number quotient, Number remainder) Truncate(Number a, Number b)
    {
        // Fast path: both Fixnum
        if (a is Fixnum fa && b is Fixnum fb)
        {
            long av = fa.Value, bv = fb.Value;
            if (bv == 0) throw Runtime.QuotientByZero(av);
            // A divisor of -1 divides exactly; negate instead, since
            // most-negative-fixnum / -1 overflows the int64 division.
            if (bv == -1) return (Negate(fa), Fixnum.Make(0));
            long q = Math.DivRem(av, bv, out long r);
            return (Fixnum.Make(q), Fixnum.Make(r));
        }
        if ((a is Fixnum || a is Bignum) && (b is Fixnum || b is Bignum)) return IntegerDivide(a, b, 1);
        if (a is Ratio { IsSmall: true } tr1 && b is Fixnum { Value: 1 }) return SmallRational.RoundByOne(tr1, 1);
        if ((a is Ratio || b is Ratio) && SmallRational.TryDivide(a, b, 1, true, out var sq1, out var sr1)) return (sq1, sr1);
        if (b is Fixnum { Value: 0 }) throw Runtime.QuotientByZero(a, b);
        if ((IsFloatNum(a) || IsFloatNum(b)) && FloatRound(a, b, RoundMode.Truncate, false, out var fr))
            return fr;
        var (an, ad) = AsRationalAny(a);
        var (bn, bd) = AsRationalAny(b);
        var num = an * bd;
        var den = ad * bn;
        bool flipped = den < 0;
        if (flipped) { num = -num; den = -den; }
        // Truncate: DivRem truncates toward zero by default, so its remainder is
        // already the answer -- no adjustment.
        var q2 = BigInteger.DivRem(num, den, out var rem);
        var qn = (Number)Bignum.MakeInteger(q2);
        if (BothExact(a, b)) return (qn, ExactRemainder(rem, den, 0, flipped, ad, bd));
        var remainder = Subtract(a, Multiply(qn, b));
        return (qn, remainder);
    }

    public static (Number quotient, Number remainder) Ceiling(Number a, Number b)
    {
        // Fast path: both Fixnum
        if (a is Fixnum fa && b is Fixnum fb)
        {
            long av = fa.Value, bv = fb.Value;
            if (bv == 0) throw Runtime.QuotientByZero(av);
            // A divisor of -1 divides exactly; negate instead, since
            // most-negative-fixnum / -1 overflows the int64 division.
            if (bv == -1) return (Negate(fa), Fixnum.Make(0));
            long q = Math.DivRem(av, bv, out long r);
            // Ceiling: round toward positive infinity: adjust if remainder has same sign as divisor
            if (r != 0 && ((r ^ bv) >= 0)) { q++; r -= bv; }
            return (Fixnum.Make(q), Fixnum.Make(r));
        }
        if ((a is Fixnum || a is Bignum) && (b is Fixnum || b is Bignum)) return IntegerDivide(a, b, 2);
        if ((a is Ratio || b is Ratio) && SmallRational.TryDivide(a, b, 2, true, out var sq2, out var sr2)) return (sq2, sr2);
        if (b is Fixnum { Value: 0 }) throw Runtime.QuotientByZero(a, b);
        if ((IsFloatNum(a) || IsFloatNum(b)) && FloatRound(a, b, RoundMode.Ceiling, false, out var fr))
            return fr;
        var (an, ad) = AsRationalAny(a);
        var (bn, bd) = AsRationalAny(b);
        var num = an * bd;
        var den = ad * bn;
        bool flipped = den < 0;
        if (flipped) { num = -num; den = -den; }
        var q2 = BigInteger.DivRem(num, den, out var rem);
        // Ceiling: if remainder > 0, add 1 (round toward positive infinity)
        int adjust = rem > 0 ? 1 : 0;
        q2 += adjust;
        var qn = (Number)Bignum.MakeInteger(q2);
        if (BothExact(a, b)) return (qn, ExactRemainder(rem, den, adjust, flipped, ad, bd));
        var remainder = Subtract(a, Multiply(qn, b));
        return (qn, remainder);
    }

    public static (Number quotient, Number remainder) Round(Number a, Number b)
    {
        if ((a is Ratio || b is Ratio) && SmallRational.TryDivide(a, b, 3, true, out var sq3, out var sr3)) return (sq3, sr3);
        if (b is Fixnum { Value: 0 }) throw Runtime.QuotientByZero(a, b);
        if ((IsFloatNum(a) || IsFloatNum(b)) && FloatRound(a, b, RoundMode.Round, false, out var fr))
            return fr;
        var (an, ad) = AsRationalAny(a);
        var (bn, bd) = AsRationalAny(b);
        var num = an * bd;
        var den = ad * bn;
        bool flipped = den < 0;
        if (flipped) { num = -num; den = -den; }
        var q = BigInteger.DivRem(num, den, out var rem);
        // Round to nearest, ties to even
        var absRem2 = BigInteger.Abs(rem) * 2;
        var absDen = BigInteger.Abs(den);
        int adjust = 0;
        if (absRem2 > absDen)
        {
            // Round away from zero
            adjust = rem < 0 ? -1 : 1;
        }
        else if (absRem2 == absDen)
        {
            // Tie: round to even
            if (!q.IsEven)
                adjust = rem < 0 ? -1 : 1;
        }
        q += adjust;
        var qn = (Number)Bignum.MakeInteger(q);
        if (BothExact(a, b)) return (qn, ExactRemainder(rem, den, adjust, flipped, ad, bd));
        var remainder = Subtract(a, Multiply(qn, b));
        return (qn, remainder);
    }

    // --- Helper: convert integer quotient to float matching argument types ---
    private static bool IsNegativeRational(Number n) => n switch
    {
        Fixnum f => f.Value < 0,
        Bignum bn => bn.Value.Sign < 0,
        Ratio r => r.Numerator.Sign < 0,
        _ => false
    };

    private static Number QuotientToFloat(Number quotient, Number a, Number b)
    {
        double qd = ToDouble(quotient);
        // A zero quotient keeps the sign of the exact one: (ftruncate -1 100) is -0.0.
        if (qd == 0.0 && IsNegativeRational(a) != IsNegativeRational(b)) qd = -0.0;
        // If either argument is double-float, result is double-float
        if (a is DoubleFloat || b is DoubleFloat)
            return new DoubleFloat(qd);
        // If either argument is single-float, result is single-float
        if (a is SingleFloat || b is SingleFloat)
            return new SingleFloat((float)qd);
        // Both rational -> single-float
        return new SingleFloat((float)qd);
    }

    // --- FFloor / FCeiling / FTruncate / FRound ---
    // A non-finite float (inf/nan) can't be rounded to a rational. All four
    // float-result roundings just return the (float) value itself, SBCL returns
    // the infinity/NaN as the quotient, instead of going through Floor/Truncate
    // which would rationalize and throw. (Integer-result floor/truncate still
    // error on infinity, matching SBCL; only the f* float-result forms differ.)
    private static bool TryFNonFinite(Number a, Number b, out (Number quotient, Number remainder) result)
    {
        if (IsNonFiniteFloat(a, a is SingleFloat || a is DoubleFloat) ||
            IsNonFiniteFloat(b, b is SingleFloat || b is DoubleFloat))
        {
            double q = ToDouble(a) / ToDouble(b);                 // inf/1 = inf, inf/inf = NaN
            double rem = ToDouble(a) - q * ToDouble(b);           // inf - inf = NaN
            bool dbl = a is DoubleFloat || b is DoubleFloat;
            Number quot = dbl ? new DoubleFloat(q) : (Number)new SingleFloat((float)q);
            Number remN = dbl ? new DoubleFloat(rem) : (Number)new SingleFloat((float)rem);
            result = (quot, remN);
            return true;
        }
        result = default;
        return false;
    }

    public static (Number quotient, Number remainder) FFloor(Number a, Number b)
    {
        if (TryFNonFinite(a, b, out var nf)) return nf;
        if ((IsFloatNum(a) || IsFloatNum(b)) && FloatRound(a, b, RoundMode.Floor, true, out var fr))
            return fr;
        var (q, r) = Floor(a, b);
        return (QuotientToFloat(q, a, b), r);
    }

    public static (Number quotient, Number remainder) FTruncate(Number a, Number b)
    {
        if (TryFNonFinite(a, b, out var nf)) return nf;
        if ((IsFloatNum(a) || IsFloatNum(b)) && FloatRound(a, b, RoundMode.Truncate, true, out var fr))
            return fr;
        var (q, r) = Truncate(a, b);
        return (QuotientToFloat(q, a, b), r);
    }

    public static (Number quotient, Number remainder) FCeiling(Number a, Number b)
    {
        if (TryFNonFinite(a, b, out var nf)) return nf;
        if ((IsFloatNum(a) || IsFloatNum(b)) && FloatRound(a, b, RoundMode.Ceiling, true, out var fr))
            return fr;
        var (q, r) = Ceiling(a, b);
        return (QuotientToFloat(q, a, b), r);
    }

    public static (Number quotient, Number remainder) FRound(Number a, Number b)
    {
        if (TryFNonFinite(a, b, out var nf)) return nf;
        if ((IsFloatNum(a) || IsFloatNum(b)) && FloatRound(a, b, RoundMode.Round, true, out var fr))
            return fr;
        var (q, r) = Round(a, b);
        return (QuotientToFloat(q, a, b), r);
    }

    // --- GCD / LCM ---
    private static void RequireIntegerArg(string fn, Number n)
    {
        if (n is not Fixnum && n is not Bignum)
            throw new LispErrorException(new LispTypeError($"{fn}: argument is not an integer", n, Startup.Sym("INTEGER")));
    }

    public static Number Gcd(Number a, Number b)
    {
        RequireIntegerArg("GCD", a); RequireIntegerArg("GCD", b);
        var (an, _) = AsRational(a);
        var (bn, _) = AsRational(b);
        return (Number)Bignum.MakeInteger(BigInteger.GreatestCommonDivisor(an, bn));
    }

    public static Number Lcm(Number a, Number b)
    {
        RequireIntegerArg("LCM", a); RequireIntegerArg("LCM", b);
        var (an, _) = AsRational(a);
        var (bn, _) = AsRational(b);
        if (an == BigInteger.Zero || bn == BigInteger.Zero) return Fixnum.Make(0);
        var g = BigInteger.GreatestCommonDivisor(BigInteger.Abs(an), BigInteger.Abs(bn));
        return (Number)Bignum.MakeInteger(BigInteger.Abs(an / g * bn));
    }

    // --- Type conversion helpers ---
    public static float ToSingle(Number n) => n switch
    {
        SingleFloat sf => sf.Value,
        Fixnum f => (float)f.Value,
        Bignum b => (float)b.Value,
        // Through the double quotient, as FLOAT does (ToSingleRounded): taking
        // numerator and denominator to single-float separately overflows both to
        // infinity once they pass 3.4e38, and infinity / infinity is NaN.
        Ratio r => RatioToSingle(r),
        DoubleFloat df => (float)df.Value,
        LispDecimal d => (float)d.Value,
        _ => throw new LispErrorException(new LispTypeError("not a real number: " + Runtime.FormatObject(n, true), n, Startup.Sym("REAL")))
    };

    // An integer or ratio too large for the float format is an error, not an infinity: there is no
    // float for it (an infinity operand that is already a float passes through).
    internal static float ToSingleChecked(Number n, string op)
    {
        float r = ToSingle(n);
        if (float.IsInfinity(r) && (n is Bignum || n is Ratio)) throw Runtime.FloatingPointOverflow(op, n);
        return r;
    }

    internal static double ToDoubleChecked(Number n, string op)
    {
        double r = ToDouble(n);
        if (double.IsInfinity(r) && (n is Bignum || n is Ratio)) throw Runtime.FloatingPointOverflow(op, n);
        return r;
    }

    // The argument of a transcendental function as a double: a rational is first taken to
    // single-float (CLHS 12.1.4.1), so its result is the one of the single-float it stands for,
    // and a rational too large for a single-float signals FLOATING-POINT-OVERFLOW.
    internal static double ToDoubleArg(Number n, string op)
        => n is Fixnum or Bignum or Ratio ? (double)ToSingleChecked(n, op) : ToDouble(n);

    public static double ToDouble(Number n) => n switch
    {
        Fixnum f => f.Value,
        Bignum b => BigIntToDouble(b.Value),
        Ratio r => RatioToDouble(r),
        SingleFloat sf => sf.Value,
        DoubleFloat df => df.Value,
        LispDecimal d => (double)d.Value,
        _ => throw new LispErrorException(new LispTypeError("not a real number: " + Runtime.FormatObject(n, true), n, Startup.Sym("REAL")))
    };

    /// <summary>The exact integer value of a FIXNUM or BIGNUM. Used by the
    /// integer fast paths in Add/Subtract/Multiply, which exist so an operation on
    /// integers does not build a rational and reduce it.</summary>
    private static BigInteger IntValue(LispObject n) =>
        n is Fixnum f ? f.Value : ((Bignum)n).Value;

    // --- Exact rational arithmetic (Knuth 4.5.1) ---
    //
    // The naive way to add or multiply two fractions is to combine them and then
    // reduce the result by a GCD. That GCD runs on the products, which are about
    // twice as long as the operands, and it is the dominant cost. Taking the
    // common factors out FIRST -- from the denominators for a sum, crosswise for
    // a product -- means every GCD runs on operand-sized numbers, and in the
    // common case where they share no factor it means no reduction at all.
    //
    // Both operands must be reduced fractions with positive denominators, which
    // is what AsRational gives for a Fixnum, a Bignum or a Ratio (a Ratio is
    // reduced by construction). A LispDecimal is not covered.

    /// <summary>GCD with the cases that need no division taken first. GCD of a
    /// thousand-digit number with 1 still divides it, for an answer that was
    /// known by inspection.</summary>
    private static BigInteger GcdFast(BigInteger x, BigInteger y)
    {
        if (x.IsOne || y.IsOne) return BigInteger.One;
        if (x.IsZero) return y;
        if (y.IsZero) return x;
        // Common powers of two come out by shifts: a denominator built from
        // (expt 16 i) is mostly a power of two, and the odd parts left are small.
#if !NETSTANDARD2_0
        if (x.GetBitLength() > 128 && y.GetBitLength() > 128)
        {
            int tx = (int)BigInteger.TrailingZeroCount(x), ty = (int)BigInteger.TrailingZeroCount(y);
            if ((tx | ty) != 0)
                return BigInteger.GreatestCommonDivisor(x >> tx, y >> ty) << Math.Min(tx, ty);
        }
#endif
        return BigInteger.GreatestCommonDivisor(x, y);
    }

    /// <summary>AN/AD + BN/BD (or minus, when SUBTRACT), already in lowest terms.</summary>
    private static Number RationalAddSub(BigInteger an, BigInteger ad,
                                         BigInteger bn, BigInteger bd, bool subtract)
    {
        if (subtract) bn = -bn;
        // An integer operand: its multiple of the other denominator keeps that
        // denominator coprime to the numerator.
        if (bd.IsOne) return Ratio.MakeReduced(an + bn * ad, ad);
        if (ad.IsOne) return Ratio.MakeReduced(an * bd + bn, bd);
        var g1 = GcdFast(ad, bd);
        // Denominators with no common factor: the sum over their product is
        // already in lowest terms. This is every integer-plus-fraction, and most
        // fraction pairs.
        if (g1.IsOne) return Ratio.MakeReduced(an * bd + bn * ad, ad * bd);
        var ad1 = ad / g1;
        var t = an * (bd / g1) + bn * ad1;
        var g2 = GcdFast(BigInteger.Abs(t), g1);
        return Ratio.MakeReduced(t / g2, ad1 * (bd / g2));
    }

    /// <summary>(AN/AD) * (BN/BD), already in lowest terms.</summary>
    private static Number RationalMultiply(BigInteger an, BigInteger ad,
                                           BigInteger bn, BigInteger bd)
    {
        // Cancel each numerator against the OTHER denominator: that is where a
        // common factor can be, and the numbers are still operand-sized here.
        // Dividing by a factor of 1 is skipped -- BigInteger divides even by one,
        // and for coprime operands that would be four such divisions.
        var g1 = GcdFast(BigInteger.Abs(an), bd);
        var g2 = GcdFast(BigInteger.Abs(bn), ad);
        var num = MulSkipOne(g1.IsOne ? an : an / g1, g2.IsOne ? bn : bn / g2);
        var den = MulSkipOne(g2.IsOne ? ad : ad / g2, g1.IsOne ? bd : bd / g1);
        return Ratio.MakeReduced(num, den);
    }

    private static BigInteger MulSkipOne(BigInteger x, BigInteger y) =>
        x.IsOne ? y : y.IsOne ? x : x * y;

    /// <summary>1/R: the reduced fraction turned over, the sign moved to the numerator.</summary>
    internal static Number RatioReciprocal(Ratio r) =>
        // Parts held as longs go over as longs: reading Numerator / Denominator would build a BigInteger each time.
        // This overload takes a negative denominator and long.MinValue.
        r.IsSmall ? Ratio.MakeReduced(r.DenL, r.NumL)
        : r.Numerator.Sign < 0
            ? Ratio.MakeReduced(-r.Denominator, -r.Numerator)
            : Ratio.MakeReduced(r.Denominator, r.Numerator);

    private static (BigInteger num, BigInteger den) AsRational(Number n) => n switch
    {
        Fixnum f => (f.Value, BigInteger.One),
        Bignum b => (b.Value, BigInteger.One),
        Ratio r => (r.Numerator, r.Denominator),
        // A decimal contributes its exact rational value; standard exact arithmetic then
        // yields a standard rational/integer (never a decimal: conservative extension).
        LispDecimal d => d.AsRatio(),
        // A complex reaching here means a real-only operation (FLOOR / CEILING /
        // TRUNCATE / ROUND ...) was handed one: a wrong argument, not a broken
        // program. A raw ArgumentException here surfaced as PROGRAM-ERROR with no
        // datum to inspect.
        _ => throw new LispErrorException(new LispTypeError(
                 $"not a rational number: {n}", n,
                 Startup.Sym(n is LispComplex ? "REAL" : "RATIONAL")))
    };

    // A complex whose parts are both DoubleFloat, or a real DoubleFloat (whose
    // imaginary part is an exact zero that every path below would turn into 0.0
    // anyway). Reading the parts as raw doubles lets the complex operations run
    // the same formula on the same values without boxing each intermediate.
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    private static bool TryDoubleParts(Number n, out double re, out double im)
    {
        // Reading the fields, not the Real/Imaginary properties: those box.
        if (n is DoubleComplex dc) { re = dc.RealValue; im = dc.ImagValue; return true; }
        if (n is DoubleFloat d) { re = d.Value; im = 0.0; return true; }
        re = im = 0.0; return false;
    }

    private static LispComplex AsComplex(Number n) => n switch
    {
        LispComplex c => c,
        _ => LispComplex.Of(n, Fixnum.Make(0))
    };

    private static Number MakeComplex(Number real, Number imag)
    {
        // Float contagion (CLHS 12.1.4.4) governs the pair, not just the part an
        // operation happened to touch. Adding a double to #C(1 2) runs the real
        // parts through ADD and carries the imaginary part across untouched, so
        // without this the answer was #C(4.5d0 2) -- a complex with one float
        // part and one rational part, which no CL value may be.
        if (real is DoubleFloat && imag is not DoubleFloat)
            imag = new DoubleFloat(ToDoubleChecked(imag, "COMPLEX"));
        else if (imag is DoubleFloat && real is not DoubleFloat)
            real = new DoubleFloat(ToDoubleChecked(real, "COMPLEX"));
        else if (real is SingleFloat && imag is not SingleFloat)
            imag = new SingleFloat(ToSingleChecked(imag, "COMPLEX"));
        else if (imag is SingleFloat && real is not SingleFloat)
            real = new SingleFloat(ToSingleChecked(real, "COMPLEX"));
        // After the widening, not before: a zero imaginary part collapses to the
        // real number only while it is still exact. Once contagion has made it
        // 0.0 the value stays complex, which is what CLHS 12.1.5.3 requires.
        if (imag is Fixnum fi && fi.Value == 0) return real;
        return LispComplex.Of(real, imag);
    }

    public static LispObject MakeComplexPublic(Number real, Number imag)
    {
        // Per CL spec: if imagpart is 0 and realpart is rational, return rational
        if (imag is Fixnum fi && fi.Value == 0 && real is not SingleFloat && real is not DoubleFloat)
            return real;
        // Float contagion: if either part is DoubleFloat, widen the other to DoubleFloat
        if (real is DoubleFloat && imag is not DoubleFloat)
            imag = new DoubleFloat(ToDoubleChecked(imag, "COMPLEX"));
        else if (imag is DoubleFloat && real is not DoubleFloat)
            real = new DoubleFloat(ToDoubleChecked(real, "COMPLEX"));
        // If either part is SingleFloat, coerce the other to SingleFloat (if not already float)
        else if (real is SingleFloat && imag is not SingleFloat)
            imag = new SingleFloat(ToSingleChecked(imag, "COMPLEX"));
        else if (imag is SingleFloat && real is not SingleFloat)
            real = new SingleFloat(ToSingleChecked(real, "COMPLEX"));
        // Per CL spec: if imagpart is 0.0 for floats, still return complex (already float)
        return LispComplex.Of(real, imag);
    }

    /// <summary>CLHS asin(z) = -i log(iz + sqrt(1-z)*sqrt(1+z)). Used to promote a
    /// real |x|>1 to the CL-correct complex branch (.NET Complex.Asin picks the other
    /// side of the real cut).</summary>
    // Past this magnitude z*z overflows a double; the logarithmic form below does not.
    private const double LargeComplexMagnitude = 1e150;

    private static bool IsLargeComplex(System.Numerics.Complex z)
        => System.Math.Abs(z.Real) > LargeComplexMagnitude || System.Math.Abs(z.Imaginary) > LargeComplexMagnitude;

    private const double ComplexLogSqrtHalf = 0.7071067811865476;
    private const double ComplexLogLn2 = 0.6931471805599453;
    private const double MinNormalDouble = 2.2250738585072014e-308;

    private static int FloorLog2(double m)
    {
        long bits = BitConverter.DoubleToInt64Bits(m) & 0x7FFFFFFFFFFFFFFF;
        int exponent = (int)(bits >> 52);
        if (exponent != 0) return exponent - 1023;
        long mantissa = bits & 0xFFFFFFFFFFFFFL;
        int bit = 51;
        while ((mantissa & (1L << bit)) == 0) bit--;
        return bit - 1074;
    }

    /// <summary>Scaled x*x+y*y and its binary scale, as Kahan's complex log needs it.</summary>
    private static void Cssqs(double x, double y, out double rho, out int k)
    {
        double r = x * x + y * y;
        bool overflow = double.IsInfinity(r);
        if (overflow && (double.IsInfinity(x) || double.IsInfinity(y)))
        {
            rho = double.PositiveInfinity;
            k = 0;
            return;
        }
        bool underflow = !overflow && r < MinNormalDouble && (x != 0.0 || y != 0.0);
        if (overflow || underflow)
        {
            int e = FloorLog2(System.Math.Max(System.Math.Abs(x), System.Math.Abs(y)));
            double sx = Compat.ScaleB(x, -e), sy = Compat.ScaleB(y, -e);
            rho = sx * sx + sy * sy;
            k = e;
            return;
        }
        rho = r;
        k = 0;
    }

    /// <summary>Kahan's complex log: log rho/2 for a scaled rho, log1p near the unit circle.</summary>
    public static System.Numerics.Complex ComplexLog(System.Numerics.Complex z)
    {
        double x = z.Real, y = z.Imaginary;
        Cssqs(x, y, out double rho, out int k);
        double beta = System.Math.Max(System.Math.Abs(x), System.Math.Abs(y));
        double theta = System.Math.Min(System.Math.Abs(x), System.Math.Abs(y));
        double re = k == 0 && ComplexLogSqrtHalf < beta && (beta <= 1.2 || rho < 3.0)
            ? Compat.Log1p((beta - 1.0) * (beta + 1.0) + theta * theta) / 2.0
            : System.Math.Log(rho) / 2.0 + k * ComplexLogLn2;
        return new System.Numerics.Complex(re, System.Math.Atan2(y, x));
    }

    /// <summary>Kahan's asin(w): Re = atan2(Re w, Re(sqrt(1-w) sqrt(1+w))), Im = asinh(Im(conj(sqrt(1-w)) sqrt(1+w))).
    /// Exact for a tiny w and free of overflow for a huge one (the log forms lost every digit to
    /// cancellation, or overflowed). System.Numerics.Complex drops the sign of a zero, so the lower
    /// side of the cut (an imaginary part of -0.0) goes through the conjugate.</summary>
    public static System.Numerics.Complex AsinComplex(System.Numerics.Complex w)
    {
        // CLHS puts asin's cuts on the real axis beyond +-1 and ties them to a quadrant (IV above +1,
        // II below -1), not to the sign of a zero: -0.0 reads as +0.0.
        if (w.Imaginary == 0.0) w = new System.Numerics.Complex(w.Real, 0.0);
        var one = System.Numerics.Complex.One;
        var s1 = System.Numerics.Complex.Sqrt(one - w);
        var s2 = System.Numerics.Complex.Sqrt(one + w);
        double re = System.Math.Atan2(w.Real, s1.Real * s2.Real - s1.Imaginary * s2.Imaginary);
        double im = Compat.Asinh(s1.Real * s2.Imaginary - s1.Imaginary * s2.Real);
        return new System.Numerics.Complex(re, im);
    }

    /// <summary>CLHS acos(w), in Kahan's form: Re = 2 atan2(Re sqrt(1-w), Re sqrt(1+w)),
    /// Im = asinh(Im(conj(sqrt(1+w)) sqrt(1-w))).</summary>
    public static System.Numerics.Complex AcosComplex(System.Numerics.Complex w)
    {
        if (w.Imaginary == 0.0) w = new System.Numerics.Complex(w.Real, 0.0);
        var one = System.Numerics.Complex.One;
        var s1 = System.Numerics.Complex.Sqrt(one - w);
        var s2 = System.Numerics.Complex.Sqrt(one + w);
        double re = 2.0 * System.Math.Atan2(s1.Real, s2.Real);
        double im = Compat.Asinh(s2.Real * s1.Imaginary - s2.Imaginary * s1.Real);
        return new System.Numerics.Complex(re, im);
    }

    /// <summary>asinh(z) = -i asin(iz) = (Im asin(iz), -Re asin(iz)); the cuts lie on the imaginary
    /// axis, where the lower one is continuous with the third quadrant and the upper one with the
    /// first (CLHS), whichever sign the zero real part has: iz then has a +0.0 imaginary part.</summary>
    public static System.Numerics.Complex AsinhComplex(System.Numerics.Complex z)
    {
        double x = z.Real;
        // On the imaginary axis the sign of a zero real part does not pick the side of the cut.
        if (x == 0.0) x = 0.0;
        var a = AsinComplex(new System.Numerics.Complex(-z.Imaginary, x));
        // The real part of a point on the axis is +0.0 (as SBCL answers), not the zero the cut's side left.
        return new System.Numerics.Complex(a.Imaginary == 0.0 ? 0.0 : a.Imaginary, -a.Real);
    }

    /// <summary>CLHS acosh(z) = log(z + sqrt(z-1)*sqrt(z+1)). The factored sqrt
    /// (not sqrt(z*z-1)) chooses the branch CL specifies on the real cut.</summary>
    public static System.Numerics.Complex AcoshComplex(System.Numerics.Complex z)
    {
        // System.Numerics.Complex does not keep the sign of a zero, so the lower side of the cut
        // (an imaginary part of -0.0) is reached through the conjugate: acosh(conj z) = conj(acosh z).
        if (z.Imaginary == 0.0 && BitConverter.DoubleToInt64Bits(z.Imaginary) < 0)
        {
            var w = AcoshComplex(new System.Numerics.Complex(z.Real, 0.0));
            return new System.Numerics.Complex(w.Real, -w.Imaginary);
        }
        // Kahan's form of CLHS acosh z = log(z + sqrt(z-1) sqrt(z+1)): with a = sqrt(z-1) and
        // b = sqrt(z+1), Re = asinh(Re(conj(a) b)) and Im = 2 atan2(Im a, Re b). It stays exact
        // near the unit circle (acosh(0.5) has no 1e-16 real part) and on the upper side of the cut.
        var a = System.Numerics.Complex.Sqrt(z - System.Numerics.Complex.One);
        var b = System.Numerics.Complex.Sqrt(z + System.Numerics.Complex.One);
        double re = Compat.Asinh(a.Real * b.Real + a.Imaginary * b.Imaginary);
        double im = 2.0 * System.Math.Atan2(a.Imaginary, b.Real);
        return new System.Numerics.Complex(re, im);
    }

    /// <summary>CLHS atanh(z) = (log(1+z) - log(1-z))/2. Separated logs (not
    /// log((1+z)/(1-z))) keep the branch right on the real cut |x|>1.</summary>
    public static System.Numerics.Complex AtanhComplex(System.Numerics.Complex z)
    {
        double x = z.Real, y = z.Imaginary;
        if (double.IsNaN(x) || double.IsNaN(y) || double.IsInfinity(x) || double.IsInfinity(y))
            return 0.5 * (System.Numerics.Complex.Log(1 + z) - System.Numerics.Complex.Log(1 - z));
        // atanh is odd: work on the side where the real part is not negative.
        if (BitConverter.DoubleToInt64Bits(x) < 0)
        {
            var r = AtanhComplex(new System.Numerics.Complex(-x, -y));
            return new System.Numerics.Complex(-r.Real, -r.Imaginary);
        }
        const double Huge = 1e150;
        double re, im;
        if (x > Huge || System.Math.Abs(y) > Huge)
        {
            // atanh(z) = 1/z + i pi/2 sign(y) up to 1/z^3: no square to overflow.
            double m = System.Math.Max(x, System.Math.Abs(y));
            double xs = x / m, ys = y / m;
            re = xs / (m * (xs * xs + ys * ys));
            im = Compat.CopySign(System.Math.PI / 2, y);
            return new System.Numerics.Complex(re, im);
        }
        // Kahan: Re = log1p(4x / ((1-x)^2 + y^2)) / 4, Im = atan2(2y, (1-x)(1+x) - y^2) / 2. At the pole
        // z = 1 the real part is infinite, as for the real argument 1.0, and the imaginary part is the
        // limit pi/4 (with the sign of y).
        double d = (1.0 - x) * (1.0 - x) + y * y;
        if (d == 0.0)
            return new System.Numerics.Complex(double.PositiveInfinity, Compat.CopySign(System.Math.PI / 4, y));
        re = Compat.Log1p(4.0 * x / d) / 4.0;
        im = System.Math.Atan2(2.0 * y, (1.0 - x) * (1.0 + x) - y * y) / 2.0;
        return new System.Numerics.Complex(re, im);
    }

    /// <summary>atan(z) = -i atanh(iz): with w = iz = (-Im z, Re z) and atanh w = p + iq, atan z = q - ip.
    /// The sign of a zero real part picks the side of the cut on the imaginary axis, as SBCL does.</summary>
    public static System.Numerics.Complex AtanComplex(System.Numerics.Complex z)
    {
        var w = AtanhComplex(new System.Numerics.Complex(-z.Imaginary, z.Real));
        return new System.Numerics.Complex(w.Imaginary, -w.Real);
    }

    /// <summary>Convert a LispComplex to System.Numerics.Complex.</summary>
    public static System.Numerics.Complex ToSystemComplex(LispComplex c)
        // The DoubleComplex case first: reading its Real/Imaginary properties
        // would box both parts on the way to unboxing them again.
        => c is DoubleComplex dc
            ? new System.Numerics.Complex(dc.RealValue, dc.ImagValue)
            : new System.Numerics.Complex(ToDouble(c.Real), ToDouble(c.Imaginary));

    /// <summary>Convert a System.Numerics.Complex back to a Lisp number.
    /// If imaginary part is 0, returns just the real part as a DoubleFloat.</summary>
    public static LispObject FromSystemComplex(System.Numerics.Complex c)
    {
        if (c.Imaginary == 0.0)
            return new DoubleFloat(c.Real);
        return new DoubleComplex(c.Real, c.Imaginary);
    }

    /// <summary>Convert a System.Numerics.Complex back, preserving the float type of the original input.</summary>
    public static LispObject FromSystemComplex(System.Numerics.Complex c, Number original)
    {
        bool originalIsComplex = original is LispComplex;
        bool useSingle = original is SingleFloat ||
            (original is LispComplex lco && lco.Real is SingleFloat && lco.Imaginary is SingleFloat);
        if (useSingle)
        {
            // If original was complex, keep result as complex even with zero imaginary
            if (c.Imaginary == 0.0 && !originalIsComplex)
                return new SingleFloat((float)c.Real);
            return new BoxedComplex(new SingleFloat((float)c.Real), new SingleFloat((float)c.Imaginary));
        }
        // DoubleFloat path
        if (c.Imaginary == 0.0 && !originalIsComplex)
            return new DoubleFloat(c.Real);
        return new DoubleComplex(c.Real, c.Imaginary);
    }
}

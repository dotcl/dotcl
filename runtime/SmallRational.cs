using System.Numerics;
using System.Runtime.CompilerServices;

namespace DotCL;

/// <summary>
/// + - * / and the comparisons on two rationals whose parts fit a long (a fixnum, or a Ratio held as longs), at least
/// one a Ratio. Products of two parts are taken in an Int128, the common factors are found with a binary GCD on ulong,
/// and a result is built as longs when it fits: no BigInteger is made on the way. A result too large for a long goes
/// through BigInteger as before. Every method answers null / false when an operand is not of this kind or the divisor
/// is zero, and the general path then answers (or signals).
/// </summary>
internal static class SmallRational
{
    /// <summary>(FLOOR R 1) for MODE 0 or (TRUNCATE R 1) for MODE 1 on a small ratio: the quotient and the
    /// remainder (R - Q) over the same denominator, which is already in lowest terms.</summary>
    internal static (Number, Number) RoundByOne(Ratio r, int mode)
    {
        long n = r.NumL, d = r.DenL;
        long q = n / d;
        long rem = n - q * d;
        if (rem < 0 && mode == 0) { q--; rem += d; }
        return (Fixnum.Make(q), rem == 0 ? Fixnum.Make(0) : Ratio.MakeSmall(rem, d));
    }

#if NETSTANDARD2_0
    // netstandard2.0 has neither Int128 nor BitOperations: the BigInteger paths answer.
    internal static Number? Op(Number a, Number b, char op) => null;
    internal static bool TryCompare(Number a, Number b, out int result) { result = 0; return false; }
    internal static bool TryEqual(Number a, Number b, out bool result) { result = false; return false; }
    internal static bool TryDivide(object a, object b, int mode, bool wantRemainder, out Number q, out Number r) { q = null!; r = null!; return false; }
#else
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    internal static bool Parts(object x, out long n, out long d)
    {
        if (x is Fixnum f) { n = f.Value; d = 1; return true; }
        if (x is Ratio r && r.IsSmall) { n = r.NumL; d = r.DenL; return true; }
        n = 0; d = 1; return false;
    }

    /// <summary>Binary GCD of two unsigned longs (GCD(0, x) = x).</summary>
    internal static ulong Gcd(ulong a, ulong b)
    {
        if (a == 0) return b;
        if (b == 0) return a;
        int shift = BitOperations.TrailingZeroCount(a | b);
        a >>= BitOperations.TrailingZeroCount(a);
        do
        {
            b >>= BitOperations.TrailingZeroCount(b);
            if (a > b) { ulong t = a; a = b; b = t; }
            b -= a;
        } while (b != 0);
        return a << shift;
    }

    private static Number Make(Int128 n, Int128 d)
    {
        // d is positive and gcd(n, d) is 1.
        if (n.Equals(Int128.Zero)) return Fixnum.Make(0);
        if (n >= long.MinValue && n <= long.MaxValue)
        {
            long nl = (long)n;
            if (d.Equals(Int128.One)) return Fixnum.Make(nl);
            if (d <= long.MaxValue) return Ratio.MakeReduced(nl, (long)d);
        }
        else if (d.Equals(Int128.One))
            return Bignum.MakeInteger((BigInteger)n);
        return Ratio.MakeReduced((BigInteger)n, (BigInteger)d);
    }

    /// <summary>A OP B for OP one of + - * /, or null.</summary>
    internal static Number? Op(Number a, Number b, char op)
    {
        if (!Parts(a, out long an, out long ad) || !Parts(b, out long bn, out long bd)) return null;
        switch (op)
        {
            case '+':
            case '-':
            {
                if (op == '-')
                {
                    if (bn == long.MinValue) return null;
                    bn = -bn;
                }
                ulong g1 = Gcd((ulong)ad, (ulong)bd);
                if (g1 == 1)
                    return Make((Int128)an * bd + (Int128)bn * ad, (Int128)ad * bd);
                long ad1 = ad / (long)g1, bd1 = bd / (long)g1;
                Int128 t = (Int128)an * bd1 + (Int128)bn * ad1;
                if (t.Equals(Int128.Zero)) return Fixnum.Make(0);
                UInt128 at = (UInt128)(t < 0 ? -t : t);
                ulong g2 = Gcd(g1, (ulong)(at % g1));
                Int128 n = g2 == 1 ? t : t / (Int128)g2;
                return Make(n, (Int128)ad1 * (bd / (long)g2));
            }
            case '*':
                return Multiply(an, ad, bn, bd);
            default:
            {
                if (bn == 0 || bn == long.MinValue) return null;
                // A / B = A * (bd / bn), the sign of bn moved to the numerator.
                long rn = bn < 0 ? -bd : bd;
                long rd = bn < 0 ? -bn : bn;
                return Multiply(an, ad, rn, rd);
            }
        }
    }

    private static Number Multiply(long an, long ad, long bn, long bd)
    {
        if (an == 0 || bn == 0) return Fixnum.Make(0);
        if (an == long.MinValue || bn == long.MinValue) return Make2(an, ad, bn, bd);
        // Cancel each numerator against the other denominator.
        ulong g1 = Gcd((ulong)Math.Abs(an), (ulong)bd);
        ulong g2 = Gcd((ulong)Math.Abs(bn), (ulong)ad);
        return Make((Int128)(an / (long)g1) * (bn / (long)g2), (Int128)(ad / (long)g2) * (bd / (long)g1));
    }

    private static Number Make2(long an, long ad, long bn, long bd)
    {
        // A most-negative numerator: the general path.
        return Ratio.Make((BigInteger)an * bn, (BigInteger)ad * bd);
    }

    /// <summary>FLOOR (MODE 0), TRUNCATE (1), CEILING (2) or ROUND (3, ties to even) of A by B when both are small
    /// rationals (parts under 2^62, so every product below fits an Int128) and the quotient fits a long: Q, and with
    /// WANTREMAINDER the remainder A - Q*B, built reduced. False when not of this kind or B is zero (the general path
    /// answers or signals).</summary>
    internal static bool TryDivide(object a, object b, int mode, bool wantRemainder, out Number q, out Number r)
    {
        q = null!; r = null!;
        if (!Parts(a, out long an, out long ad) || !Parts(b, out long bn, out long bd)) return false;
        const long Lim = 1L << 62;
        if (bn == 0 || an <= -Lim || an >= Lim || ad >= Lim || bn <= -Lim || bn >= Lim || bd >= Lim) return false;
        Int128 num0 = (Int128)an * bd, den0 = (Int128)ad * bn;
        Int128 num = num0, den = den0;
        if (den < 0) { num = -num; den = -den; }
        Int128 qi = num / den;
        Int128 rem = num - qi * den;
        if (!rem.Equals(Int128.Zero))
        {
            bool neg = rem < 0;
            switch (mode)
            {
                case 0: if (neg) qi -= 1; break;
                case 2: if (!neg) qi += 1; break;
                case 3:
                {
                    Int128 abs2 = (neg ? -rem : rem) * 2;
                    int c = abs2.CompareTo(den);
                    if (c > 0 || (c == 0 && !(qi % 2).Equals(Int128.Zero))) qi += neg ? -1 : 1;
                    break;
                }
            }
        }
        if (qi < long.MinValue || qi > long.MaxValue) return false;
        q = Fixnum.Make((long)qi);
        if (!wantRemainder) return true;
        Int128 rn = num0 - qi * den0;
        if (rn.Equals(Int128.Zero)) { r = Fixnum.Make(0); return true; }
        Int128 rd = (Int128)ad * bd;
        UInt128 g = Gcd128((UInt128)(rn < 0 ? -rn : rn), (UInt128)rd);
        if (g > 1) { rn /= (Int128)g; rd /= (Int128)g; }
        r = Make(rn, rd);
        return true;
    }

    private static UInt128 Gcd128(UInt128 a, UInt128 b)
    {
        if (a == 0) return b;
        if (b == 0) return a;
        int shift = (int)UInt128.TrailingZeroCount(a | b);
        a >>= (int)UInt128.TrailingZeroCount(a);
        do
        {
            b >>= (int)UInt128.TrailingZeroCount(b);
            if (a > b) { UInt128 t = a; a = b; b = t; }
            b -= a;
        } while (b != 0);
        return a << shift;
    }

    /// <summary>The comparison of A and B (-1, 0, 1) when both are small rationals, at least one a Ratio.</summary>
    internal static bool TryCompare(Number a, Number b, out int result)
    {
        result = 0;
        if (!Parts(a, out long an, out long ad) || !Parts(b, out long bn, out long bd)) return false;
        if (ad == bd) { result = an.CompareTo(bn); return true; }
        result = ((Int128)an * bd).CompareTo((Int128)bn * ad);
        return true;
    }

    /// <summary>= of A and B when both are small rationals (a ratio is never equal to an integer).</summary>
    internal static bool TryEqual(Number a, Number b, out bool result)
    {
        result = false;
        if (!Parts(a, out long an, out long ad) || !Parts(b, out long bn, out long bd)) return false;
        result = an == bn && ad == bd;
        return true;
    }
#endif
}

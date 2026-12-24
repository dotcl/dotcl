using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.Numerics;
using System.Runtime.CompilerServices;
using System.Runtime.InteropServices;

namespace DotCL;

/// <summary>
/// API-compat helpers for the netstandard2.0 (emit-free) target. The extension
/// methods here are compiled on every target framework but are only *used* on
/// ns2.0: on net5.0+ the framework provides matching instance methods, which the
/// C# overload resolver prefers over extensions, so behaviour is identical.
/// </summary>
internal static class Compat
{
    /// <summary>Equivalent of <c>array[start..]</c> without RuntimeHelpers.GetSubArray
    /// (absent on ns2.0). Used directly via call-site rewrite so it runs on all TFMs.</summary>
    public static T[] SubArray<T>(this T[] array, int start)
    {
        int len = array.Length - start;
        if (len <= 0) return Array.Empty<T>();
        var result = new T[len];
        Array.Copy(array, start, result, 0, len);
        return result;
    }

    // --- BigInteger (GetBitLength / GetByteCount are .NET Core 2.1+ / net5.0+) ---

    /// <summary>Bit length excluding the sign bit, matching BigInteger.GetBitLength().</summary>
    public static long GetBitLength(this BigInteger value)
    {
        if (value.Sign == 0) return 0;
        // For negatives .NET measures the magnitude of (~value) == (-value - 1).
        BigInteger x = value.Sign < 0 ? -value - 1 : value;
        long bits = 0;
        while (x > 0) { x >>= 1; bits++; }
        return bits;
    }

    /// <summary>Upper-bound byte count, matching BigInteger.GetByteCount(isUnsigned).
    /// ns2.0 ToByteArray() is two's-complement little-endian; its length is a safe bound.</summary>
    public static int GetByteCount(this BigInteger value, bool isUnsigned = false)
        => value.ToByteArray().Length;

    // --- Random.NextInt64 (net6.0+) ---

    /// <summary>Non-negative 64-bit random, matching Random.NextInt64().</summary>
    public static long NextInt64(this Random random)
    {
        var buf = new byte[8];
        random.NextBytes(buf);
        return BitConverter.ToInt64(buf, 0) & long.MaxValue;
    }

    // --- Stack<T>.TryPop (net5.0+) ---

    public static bool TryPop<T>(this Stack<T> stack, out T value)
    {
        if (stack.Count == 0) { value = default!; return false; }
        value = stack.Pop();
        return true;
    }

    // --- IDictionary.TryAdd (net5.0+) ---

    public static bool TryAdd<TKey, TValue>(this Dictionary<TKey, TValue> dict, TKey key, TValue value)
        where TKey : notnull
    {
        if (dict.ContainsKey(key)) return false;
        dict.Add(key, value);
        return true;
    }

    /// <summary>BigInteger.ToByteArray(isUnsigned, isBigEndian): net5.0+ instance overload.
    /// On net5.0+ the instance method wins; this extension only binds on ns2.0.</summary>
    public static byte[] ToByteArray(this BigInteger value, bool isUnsigned, bool isBigEndian = false)
    {
        byte[] bytes = value.ToByteArray(); // two's-complement little-endian
        if (isUnsigned && value.Sign >= 0)
        {
            // Trim redundant 0x00 sign bytes the unsigned form omits.
            int len = bytes.Length;
            while (len > 1 && bytes[len - 1] == 0) len--;
            if (len != bytes.Length) Array.Resize(ref bytes, len);
        }
        if (isBigEndian) Array.Reverse(bytes);
        return bytes;
    }

    // --- Static-method routers. Defined for all TFMs; each forwards to the BCL on
    //     net5.0+ and implements the API locally on netstandard2.0. Call sites use
    //     Compat.X unconditionally, keeping behaviour identical across targets. ---

    /// <summary>Widens the leading ASCII bytes of SRC[START..START+COUNT) into DST at DSTINDEX and returns how many
    /// there were (the first byte of 0x80 or more stops it). Vectorized on net5.0+.</summary>
    public static int WidenAscii(byte[] src, int start, int count, char[] dst, int dstIndex)
    {
#if NETSTANDARD2_0
        int k = 0;
        while (k < count && src[start + k] < 0x80) { dst[dstIndex + k] = (char)src[start + k]; k++; }
        return k;
#else
        System.Text.Ascii.ToUtf16(new ReadOnlySpan<byte>(src, start, count), new Span<char>(dst, dstIndex, count), out int written);
        return written;
#endif
    }

    /// <summary>True when SRC[START..START+COUNT) holds only bytes below 0x80. Vectorized on net5.0+.</summary>
    public static bool IsAscii(byte[] src, int start, int count)
    {
#if NETSTANDARD2_0
        for (int k = 0; k < count; k++) if (src[start + k] >= 0x80) return false;
        return true;
#else
        return System.Text.Ascii.IsValid(new ReadOnlySpan<byte>(src, start, count));
#endif
    }

    /// <summary>Decodes well-formed UTF-8 from SRC[START..START+COUNT) into DST[DSTINDEX..DSTINDEX+DSTCOUNT): the whole
    /// characters it can, stopping before a malformed sequence, one cut by the end of the source, or one that does
    /// not fit the room left. Returns the chars written; BYTESUSED is the bytes they came from. net5.0+ only; on
    /// netstandard2.0 it decodes the leading ASCII.</summary>
    public static int DecodeUtf8Block(byte[] src, int start, int count, char[] dst, int dstIndex, int dstCount, out int bytesUsed)
    {
#if NETSTANDARD2_0
        int k = 0;
        while (k < count && k < dstCount && src[start + k] < 0x80) { dst[dstIndex + k] = (char)src[start + k]; k++; }
        bytesUsed = k;
        return k;
#else
        System.Text.Unicode.Utf8.ToUtf16(new ReadOnlySpan<byte>(src, start, count), new Span<char>(dst, dstIndex, dstCount),
                                         out bytesUsed, out int written, replaceInvalidSequences: false, isFinalBlock: false);
        return written;
#endif
    }

    /// <summary>True when SRC[START..END) is well-formed UTF-8 (no overlong form, no encoded surrogate, nothing above
    /// U+10FFFF, no truncated sequence). Vectorized on net8+.</summary>
    public static bool IsWellFormedUtf8(byte[] src, int start, int end)
    {
#if NETSTANDARD2_0
        return IsWellFormedUtf8Scalar(src, start, end);
#else
        return System.Text.Unicode.Utf8.IsValid(new ReadOnlySpan<byte>(src, start, end - start));
#endif
    }

    internal static bool IsWellFormedUtf8Scalar(byte[] b, int start, int end)
    {
        int i = start;
        while (i < end)
        {
            byte c = b[i];
            if (c < 0x80) { i++; continue; }
            int need; byte lo = 0x80, hi = 0xBF;
            if (c >= 0xC2 && c <= 0xDF) need = 1;
            else if (c >= 0xE0 && c <= 0xEF) { need = 2; if (c == 0xE0) lo = 0xA0; else if (c == 0xED) hi = 0x9F; }
            else if (c >= 0xF0 && c <= 0xF4) { need = 3; if (c == 0xF0) lo = 0x90; else if (c == 0xF4) hi = 0x8F; }
            else return false;
            if (i + need >= end) return false;
            byte c1 = b[i + 1];
            if (c1 < lo || c1 > hi) return false;
            for (int k = 2; k <= need; k++) if ((b[i + k] & 0xC0) != 0x80) return false;
            i += need + 1;
        }
        return true;
    }

    /// <summary>Copies up to MAXCHARS little-endian UTF-16 units from SRC[START..START+COUNT) to DST, stopping before the
    /// first surrogate (a surrogate pair is taken by the caller). Returns the units copied; a last odd byte is left.</summary>
    public static int CopyUtf16LeUnits(byte[] src, int start, int count, char[] dst, int dstIndex, int maxChars)
    {
        int units = System.Math.Min(count / 2, maxChars);
#if NETSTANDARD2_0
        int k = 0;
        while (k < units)
        {
            char u = (char)(src[start + 2 * k] | (src[start + 2 * k + 1] << 8));
            if (u >= '\uD800' && u <= '\uDFFF') break;
            dst[dstIndex + k] = u; k++;
        }
        return k;
#else
        var chars = System.Runtime.InteropServices.MemoryMarshal.Cast<byte, char>(new ReadOnlySpan<byte>(src, start, units * 2));
        int stop = chars.IndexOfAnyInRange('\uD800', '\uDFFF');
        if (stop < 0) stop = units;
        chars.Slice(0, stop).CopyTo(new Span<char>(dst, dstIndex, stop));
        return stop;
#endif
    }

    public static double ScaleB(double x, int n)
    {
#if NETSTANDARD2_0
        // Port of the CoreLib (fdlibm-derived) scalbn.
        const double c1 = 8.98846567431158E+307;  // 2^1023
        const double c2 = 2.2250738585072014E-308; // 2^-1022
        const double c3 = 9007199254740992.0;       // 2^53
        double y = x;
        if (n > 1023)
        {
            y *= c1; n -= 1023;
            if (n > 1023) { y *= c1; n -= 1023; if (n > 1023) n = 1023; }
        }
        else if (n < -1022)
        {
            y *= c2 * c3; n += 1022 - 53;
            if (n < -1022) { y *= c2 * c3; n += 1022 - 53; if (n < -1022) n = -1022; }
        }
        double u = BitConverter.Int64BitsToDouble((long)(0x3ff + n) << 52);
        return y * u;
#else
        return Math.ScaleB(x, n);
#endif
    }

    public static double BitIncrement(double x)
    {
#if NETSTANDARD2_0
        long bits = BitConverter.DoubleToInt64Bits(x);
        if (((bits >> 32) & 0x7FF00000) >= 0x7FF00000)
            return bits == unchecked((long)0xFFF0000000000000) ? double.MinValue : x;
        if (bits == unchecked((long)0x8000000000000000)) return double.Epsilon;
        bits += bits < 0 ? -1 : 1;
        return BitConverter.Int64BitsToDouble(bits);
#else
        return Math.BitIncrement(x);
#endif
    }

    public static double Log2(double x)
#if NETSTANDARD2_0
        => Math.Log(x, 2.0);
#else
        => Math.Log2(x);
#endif

    public static double CopySign(double value, double sign)
    {
        long valueBits = BitConverter.DoubleToInt64Bits(value);
        long signBit = BitConverter.DoubleToInt64Bits(sign) & unchecked((long)0x8000000000000000);
        return BitConverter.Int64BitsToDouble((valueBits & 0x7FFFFFFFFFFFFFFF) | signBit);
    }

    private const double Log1pLn2Hi = 6.93147180369123816490e-01;
    private const double Log1pLn2Lo = 1.90821492927058770002e-10;
    private static readonly double[] Log1pLp =
    {
        0.0, 6.666666666666735130e-01, 3.999999999940941908e-01, 2.857142874366239149e-01,
        2.222219843214978396e-01, 1.818357216161805012e-01, 1.531383769920937332e-01,
        1.479819860511658591e-01
    };

    private static int HighWord(double x)
        => unchecked((int)((ulong)BitConverter.DoubleToInt64Bits(x) >> 32));

    private static double WithHighWord(double x, int high)
        => BitConverter.Int64BitsToDouble(
            ((long)(uint)high << 32) | (uint)BitConverter.DoubleToInt64Bits(x));

    /// <summary>Log1p from fdlibm: log(1 + x) to under 1 ulp, as libm's log1p rounds.</summary>
    public static double Log1p(double x)
    {
        int hx = HighWord(x);
        int ax = hx & 0x7fffffff;
        int k = 1, hu = 1;
        double f = 0.0, c = 0.0;
        if (hx < 0x3FDA827A)
        {
            if (ax >= 0x3ff00000)
                return x == -1.0 ? double.NegativeInfinity : (x - x) / (x - x);
            if (ax < 0x3e200000)
                return ax < 0x3c900000 ? x : x - x * x * 0.5;
            if (hx > 0 || hx <= unchecked((int)0xbfd2bec3))
            {
                k = 0;
                f = x;
            }
        }
        else if (hx >= 0x7ff00000)
            return x + x;
        if (k != 0)
        {
            double u;
            if (hx < 0x43400000)
            {
                u = 1.0 + x;
                hu = HighWord(u);
                k = (hu >> 20) - 1023;
                c = k > 0 ? 1.0 - (u - x) : x - (u - 1.0);
                c /= u;
            }
            else
            {
                u = x;
                hu = HighWord(u);
                k = (hu >> 20) - 1023;
                c = 0.0;
            }
            hu &= 0x000fffff;
            if (hu < 0x6a09e)
                u = WithHighWord(u, hu | 0x3ff00000);
            else
            {
                k += 1;
                u = WithHighWord(u, hu | 0x3fe00000);
                hu = (0x00100000 - hu) >> 2;
            }
            f = u - 1.0;
        }
        double hfsq = 0.5 * f * f;
        if (hu == 0)
        {
            if (f == 0.0)
            {
                if (k == 0) return 0.0;
                c += k * Log1pLn2Lo;
                return k * Log1pLn2Hi + c;
            }
            double rr = hfsq * (1.0 - 0.66666666666666666 * f);
            return k == 0 ? f - rr : k * Log1pLn2Hi - ((rr - (k * Log1pLn2Lo + c)) - f);
        }
        double s = f / (2.0 + f);
        double z = s * s;
        double r1 = z * Log1pLp[1], z2 = z * z;
        double r2 = Log1pLp[2] + z * Log1pLp[3], z4 = z2 * z2;
        double r3 = Log1pLp[4] + z * Log1pLp[5], z6 = z4 * z2;
        double r4 = Log1pLp[6] + z * Log1pLp[7];
        double r = r1 + z2 * r2 + z4 * r3 + z6 * r4;
        if (k == 0) return f - (hfsq - s * (hfsq + r));
        return k * Log1pLn2Hi - ((hfsq - (s * (hfsq + r) + (k * Log1pLn2Lo + c))) - f);
    }

    public static double Acosh(double x)
#if NETSTANDARD2_0
        => Math.Log(x + Math.Sqrt(x * x - 1.0));
#else
        => Math.Acosh(x);
#endif

    public static double Asinh(double x)
#if NETSTANDARD2_0
        => Math.Log(x + Math.Sqrt(x * x + 1.0));
#else
        => Math.Asinh(x);
#endif

    public static double Atanh(double x)
#if NETSTANDARD2_0
        => 0.5 * Math.Log((1.0 + x) / (1.0 - x));
#else
        => Math.Atanh(x);
#endif

    public static long Clamp(long value, long min, long max)
        => value < min ? min : (value > max ? max : value);

    public static double Clamp(double value, double min, double max)
        => value < min ? min : (value > max ? max : value);

    public static long BigMul(long a, long b, out long low)
    {
#if NETSTANDARD2_0
        ulong al = (ulong)a, bl = (ulong)b;
        const ulong mask = 0xFFFFFFFFUL;
        ulong a0 = al & mask, a1 = al >> 32, b0 = bl & mask, b1 = bl >> 32;
        ulong p00 = a0 * b0, p01 = a0 * b1, p10 = a1 * b0, p11 = a1 * b1;
        ulong mid = (p00 >> 32) + (p01 & mask) + (p10 & mask);
        ulong lo = (p00 & mask) | (mid << 32);
        ulong hi = p11 + (p01 >> 32) + (p10 >> 32) + (mid >> 32);
        if (a < 0) hi -= bl;
        if (b < 0) hi -= al;
        low = (long)lo;
        return (long)hi;
#else
        return Math.BigMul(a, b, out low);
#endif
    }

    public static long LowBits(System.Numerics.BigInteger x)
    {
#if NETSTANDARD2_0
        return (long)(ulong)(x & ulong.MaxValue);
#else
        return long.CreateTruncating(x);
#endif
    }

    public static void Fill<T>(T[] array, T value)
    {
#if NETSTANDARD2_0
        for (int i = 0; i < array.Length; i++) array[i] = value;
#else
        Array.Fill(array, value);
#endif
    }

    public static void Fill<T>(T[] array, T value, int startIndex, int count)
    {
#if NETSTANDARD2_0
        for (int i = startIndex; i < startIndex + count; i++) array[i] = value;
#else
        Array.Fill(array, value, startIndex, count);
#endif
    }


    /// <summary>int.TryParse over a span. The span overloads of the numeric parsers
    /// are .NET Core 2.1+ / net5.0+; System.Memory gives ns2.0 the ReadOnlySpan&lt;char&gt;
    /// type but not those overloads, so there the span has to be materialised. Calling
    /// int.TryParse(span, ...) directly compiles on the desktop targets and fails only
    /// on the ns2.0 tripwire, which is why it goes through here.</summary>
    public static bool TryParseInt(ReadOnlySpan<char> s, out int value)
    {
#if NETSTANDARD2_0
        return int.TryParse(s.ToString(), System.Globalization.NumberStyles.Integer, System.Globalization.CultureInfo.InvariantCulture, out value);
#else
        return int.TryParse(s, System.Globalization.NumberStyles.Integer, System.Globalization.CultureInfo.InvariantCulture, out value);
#endif
    }
    /// <summary>RUNTIMEINFORMATION.RUNTIMEIDENTIFIER is net5.0+. netstandard2.0 has
    /// no run-time RID at all, so answer null there and let the caller fall through to
    /// whatever it computes itself. Naming it directly compiles on the desktop targets
    /// and fails only on the ns2.0 tripwire, which is why it goes through here.</summary>
    public static string? RuntimeIdentifier =>
#if NETSTANDARD2_0
        null;
#else
        System.Runtime.InteropServices.RuntimeInformation.RuntimeIdentifier;
#endif

    public static int SingleToInt32Bits(float value)
#if NETSTANDARD2_0
        => BitConverter.ToInt32(BitConverter.GetBytes(value), 0);
#else
        => BitConverter.SingleToInt32Bits(value);
#endif

    public static float Int32BitsToSingle(int value)
#if NETSTANDARD2_0
        => BitConverter.ToSingle(BitConverter.GetBytes(value), 0);
#else
        => BitConverter.Int32BitsToSingle(value);
#endif

    // FNV-1a: fixed constants, so the hash does not change between processes.
    private const uint FnvOffset = 2166136261u;
    private const uint FnvPrime = 16777619u;

    /// <summary>FNV-1a over CHARS, stable across processes (String.GetHashCode
    /// is seeded per process).</summary>
    public static int StringHash(ReadOnlySpan<char> chars)
    {
        uint h = FnvOffset;
        foreach (char c in chars)
        {
            h ^= c;
            h *= FnvPrime;
        }
        return unchecked((int)h);
    }

    /// <summary>FNV-1a over BYTES, stable across processes.</summary>
    public static int ByteHash(ReadOnlySpan<byte> bytes)
    {
        uint h = FnvOffset;
        foreach (byte b in bytes)
        {
            h ^= b;
            h *= FnvPrime;
        }
        return unchecked((int)h);
    }

    public static bool IsNegative(double value)
        => BitConverter.DoubleToInt64Bits(value) < 0;

    public static bool IsAsciiDigit(char c) => c >= '0' && c <= '9';

    /// <summary>True when DIR is a symlink or junction rather than a real directory,
    /// so a caller that deletes directories can leave it alone (deleting through a
    /// link deletes what it points at). DirectoryInfo.LinkTarget answers this from
    /// net6 on; the reparse-point attribute is the same question in the form
    /// netstandard2.0 has.</summary>
    public static bool IsDirectoryLink(System.IO.DirectoryInfo dir)
#if NETSTANDARD2_0
        => (dir.Attributes & System.IO.FileAttributes.ReparsePoint) != 0;
#else
        => dir.LinkTarget != null;
#endif

    /// <summary>FULLPATH (absolute) with every symbolic link along it replaced by
    /// what it points at, as realpath(3) answers: the truename of a file reached
    /// through a link is the file's own name. A ".." steps back from wherever the
    /// link before it led, as the file system walks it. A component that does not
    /// exist, or a link to nothing, ends the resolution there and the rest is kept
    /// as written. netstandard2.0 cannot read a link's target, and Windows links
    /// and junctions are left alone, so there FULLPATH comes back as it is.</summary>
    public static string ResolveSymlinks(string fullPath)
#if NETSTANDARD2_0
        => fullPath;
#else
    {
        if (OperatingSystem.IsWindows() || fullPath.Length == 0 || fullPath[0] != '/')
            return fullPath;
        bool trailingSlash = fullPath.Length > 1 && fullPath.EndsWith('/');
        // One realpath(3) call walks the whole path inside libc; the component-by-component
        // walk below stays for what it cannot answer (a missing component, a link to nothing,
        // a cycle) and where libc is not reachable.
        if (TryRealPath(fullPath) is { } real)
            return trailingSlash && real.Length > 1 && !real.EndsWith('/') ? real + "/" : real;
        // Components still to walk, the next one last.
        var pending = new List<string>(fullPath.Split('/', StringSplitOptions.RemoveEmptyEntries));
        pending.Reverse();
        var done = new List<string>();
        int links = 0;
        bool exists = true;
        while (pending.Count > 0)
        {
            var comp = pending[pending.Count - 1];
            pending.RemoveAt(pending.Count - 1);
            if (comp == ".") continue;
            if (comp == "..")
            {
                if (done.Count > 0) done.RemoveAt(done.Count - 1);
                continue;
            }
            done.Add(comp);
            if (!exists) continue;
            var cur = "/" + string.Join("/", done);
            string? target = null;
            try
            {
                var info = new System.IO.FileInfo(cur);
                if (!info.Exists && !System.IO.Directory.Exists(cur) && info.LinkTarget == null)
                {
                    exists = false;
                    continue;
                }
                target = info.LinkTarget;
            }
            catch (Exception) { exists = false; continue; }
            if (target == null) continue;
            // A link to nothing is its own truename, as SBCL answers.
            try
            {
                if (!System.IO.Directory.Exists(cur)
                    && new System.IO.FileInfo(cur).ResolveLinkTarget(true) is not { Exists: true })
                {
                    exists = false;
                    continue;
                }
            }
            catch (Exception) { exists = false; continue; }
            // A cycle of links: give the path back as it was written.
            if (++links > 40) return fullPath;
            done.RemoveAt(done.Count - 1);
            if (target.StartsWith('/')) done.Clear();
            var parts = target.Split('/', StringSplitOptions.RemoveEmptyEntries);
            for (int i = parts.Length - 1; i >= 0; i--) pending.Add(parts[i]);
        }
        var result = "/" + string.Join("/", done);
        if (trailingSlash && result.Length > 1) result += "/";
        return result;
    }
#endif

#if !NETSTANDARD2_0
    [DllImport("libc", EntryPoint = "realpath")]
    private static extern IntPtr RealPathNative(byte[] path, byte[] resolved);

    private static bool _realPathUnavailable;

    /// <summary>realpath(3) of an existing absolute path, or null when it fails or libc cannot be called.</summary>
    private static string? TryRealPath(string fullPath)
    {
        if (_realPathUnavailable) return null;
        try
        {
            var input = System.Text.Encoding.UTF8.GetBytes(fullPath + "\0");
            var buf = new byte[4097];
            if (RealPathNative(input, buf) == IntPtr.Zero) return null;
            int n = Array.IndexOf(buf, (byte)0);
            return n <= 0 ? null : System.Text.Encoding.UTF8.GetString(buf, 0, n);
        }
        catch (Exception e) when (e is DllNotFoundException or EntryPointNotFoundException)
        {
            _realPathUnavailable = true;
            return null;
        }
    }
#endif

    public static bool IsWindows()
#if NETSTANDARD2_0
        => RuntimeInformation.IsOSPlatform(OSPlatform.Windows);
#else
        => OperatingSystem.IsWindows();
#endif

    /// <summary>The running executable's path, or null where it cannot be had.
    /// Environment.ProcessPath does not exist in netstandard2.0; the entry
    /// assembly is the nearest thing there, and is empty for a single-file
    /// publish, hence the nullable return either way.</summary>
    public static string? ProcessPath()
#if NETSTANDARD2_0
    {
        var loc = System.Reflection.Assembly.GetEntryAssembly()?.Location;
        return string.IsNullOrEmpty(loc) ? null : loc;
    }
#else
        => Environment.ProcessPath;
#endif

    public static bool IsLinux()
#if NETSTANDARD2_0
        => RuntimeInformation.IsOSPlatform(OSPlatform.Linux);
#else
        => OperatingSystem.IsLinux();
#endif

    public static bool IsMacOS()
#if NETSTANDARD2_0
        => RuntimeInformation.IsOSPlatform(OSPlatform.OSX);
#else
        => OperatingSystem.IsMacOS();
#endif

    /// <summary>Running inside a browser page (browser-wasm). None of the three
    /// above are true there.</summary>
    public static bool IsBrowser()
#if NETSTANDARD2_0
        => RuntimeInformation.IsOSPlatform(OSPlatform.Create("BROWSER"));
#else
        => OperatingSystem.IsBrowser();
#endif

    public static long TickCount64()
#if NETSTANDARD2_0
        => Environment.TickCount & 0xFFFFFFFFL;
#else
        => Environment.TickCount64;
#endif

    /// <summary>
    /// Monotonic microseconds since an arbitrary epoch, for GET-INTERNAL-REAL-TIME.
    /// TickCount64 reports milliseconds but advances at the platform timer
    /// granularity, which is 15.6 ms on Windows by default -- coarse enough that
    /// anything under a few milliseconds cannot be timed at all. Stopwatch reads
    /// the high-resolution counter instead.
    /// The division is split so the multiply cannot overflow: the remainder is
    /// below Frequency, so remainder * 1e6 stays well inside Int64 for every
    /// platform frequency.
    /// </summary>
    public static long MonotonicMicroseconds()
    {
        long ts = System.Diagnostics.Stopwatch.GetTimestamp();
        long freq = System.Diagnostics.Stopwatch.Frequency;
        return (ts / freq) * 1000000L + ((ts % freq) * 1000000L) / freq;
    }

    public static long GetTotalAllocatedBytes(bool precise = false)
#if NETSTANDARD2_0
        => GC.GetTotalMemory(false);
#else
        => GC.GetTotalAllocatedBytes(precise);
#endif

    /// <summary>The total time the GC has paused the process since it started,
    /// or null where the runtime cannot tell. GC.GetTotalPauseDuration is
    /// .NET 7+; a netstandard2.0 build looks it up on the runtime it runs on.</summary>
    public static TimeSpan? GetTotalGcPauseDuration()
#if NETSTANDARD2_0
    {
        try
        {
            var m = typeof(GC).GetMethod("GetTotalPauseDuration", Type.EmptyTypes);
            return m?.Invoke(null, null) is TimeSpan t ? t : (TimeSpan?)null;
        }
        catch { return null; }
    }
#else
        => GC.GetTotalPauseDuration();
#endif

    public static bool TryEnsureSufficientExecutionStack()
#if NETSTANDARD2_0
    {
        // netstandard2.0 has only the throwing form of the probe, the Try*
        // variant arrived in netstandard2.1, so the exception IS the false
        // return. Same check underneath, and the path that runs per call (the
        // success path) costs the same as the Try form. Returning a constant
        // true here instead would leave every deep-recursion defence built on
        // this probe inert in the ns2.0 (embedding) build.
        try { RuntimeHelpers.EnsureSufficientExecutionStack(); return true; }
        catch (InsufficientExecutionStackException) { return false; }
    }
#else
        => RuntimeHelpers.TryEnsureSufficientExecutionStack();
#endif

    // The runtime's fixed probe only guarantees ~64KB of headroom: enough to
    // THROW, but signalling the resulting STORAGE-CONDITION runs the whole
    // condition system on top of the exhausted stack (HandlerClusterStack.Signal
    // -> Typep handler matching -> possibly a handler-bind handler body), and fat
    // per-call frames (Runtime.Apply, interop delegate marshalling) advance the
    // stack further between periodic checks. Passing here means at least
    // PadFramesxPadBytes + the fixed probe of headroom remain, so the signal
    // path has room to run. Each level verifies the fixed probe BEFORE its
    // stackalloc, so the padding itself can never trip a fatal overflow.
    private const int PadFrames = 16;   // 16 x 16KB = 256KB extra headroom
    private const int PadBytes = 16 * 1024;

    // The lowest stack address on this thread at which the padded probe passed.
    // Stacks grow down, so from any address at or above it at least that much
    // room remains and the probe would pass again: a periodic check made at a
    // depth already proven costs one comparison instead of seventeen frames of
    // stack touching.
    [ThreadStatic] private static ulong t_provenStackAddress;

    // How much of a thread's stack Lisp code may use before the check reports exhaustion, in
    // bytes, measured from where the thread first made the check. The main Lisp thread has a
    // 256 MB stack (deep macro expansion and cross-compilation need room), but running a
    // runaway recursion to the end of it and then unwinding 2 million frames took 5 seconds;
    // SBCL gives up at 2 MB. DOTCL_STACK_LIMIT_MB changes it (0: use the whole stack).
    private static readonly ulong SoftStackBytes = ReadSoftStackBytes();
    [ThreadStatic] private static ulong t_softStackLimit;

    private static ulong ReadSoftStackBytes()
    {
        var env = Environment.GetEnvironmentVariable("DOTCL_STACK_LIMIT_MB");
        if (env != null && ulong.TryParse(env, System.Globalization.NumberStyles.Integer, System.Globalization.CultureInfo.InvariantCulture, out var mb)) return mb * 1024UL * 1024UL;
        return 144UL * 1024UL * 1024UL;
    }

    public static unsafe bool TryEnsureSufficientExecutionStackWithMargin()
    {
        byte marker;
        ulong here = (ulong)&marker;
        ulong proven = t_provenStackAddress;
        if (proven != 0 && here >= proven) return true;
        if (proven == 0 && SoftStackBytes != 0 && here > SoftStackBytes)
            t_softStackLimit = here - SoftStackBytes;
        if (t_softStackLimit != 0 && here < t_softStackLimit) return false;
        if (!ProbePadded(PadFrames)) return false;
        t_provenStackAddress = here;
        return true;
    }

    // The stackalloc below exists to MOVE the stack pointer, not to hold data:
    // only its first and last byte are written. Zero-initialising it (the C#
    // default) made every periodic stack check memset 16 x 16KB = 256KB, which
    // measured 17.6% of a call-heavy profile (richards). SkipLocalsInit drops
    // the memset and changes nothing else: the headroom guaranteed is the same.
    [SkipLocalsInit]
    [MethodImpl(MethodImplOptions.NoInlining)]
    private static bool ProbePadded(int depth)
    {
        if (!TryEnsureSufficientExecutionStack()) return false;
        if (depth <= 0) return true;
        Span<byte> pad = stackalloc byte[PadBytes];
        pad[0] = 1;
        pad[PadBytes - 1] = 1;
        return ProbePadded(depth - 1);
    }

    /// <summary>Number of 1 bits (BitOperations.PopCount is net core 3.0+).</summary>
    public static int PopCount(ulong v)
#if NETSTANDARD2_0
    {
        v -= (v >> 1) & 0x5555555555555555UL;
        v = (v & 0x3333333333333333UL) + ((v >> 2) & 0x3333333333333333UL);
        v = (v + (v >> 4)) & 0x0F0F0F0F0F0F0F0FUL;
        return (int)((v * 0x0101010101010101UL) >> 56);
    }
#else
        => System.Numerics.BitOperations.PopCount(v);
#endif

    /// <summary>Number of leading zero bits (BitOperations.LeadingZeroCount is net core 3.0+).</summary>
    public static int LeadingZeroCount(ulong v)
#if NETSTANDARD2_0
    {
        if (v == 0) return 64;
        int n = 0;
        while ((v & 0x8000000000000000UL) == 0) { v <<= 1; n++; }
        return n;
    }
#else
        => System.Numerics.BitOperations.LeadingZeroCount(v);
#endif

    public static uint RotateLeft(uint v, int k)
#if NETSTANDARD2_0
        => (v << k) | (v >> (32 - k));
#else
        => System.Numerics.BitOperations.RotateLeft(v, k);
#endif

    public static ulong RotateLeft(ulong v, int k)
#if NETSTANDARD2_0
        => (v << k) | (v >> (64 - k));
#else
        => System.Numerics.BitOperations.RotateLeft(v, k);
#endif

    /// <summary>GCCollectionMode.Aggressive is net5.0+; fall back to Forced on ns2.0.</summary>
    public static readonly GCCollectionMode AggressiveGCMode =
#if NETSTANDARD2_0
        GCCollectionMode.Forced;
#else
        GCCollectionMode.Aggressive;
#endif

    // --- char/Span string overloads (net core 2.1+/net5.0+ instance methods).
    //     Instance methods win on net5.0+; these only bind on ns2.0. ---

    public static bool StartsWith(this string s, char value)
        => s.Length > 0 && s[0] == value;

    public static bool EndsWith(this string s, char value)
        => s.Length > 0 && s[s.Length - 1] == value;

    public static bool Contains(this string s, char value)
        => s.IndexOf(value) >= 0;

    public static string[] Split(this string s, char separator, StringSplitOptions options)
        => s.Split(new[] { separator }, options);

    public static int GetHashCode(this string s, StringComparison comparisonType)
    {
        switch (comparisonType)
        {
            case StringComparison.OrdinalIgnoreCase: return StringComparer.OrdinalIgnoreCase.GetHashCode(s);
            case StringComparison.CurrentCulture: return StringComparer.CurrentCulture.GetHashCode(s);
            case StringComparison.CurrentCultureIgnoreCase: return StringComparer.CurrentCultureIgnoreCase.GetHashCode(s);
            case StringComparison.InvariantCulture: return StringComparer.InvariantCulture.GetHashCode(s);
            case StringComparison.InvariantCultureIgnoreCase: return StringComparer.InvariantCultureIgnoreCase.GetHashCode(s);
            default: return StringComparer.Ordinal.GetHashCode(s);
        }
    }

    // --- KeyValuePair deconstruction (net core 2.0+). Enables `foreach (var (k,v) in dict)`. ---

    public static void Deconstruct<TKey, TValue>(this KeyValuePair<TKey, TValue> kvp, out TKey key, out TValue value)
    {
        key = kvp.Key;
        value = kvp.Value;
    }

    // --- ProcessStartInfo.ArgumentList (net core 2.1+). On ns2.0 fall back to a
    //     quoted Arguments string. ---

    public static void AddArg(ProcessStartInfo psi, string arg)
    {
#if NETSTANDARD2_0
        if (psi.Arguments.Length > 0) psi.Arguments += " ";
        psi.Arguments += QuoteArg(arg);
#else
        psi.ArgumentList.Add(arg);
#endif
    }

#if NETSTANDARD2_0
    private static string QuoteArg(string arg)
    {
        if (arg.Length > 0 && arg.IndexOfAny(new[] { ' ', '\t', '"' }) < 0)
            return arg;
        // Minimal Windows-style quoting: wrap in quotes, escape embedded quotes/backslashes.
        var sb = new System.Text.StringBuilder();
        sb.Append('"');
        foreach (char c in arg)
        {
            if (c == '"') sb.Append('\\');
            sb.Append(c);
        }
        sb.Append('"');
        return sb.ToString();
    }
#endif

    // --- Path.IsPathFullyQualified (net5.0+) / File.Move(overwrite) (net core 3.0+).
    //     Routers used unconditionally at the call sites. ---

    /// <summary>Path.IsPathFullyQualified(path): true when the path is fixed to a
    /// specific drive/root and cannot be reinterpreted against the current directory.</summary>
    public static bool IsPathFullyQualified(string path)
    {
#if NETSTANDARD2_0
        if (path == null) throw new ArgumentNullException(nameof(path));
        if (!IsWindows())
            return path.Length > 0 && path[0] == '/'; // Unix: fully qualified == rooted
        // Windows: mirror the BCL reference implementation.
        if (path.Length < 2) return false;
        if (IsDirSep(path[0]))
            return IsDirSep(path[1]); // "\\server" / "\\?\" device -> qualified; "\foo" -> not
        return path.Length >= 3
            && path[1] == ':'
            && IsDirSep(path[2])
            && char.IsLetter(path[0]); // "C:\..." -> qualified; "C:foo" -> drive-relative
#else
        return System.IO.Path.IsPathFullyQualified(path);
#endif
    }

#if NETSTANDARD2_0
    private static bool IsDirSep(char c)
        => c == System.IO.Path.DirectorySeparatorChar || c == System.IO.Path.AltDirectorySeparatorChar;
#endif

    /// <summary>File.Move(src, dest, overwrite): the overwrite overload is net core 3.0+.
    ///
    /// When DEST is held by a loaded assembly (a fasl LOAD read by path) Windows
    /// will not replace or delete it, but it does let it be renamed: the loader
    /// opens the file with FILE_SHARE_DELETE. So on that failure the old file is
    /// moved aside and the move retried. The loaded code keeps the old file;
    /// everyone who opens DEST by name from then on gets the new one, which is
    /// what POSIX rename gives elsewhere.</summary>
    public static void MoveFile(string sourceFileName, string destFileName, bool overwrite)
    {
        try
        {
            MoveFileOnce(sourceFileName, destFileName, overwrite);
        }
        catch (Exception e) when (overwrite && IsWindows()
                                  && (e is System.IO.IOException || e is UnauthorizedAccessException)
                                  && System.IO.File.Exists(sourceFileName)
                                  && MayMoveAside(destFileName))
        {
            MoveAside(destFileName);
            MoveFileOnce(sourceFileName, destFileName, false);
        }
    }

    private static void MoveFileOnce(string sourceFileName, string destFileName, bool overwrite)
    {
#if NETSTANDARD2_0
        if (overwrite && System.IO.File.Exists(destFileName)) System.IO.File.Delete(destFileName);
        System.IO.File.Move(sourceFileName, destFileName);
#else
        System.IO.File.Move(sourceFileName, destFileName, overwrite);
#endif
    }

    private const string InUseMarker = ".in-use-";

    /// <summary>Rename PATH out of the way so its name is free, then try to delete
    /// the renamed file. For a file Windows will not delete or overwrite because
    /// a loaded assembly maps it. The delete fails while that process still has it
    /// loaded; such a file is removed by the next move-aside of the same name, once
    /// the process that held it has exited.</summary>
    /// <summary>Whether a write or delete Windows refused may be done by MoveAside
    /// instead: only for an assembly (a fasl), which a loader may be mapping, and
    /// never for a read-only file.</summary>
    public static bool MayMoveAside(string path)
    {
        try
        {
            if ((System.IO.File.GetAttributes(path) & System.IO.FileAttributes.ReadOnly) != 0)
                return false;
            using var f = new System.IO.FileStream(path, System.IO.FileMode.Open, System.IO.FileAccess.Read,
                System.IO.FileShare.ReadWrite | System.IO.FileShare.Delete);
            return f.ReadByte() == 'M' && f.ReadByte() == 'Z';
        }
        catch { return false; }
    }

    public static void MoveAside(string path)
    {
        var full = System.IO.Path.GetFullPath(path);
        var dir = System.IO.Path.GetDirectoryName(full) ?? ".";
        var name = System.IO.Path.GetFileName(full);
        try
        {
            foreach (var old in System.IO.Directory.GetFiles(dir, name + InUseMarker + "*"))
                try { System.IO.File.Delete(old); } catch { }
        }
        catch { }
        var aside = System.IO.Path.Combine(dir,
            name + InUseMarker + Guid.NewGuid().ToString("N").Substring(0, 8));
        System.IO.File.Move(full, aside);
        try { System.IO.File.Delete(aside); } catch { }
    }

    /// <summary>Write BYTES to PATH as a new file: into a temporary name in the same
    /// directory, then renamed over PATH. Never rewrites the old file in place:
    /// Windows refuses that for a fasl a process has loaded by path, while the
    /// rename goes through (see MoveFile). A reader also never sees a half
    /// written file.</summary>
    public static void WriteAllBytesReplacing(string path, byte[] bytes)
    {
        var full = System.IO.Path.GetFullPath(path);
        var tmp = full + ".tmp-" + Guid.NewGuid().ToString("N").Substring(0, 8);
        try
        {
            System.IO.File.WriteAllBytes(tmp, bytes);
            MoveFile(tmp, full, overwrite: true);
        }
        catch
        {
            try { System.IO.File.Delete(tmp); } catch { }
            throw;
        }
    }

    /// <summary>BigInteger(byte[], isUnsigned, isBigEndian) ctor (net5.0+).</summary>
    public static BigInteger MakeBigInteger(byte[] value, bool isUnsigned = false, bool isBigEndian = false)
    {
#if NETSTANDARD2_0
        byte[] bytes = (byte[])value.Clone();
        if (isBigEndian) Array.Reverse(bytes); // normalize to little-endian
        if (isUnsigned && bytes.Length > 0 && (bytes[bytes.Length - 1] & 0x80) != 0)
        {
            Array.Resize(ref bytes, bytes.Length + 1);
            bytes[bytes.Length - 1] = 0; // append zero sign byte to force non-negative
        }
        return new BigInteger(bytes);
#else
        return new BigInteger(value, isUnsigned, isBigEndian);
#endif
    }

    /// <summary>Convert.ToHexString(byte[], int, int) (net5.0+). Uppercase, no
    /// separators, exactly as the BCL produces it.</summary>
    public static string ToHexString(byte[] value, int start, int length)
    {
#if NETSTANDARD2_0
        var sb = new System.Text.StringBuilder(length * 2);
        for (int i = start; i < start + length; i++)
            sb.Append(value[i].ToString("X2", System.Globalization.CultureInfo.InvariantCulture));
        return sb.ToString();
#else
        return Convert.ToHexString(value, start, length);
#endif
    }
}

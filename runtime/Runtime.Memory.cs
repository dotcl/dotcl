namespace DotCL;

using System.Runtime.InteropServices;

/// <summary>
/// Native memory operations for cffi-sys backend.
/// Exposed as dotnet:alloc-mem, dotnet:free-mem, dotnet:mem-read, dotnet:mem-write, etc.
/// </summary>
public static partial class Runtime
{
    // (dotnet:alloc-mem size) -> integer address
    public static LispObject AllocMem(LispObject[] args)
    {
        if (args.Length < 1) throw ArgError("dotnet:alloc-mem", 1, args.Length);
        var size = (int)((Fixnum)args[0]).Value;
        return PointerToLisp(Marshal.AllocHGlobal(size));
    }

    // (dotnet:mem-read-utf8 pointer &optional count) -> string, byte count; or NIL when the bytes are not
    // something a plain decode gives the same string for as the portable code (invalid UTF-8, or a
    // character outside the BMP): the caller then takes its portable path. Without COUNT the string ends
    // at the first zero byte.
    public static unsafe LispObject MemReadUtf8(LispObject[] args)
    {
        if (args.Length < 1) throw ArgError("dotnet:mem-read-utf8", 1, args.Length);
        var addr = AddressArg(args[0], "dotnet:mem-read-utf8", "pointer");
        var b = (byte*)addr;
        long n;
        if (args.Length > 1 && args[1] is not Nil) n = AddressArg(args[1], "dotnet:mem-read-utf8", "count");
        else { n = 0; while (b[n] != 0) n++; }
        if (n < 0 || n > int.MaxValue) return Nil.Instance;
        var chars = new char[n];
        long i = 0;
        for (; i < n; i++)
        {
            byte c = b[i];
            if (c >= 0x80) break;
            chars[i] = (char)c;
        }
        string s;
        if (i == n) s = new string(chars);
        else
        {
            try { s = new System.Text.UTF8Encoding(false, true).GetString(b, (int)n); }
            catch (ArgumentException) { return Nil.Instance; }
            foreach (var ch in s) if (char.IsSurrogate(ch)) return Nil.Instance;
        }
        var result = new LispString(s);
        MultipleValues.SetPair(result, Fixnum.Make(n));
        return result;
    }

    // (dotnet:alloc-utf8 string) -> pointer, size, or NIL (a character outside the BMP or a lone surrogate)
    // Allocates like dotnet:alloc-mem (free it with dotnet:free-mem) and stores the UTF-8 bytes of STRING
    // followed by one zero byte.
    public static unsafe LispObject AllocUtf8(LispObject[] args)
    {
        if (args.Length < 1) throw ArgError("dotnet:alloc-utf8", 1, args.Length);
        if (args[0] is not LispString ls) return Nil.Instance;
        var s = ls.Value;
        foreach (var ch in s) if (char.IsSurrogate(ch)) return Nil.Instance;
        var enc = System.Text.Encoding.UTF8;
        int n = enc.GetByteCount(s);
        var p = Marshal.AllocHGlobal(n + 1);
        fixed (char* cp = s) enc.GetBytes(cp, s.Length, (byte*)p, n);
        ((byte*)p)[n] = 0;
        var ptr = PointerToLisp(p);
        MultipleValues.SetPair(ptr, Fixnum.Make(n + 1));
        return ptr;
    }

    // (dotnet:free-mem addr)
    public static LispObject FreeMem(LispObject[] args)
    {
        if (args.Length < 1) throw ArgError("dotnet:free-mem", 1, args.Length);
        Marshal.FreeHGlobal(new IntPtr(AddressArg(args[0], "dotnet:free-mem", "pointer")));
        return Nil.Instance;
    }

    // The normalized name of each type keyword seen, so the three string operations run once per name.
    static readonly System.Collections.Concurrent.ConcurrentDictionary<string, string> _cffiTypeNames = new();

    static string CffiTypeName(LispObject kw)
    {
        var raw = kw is Symbol s ? s.Name :
                  kw is LispString ls ? ls.Value :
                  kw.ToString() ?? "";
        return _cffiTypeNames.GetOrAdd(raw, static r => r.TrimStart(':').ToUpperInvariant().Replace("-", "_"));
    }


    // --- Integer coercion helpers for FFI/memory (see also NativeFFI) ---
    // C unsigned 64-bit values above 2^63-1 arrive as Bignum, so a plain
    // Fixnum cast is not enough; and reads must come back non-negative.

    /// <summary>The value is not of the integer type the memory access takes: a TYPE-ERROR, as a safe
    /// store of the wrong value is in SBCL (SIMPLE-TYPE-ERROR). Callers that probe the width of a word
    /// (hyperluminal-mem) catch TYPE-ERROR / SIMPLE-ERROR, not a bare ERROR.</summary>
    private static LispErrorException MemTypeError(string who, LispObject v, LispObject expected, string what)
        => new LispErrorException(new LispTypeError($"{who}: {FormatObject(v, true)} {what}", v, expected));

    /// Coerce a Lisp integer to ulong, accepting the full 0..2^64-1 range.
    internal static ulong ToULong(LispObject v, string who)
    {
        System.Numerics.BigInteger b;
        if (v is Fixnum fx) b = fx.Value;
        else if (v is Bignum bn) b = bn.Value;
        else throw MemTypeError(who, v, Startup.Sym("INTEGER"), "not an integer");
        if (b < 0 || b > ulong.MaxValue)
            throw MemTypeError(who, v, List(Startup.Sym("UNSIGNED-BYTE"), Fixnum.Make(64)), "out of range for unsigned 64-bit");
        return (ulong)b;
    }

    /// Coerce a Lisp integer to long (signed 64-bit).
    internal static long ToLong(LispObject v, string who)
    {
        System.Numerics.BigInteger b;
        if (v is Fixnum fx) return fx.Value;
        else if (v is Bignum bn) b = bn.Value;
        else throw MemTypeError(who, v, Startup.Sym("INTEGER"), "not an integer");
        if (b < long.MinValue || b > long.MaxValue)
            throw MemTypeError(who, v, List(Startup.Sym("SIGNED-BYTE"), Fixnum.Make(64)), "out of range for signed 64-bit");
        return (long)b;
    }

    /// Coerce a Lisp integer to the bits of a 64-bit pointer. A pointer has no
    /// sign of its own, so both spellings of the same bits are accepted: the
    /// signed one (-1) and the unsigned one (2^64-1, a Bignum). The accepted
    /// range is the union -2^63 .. 2^64-1; anything outside is an error, never
    /// a silent truncation.
    internal static long ToPointerBits(LispObject v, string who)
    {
        if (v is Fixnum fx) return fx.Value;
        if (v is not Bignum bn)
            throw new LispErrorException(new LispError($"{who}: not an integer: {v}"));
        var b = bn.Value;
        if (b < long.MinValue || b > ulong.MaxValue)
            throw new LispErrorException(new LispError($"{who}: {b} out of range for a 64-bit pointer"));
        return b > long.MaxValue ? unchecked((long)(ulong)b) : (long)b;
    }

    /// A pointer value as a Lisp integer: always the unsigned spelling, so the
    /// bits 0xFFFFFFFFFFFFFFFF come back as 2^64-1, not -1. Portable code builds
    /// sentinels such as MAP_FAILED or SQLITE_TRANSIENT with
    /// (make-pointer (mod -1 (expt 2 64))) and compares a returned pointer
    /// against them with = or pointer-eq; a signed result never matched.
    /// SBCL's sap-int is unsigned as well.
    internal static LispObject PointerToLisp(IntPtr ip) =>
        IntPtr.Size == 8 ? MakeUnsigned64(unchecked((ulong)ip.ToInt64()))
                         : Fixnum.Make(unchecked((uint)ip.ToInt32()));

    /// Build a non-negative Lisp integer from a raw unsigned 64-bit value.
    internal static LispObject MakeUnsigned64(ulong u) =>
        u <= long.MaxValue ? Fixnum.Make((long)u)
                           : (LispObject)Bignum.MakeInteger(u);

    // (dotnet:mem-read type addr &optional (offset 0)) -> value
    public static LispObject MemRead(LispObject[] args)
    {
        if (args.Length < 2) throw ArgError("dotnet:mem-read", 2, args.Length);
        var typeName = CffiTypeName(args[0]);
        var addr = AddressArg(args[1], "dotnet:mem-read", "pointer");
        var offset = args.Length > 2 ? AddressArg(args[2], "dotnet:mem-read", "offset") : 0;
        var ptr = new IntPtr(addr + offset);
        return typeName switch
        {
            "CHAR" or "INT8" =>
                Fixnum.Make((sbyte)Marshal.ReadByte(ptr)),
            "UNSIGNED_CHAR" or "UINT8" =>
                Fixnum.Make(Marshal.ReadByte(ptr)),
            "SHORT" or "INT16" =>
                Fixnum.Make(Marshal.ReadInt16(ptr)),
            "UNSIGNED_SHORT" or "UINT16" =>
                Fixnum.Make((ushort)Marshal.ReadInt16(ptr)),
            "INT" or "INT32" or "BOOL" or "BOOLEAN" =>
                Fixnum.Make(Marshal.ReadInt32(ptr)),
            "UNSIGNED_INT" or "UINT32" =>
                Fixnum.Make((uint)Marshal.ReadInt32(ptr)),
            "LONG" =>
                CLongSize == 8 ? Fixnum.Make(Marshal.ReadInt64(ptr))
                               : Fixnum.Make(Marshal.ReadInt32(ptr)),
            "UNSIGNED_LONG" or "ULONG" =>
                CLongSize == 8 ? MakeUnsigned64((ulong)Marshal.ReadInt64(ptr))
                               : Fixnum.Make((uint)Marshal.ReadInt32(ptr)),
            "LONG_LONG" or "INT64" =>
                Fixnum.Make(Marshal.ReadInt64(ptr)),
            "UNSIGNED_LONG_LONG" or "UINT64" =>
                MakeUnsigned64((ulong)Marshal.ReadInt64(ptr)),
            // A single-float, not a double: writing 2.5 and reading it back used to
            // change the type of the value, and CFFI's (mem-ref p :float) is
            // specified to give a single. The FFI call path already returns
            // SingleFloat for a :float result.
            "FLOAT" =>
                new SingleFloat(Compat.Int32BitsToSingle(Marshal.ReadInt32(ptr))),
            "DOUBLE" =>
                new DoubleFloat(BitConverter.Int64BitsToDouble(Marshal.ReadInt64(ptr))),
            "POINTER" or "PTR" =>
                PointerToLisp(Marshal.ReadIntPtr(ptr)),
            _ => throw new LispErrorException(new LispError($"dotnet:mem-read: unknown type {typeName}"))
        };
    }

    // (dotnet:mem-write value type addr &optional (offset 0))
    public static LispObject MemWrite(LispObject[] args)
    {
        if (args.Length < 3) throw ArgError("dotnet:mem-write", 3, args.Length);
        var value = args[0];
        var typeName = CffiTypeName(args[1]);
        var addr = AddressArg(args[2], "dotnet:mem-write", "pointer");
        var offset = args.Length > 3 ? AddressArg(args[3], "dotnet:mem-write", "offset") : 0;
        return MemWriteCore(value, typeName, new IntPtr(addr + offset));
    }

    /// An integer written into a 8 / 16 / 32-bit slot: the signed and the unsigned range of the width both pass
    /// (-1 and 255 for a byte, as for a native call argument); anything else is a TYPE-ERROR, not the low bits.
    static long MemSmall(LispObject v, long lo, long hi, int bits)
    {
        if (v is Fixnum f && f.Value >= lo && f.Value <= hi) return f.Value;
        throw MemTypeError("dotnet:mem-write", v, List(Startup.Sym("INTEGER"), Fixnum.Make(lo), Fixnum.Make(hi)),
            v is Fixnum or Bignum ? $"does not fit {bits} bits" : "not an integer");
    }

    static LispObject MemWriteCore(LispObject value, string typeName, IntPtr ptr)
    {
        switch (typeName)
        {
            case "CHAR": case "INT8":
            case "UNSIGNED_CHAR": case "UINT8":
                Marshal.WriteByte(ptr, (byte)MemSmall(value, sbyte.MinValue, byte.MaxValue, 8)); break;
            case "SHORT": case "INT16":
            case "UNSIGNED_SHORT": case "UINT16":
                Marshal.WriteInt16(ptr, (short)MemSmall(value, short.MinValue, ushort.MaxValue, 16)); break;
            case "INT": case "INT32": case "BOOL": case "BOOLEAN":
            case "UNSIGNED_INT": case "UINT32":
                Marshal.WriteInt32(ptr, (int)MemSmall(value, int.MinValue, uint.MaxValue, 32)); break;
            case "LONG":
                if (CLongSize == 8) Marshal.WriteInt64(ptr, ToLong(value, "dotnet:mem-write"));
                else Marshal.WriteInt32(ptr, (int)MemSmall(value, int.MinValue, uint.MaxValue, 32));
                break;
            case "UNSIGNED_LONG": case "ULONG":
                if (CLongSize == 8)
                    Marshal.WriteInt64(ptr, unchecked((long)ToULong(value, "dotnet:mem-write")));
                else Marshal.WriteInt32(ptr, (int)MemSmall(value, int.MinValue, uint.MaxValue, 32));
                break;
            case "LONG_LONG": case "INT64":
                Marshal.WriteInt64(ptr, ToLong(value, "dotnet:mem-write")); break;
            case "UNSIGNED_LONG_LONG": case "UINT64":
                Marshal.WriteInt64(ptr, unchecked((long)ToULong(value, "dotnet:mem-write"))); break;
            case "FLOAT":
                var fv = value is DoubleFloat df2 ? (float)df2.Value :
                         value is SingleFloat sf2 ? sf2.Value :
                         (float)((Fixnum)value).Value;
                Marshal.WriteInt32(ptr, Compat.SingleToInt32Bits(fv));
                break;
            case "DOUBLE":
                var dv = value is DoubleFloat ddf ? ddf.Value :
                         value is SingleFloat sdf ? (double)sdf.Value :
                         (double)((Fixnum)value).Value;
                Marshal.WriteInt64(ptr, BitConverter.DoubleToInt64Bits(dv));
                break;
            case "POINTER": case "PTR":
                Marshal.WriteIntPtr(ptr, new IntPtr(ToPointerBits(value, "dotnet:mem-write"))); break;
            default:
                throw new LispErrorException(new LispError($"dotnet:mem-write: unknown type {typeName}"));
        }
        return value;
    }

    /// The size of C `long' and `unsigned long' in the running process: 4 on
    /// Windows (LLP64, also on 64-bit), the pointer size elsewhere (LP64 on
    /// 64-bit Linux and macOS). Decided at run time, never at build time, as
    /// one build of the runtime and of a fasl serves every OS.
    /// System.Runtime.InteropServices.CLong encodes the same rule, but it is
    /// .NET 6+ and absent from the netstandard2.0 build.
    internal static readonly int CLongSize = Compat.IsWindows() ? 4 : IntPtr.Size;

    static readonly Dictionary<string, int> _typeSizes = new()
    {
        ["CHAR"] = 1, ["INT8"] = 1,
        ["UNSIGNED_CHAR"] = 1, ["UINT8"] = 1,
        ["SHORT"] = 2, ["INT16"] = 2,
        ["UNSIGNED_SHORT"] = 2, ["UINT16"] = 2,
        ["INT"] = 4, ["INT32"] = 4,
        ["UNSIGNED_INT"] = 4, ["UINT32"] = 4,
        // C long: 32-bit on Windows even on x64, 64-bit on LP64 Unix.
        ["LONG"] = CLongSize, ["UNSIGNED_LONG"] = CLongSize, ["ULONG"] = CLongSize,
        ["LONG_LONG"] = 8, ["INT64"] = 8,
        ["UNSIGNED_LONG_LONG"] = 8, ["UINT64"] = 8,
        ["FLOAT"] = 4, ["DOUBLE"] = 8,
        // pointer = 8 on x64
        ["POINTER"] = IntPtr.Size, ["PTR"] = IntPtr.Size,
        ["VOID"] = 0,
        ["BOOL"] = 4, ["BOOLEAN"] = 4,
    };

    // (dotnet:type-size type-keyword) -> integer
    public static LispObject TypeSize(LispObject[] args)
    {
        if (args.Length < 1) throw ArgError("dotnet:type-size", 1, args.Length);
        var name = CffiTypeName(args[0]);
        if (_typeSizes.TryGetValue(name, out int sz)) return Fixnum.Make(sz);
        throw new LispErrorException(new LispError($"dotnet:type-size: unknown type {name}"));
    }

    // (dotnet:type-align type-keyword) -> integer
    // On x64 Windows, alignment equals size for primitive types (max 8).
    public static LispObject TypeAlign(LispObject[] args)
    {
        if (args.Length < 1) throw ArgError("dotnet:type-align", 1, args.Length);
        var name = CffiTypeName(args[0]);
        if (_typeSizes.TryGetValue(name, out int sz))
            return Fixnum.Make(sz == 0 ? 1 : sz);
        throw new LispErrorException(new LispError($"dotnet:type-align: unknown type {name}"));
    }

    static readonly Dictionary<string, IntPtr> _cffiLibHandles = new();
    static readonly Dictionary<IntPtr, string> _cffiHandleToPaths = new();

    // (dotnet:load-library path) -> handle (integer)
    public static LispObject LoadLibrary(LispObject[] args)
    {
        if (args.Length < 1) throw ArgError("dotnet:load-library", 1, args.Length);
        var path = args[0] is LispString ls ? ls.Value :
                   args[0] is LispVector lv && lv.IsCharVector ? lv.ToCharString() :
                   throw new LispErrorException(new LispTypeError(
                       "dotnet:load-library: path must be a string", args[0], Startup.Sym("STRING")));
        lock (_cffiLibHandles)
        {
            if (_cffiLibHandles.TryGetValue(path, out var h)) return Fixnum.Make(h.ToInt64());
            h = NativeLibrary.Load(path);
            _cffiLibHandles[path] = h;
            _cffiHandleToPaths[h] = path;
            return Fixnum.Make(h.ToInt64());
        }
    }

    // (dotnet:free-library handle)
    public static LispObject FreeLibrary(LispObject[] args)
    {
        if (args.Length < 1) throw ArgError("dotnet:free-library", 1, args.Length);
        var h = new IntPtr(((Fixnum)args[0]).Value);
        lock (_cffiLibHandles)
        {
            if (_cffiHandleToPaths.TryGetValue(h, out var path))
            {
                _cffiLibHandles.Remove(path);
                _cffiHandleToPaths.Remove(h);
            }
        }
        NativeLibrary.Free(h);
        return Nil.Instance;
    }

    // (dotnet:find-symbol func-name handle) -> address or NIL
    public static LispObject FindSymbolInLib(LispObject[] args)
    {
        if (args.Length < 2) throw ArgError("dotnet:find-symbol", 2, args.Length);
        var name = args[0] is LispString ls ? ls.Value :
                   args[0] is LispVector lv && lv.IsCharVector ? lv.ToCharString() :
                   throw new LispErrorException(new LispTypeError(
                       "dotnet:find-symbol: name must be a string", args[0], Startup.Sym("STRING")));
        var handle = new IntPtr(((Fixnum)args[1]).Value);
        if (NativeLibrary.TryGetExport(handle, name, out var ptr))
            return PointerToLisp(ptr);
        return Nil.Instance;
    }

    // (dotnet:find-symbol-any func-name) -> address or NIL: searches all loaded libraries
    public static LispObject FindSymbolAny(LispObject[] args)
    {
        if (args.Length < 1) throw ArgError("dotnet:find-symbol-any", 1, args.Length);
        var name = args[0] is LispString ls ? ls.Value :
                   args[0] is LispVector lv && lv.IsCharVector ? lv.ToCharString() :
                   throw new LispErrorException(new LispTypeError(
                       "dotnet:find-symbol-any: name must be a string", args[0], Startup.Sym("STRING")));
        lock (_cffiLibHandles)
        {
            foreach (var h in _cffiLibHandles.Values)
            {
                if (NativeLibrary.TryGetExport(h, name, out var ptr))
                    return PointerToLisp(ptr);
            }
        }
        // Then the process itself, as C's dlsym(RTLD_DEFAULT, name) or SBCL's
        // foreign symbol lookup would: on Unix the main program handle reaches
        // every library already loaded with global scope, the C library among
        // them, so clock_gettime or strlen resolve with no LOAD-FOREIGN-LIBRARY.
        if (NativeLibrary.TryGetExport(MainProgramHandle, name, out var own))
            return PointerToLisp(own);
        // On Windows the main module exports nothing useful; kernel32 and the
        // C runtime are separate modules, so look through every loaded one.
        if (Compat.IsWindows())
        {
            using var self = System.Diagnostics.Process.GetCurrentProcess();
            foreach (System.Diagnostics.ProcessModule m in self.Modules)
            {
                if (NativeLibrary.TryGetExport(m.BaseAddress, name, out var p))
                    return PointerToLisp(p);
            }
        }
        return Nil.Instance;
    }

    static IntPtr _mainProgramHandle;
    static IntPtr MainProgramHandle
    {
        get
        {
            if (_mainProgramHandle == IntPtr.Zero)
                _mainProgramHandle = NativeLibrary.GetMainProgramHandle();
            return _mainProgramHandle;
        }
    }

    // (dotnet:library-path handle) -> string path or NIL
    public static LispObject LibraryPath(LispObject[] args)
    {
        if (args.Length < 1) throw ArgError("dotnet:library-path", 1, args.Length);
        var h = new IntPtr(((Fixnum)args[0]).Value);
        lock (_cffiLibHandles)
        {
            if (_cffiHandleToPaths.TryGetValue(h, out var path))
                return new LispString(path);
        }
        return Nil.Instance;
    }

    // (dotnet:%ffi-call-ptr func-ptr arg-types ret-type &rest args)
    // Like %ffi-call but takes an IntPtr function pointer instead of dll+func name.
    public static LispObject FfiCallPtr(LispObject[] args)
    {
        if (args.Length < 3)
            throw new LispErrorException(new LispProgramError(
                "dotnet:%ffi-call-ptr: requires at least func-ptr, arg-types, ret-type"));
        var funcPtr = new IntPtr(AddressArg(args[0], "dotnet:%ffi-call-ptr", "function pointer"));
        var argTypesList = args[1];
        var retType = args[2];
#if DOTCL_EMIT
        Emitter.CilAssembler.EnsureEmitAllowed("native FFI call");
        if (NativeFFI.TryCallPtrFast(funcPtr, argTypesList, retType, args, 3) is { } fast) return fast;
#endif
        var nativeArgs = new LispObject[args.Length - 3];
        Array.Copy(args, 3, nativeArgs, 0, nativeArgs.Length);
#if DOTCL_EMIT
        return NativeFFI.CallPtr(funcPtr, argTypesList, retType, nativeArgs);
#else
        throw new LispErrorException(new LispProgramError(
            "dotnet:%ffi-call-ptr: native FFI requires the emitting runtime (not available on this build)"));
#endif
    }

    /// <summary>A pointer or byte offset argument, as an integer. Casting straight
    /// to Fixnum reported a mistaken argument order as "Unable to cast object of
    /// type 'DotCL.LispString' to type 'DotCL.Fixnum'", which names neither the
    /// function nor the parameter -- and the argument order is easy to get wrong
    /// here, since TYPE comes first.</summary>
    static long AddressArg(LispObject arg, string fn, string what)
    {
        if (arg is Fixnum fx) return fx.Value;
        // Same union as a :pointer value: -1 and 2^64-1 name the same address.
        if (arg is Bignum) return Runtime.ToPointerBits(arg, fn);
        if (arg is Nil) return 0;
        throw new LispErrorException(new LispTypeError(
            $"{fn}: {what} must be an address (integer), got {arg}", arg, Startup.Sym("INTEGER")));
    }

    // --- Pinned vectors (static-vectors support) ---
    // A pinned vector is an ordinary specialized Lisp vector whose backing .NET
    // array does not move, so its address can be handed to foreign code. On
    // .NET 5+ the array lives on the pinned object heap and is reclaimed by the
    // GC like any other once unreachable; on netstandard2.0 it is pinned with a
    // GCHandle, which roots it until DOTCL:UNPIN-VECTOR.

    sealed class PinnedStorage
    {
        public readonly Array Storage;
        public GCHandle Handle;
        public PinnedStorage(Array storage, GCHandle handle) { Storage = storage; Handle = handle; }
    }

    static readonly System.Runtime.CompilerServices.ConditionalWeakTable<LispVector, PinnedStorage>
        _pinnedVectors = new();

    /// Byte width of one element of a numeric storage array type, or 0 for a
    /// type foreign code has no fixed-width counterpart for (char[]).
    static int StorageElementWidth(Type t) =>
        t == typeof(byte[]) || t == typeof(sbyte[]) ? 1
        : t == typeof(ushort[]) || t == typeof(short[]) ? 2
        : t == typeof(int[]) || t == typeof(uint[]) || t == typeof(float[]) ? 4
        : t == typeof(long[]) || t == typeof(ulong[]) || t == typeof(double[]) ? 8
        : 0;

    /// The byte width foreign code expects for an element type name, or 0 when
    /// the type has no fixed-width foreign counterpart.
    static int ForeignElementWidth(string et)
    {
        if (et == "SINGLE-FLOAT") return 4;
        if (et == "DOUBLE-FLOAT") return 8;
        int bits = et == "FIXNUM" ? 64 : 0;
        if (et.StartsWith("UNSIGNED-BYTE-", StringComparison.Ordinal))
            int.TryParse(et.Substring("UNSIGNED-BYTE-".Length), System.Globalization.NumberStyles.Integer, System.Globalization.CultureInfo.InvariantCulture, out bits);
        else if (et.StartsWith("SIGNED-BYTE-", StringComparison.Ordinal))
            int.TryParse(et.Substring("SIGNED-BYTE-".Length), System.Globalization.NumberStyles.Integer, System.Globalization.CultureInfo.InvariantCulture, out bits);
        if (bits < 1 || bits > 64) return 0;
        return bits <= 8 ? 1 : bits <= 16 ? 2 : bits <= 32 ? 4 : 8;
    }

#if NET5_0_OR_GREATER
    static T[] AllocPinnedArray<T>(int n) => GC.AllocateArray<T>(n, pinned: true);
#endif

    static Array AllocPinned(Type t, int n, out GCHandle handle)
    {
#if NET5_0_OR_GREATER
        handle = default;
        if (t == typeof(byte[])) return AllocPinnedArray<byte>(n);
        if (t == typeof(sbyte[])) return AllocPinnedArray<sbyte>(n);
        if (t == typeof(ushort[])) return AllocPinnedArray<ushort>(n);
        if (t == typeof(short[])) return AllocPinnedArray<short>(n);
        if (t == typeof(int[])) return AllocPinnedArray<int>(n);
        if (t == typeof(uint[])) return AllocPinnedArray<uint>(n);
        if (t == typeof(long[])) return AllocPinnedArray<long>(n);
        if (t == typeof(ulong[])) return AllocPinnedArray<ulong>(n);
        if (t == typeof(float[])) return AllocPinnedArray<float>(n);
        return AllocPinnedArray<double>(n);
#else
        var a = Array.CreateInstance(t.GetElementType()!, n);
        handle = GCHandle.Alloc(a, GCHandleType.Pinned);
        return a;
#endif
    }

    static long PinnedAddr(Array a) => (long)Marshal.UnsafeAddrOfPinnedArrayElement(a, 0);

    static void ReleasePin(GCHandle h) { if (h.IsAllocated) h.Free(); }

    /// <summary>A pinned array whose element 0 sits at a multiple of ALIGN bytes.
    /// The runtime picks where a pinned array goes, so this steers it: a throwaway
    /// array of the right size is allocated first so that the real one lands where
    /// its first element is aligned (objects are laid out one after another: sync
    /// block, method table, length, then the elements), and the result is checked,
    /// never assumed. A misprediction costs one array and another try; if the
    /// layout stops being predictable the loop falls back to plain retries.</summary>
    static Array AllocPinnedAligned(Type t, int n, int align, out GCHandle handle)
    {
        const long Header = 24;   // sync block + method table + length: element 0 is this far into the object
        int width = StorageElementWidth(t);
        const int LargeFiller = 90000;   // above the size at which the heap treats an object as large
        bool large = Header + (long)n * width >= 80000;
        if (n == 0 || align <= 8)
        {
            var one = AllocPinned(t, n, out handle);
            if (n == 0 || PinnedAddr(one) % align == 0) return one;
            ReleasePin(handle);
        }
        // Every try measures where the heap is now (a throwaway empty array: the next object starts
        // right after it), pads up to the wanted address with a second throwaway, and allocates the
        // real array. Another thread allocating in between, or a layout that is not what is assumed
        // here, makes a try miss; the next try measures again. After the first 64 tries the padding
        // is chosen at random, which does not depend on the measurement being right.
        var rng = new Random(unchecked(Environment.TickCount * 31 + n));
        for (int attempt = 0; attempt < 4096; attempt++)
        {
            int probeLen = large ? LargeFiller : 0;
            var probe = AllocPinned(typeof(byte[]), probeLen, out var ph);
            long end = PinnedAddr(probe) - Header + ((Header + probeLen + 7) & ~7L);
            ReleasePin(ph);
            long z = (((-(end + Header)) % align) + align) % align;
            if (attempt >= 64) z = rng.Next(0, align / 8 + 1) * 8L;
            while (z < (large ? LargeFiller + Header : Header)) z += align;
            AllocPinned(typeof(byte[]), (int)(z - Header), out var sh);   // spacer
            ReleasePin(sh);
            var a = AllocPinned(t, n, out handle);
            if (PinnedAddr(a) % align == 0) return a;
            ReleasePin(handle);
        }
        throw new LispErrorException(new LispError(
            $"DOTCL:MAKE-PINNED-VECTOR: could not place a vector of {n} elements at an alignment of {align} bytes"));
    }

    // (dotcl:make-pinned-vector length element-type &key alignment) -> vector
    public static LispObject MakePinnedVector(LispObject[] args)
    {
        const string fn = "DOTCL:MAKE-PINNED-VECTOR";
        int alignment = 1;
        if (args.Length > 2)
        {
            // The argument-count guard has already checked the keyword part (even length, only
            // :ALIGNMENT unless :ALLOW-OTHER-KEYS is true); the leftmost :ALIGNMENT wins.
            for (int i = 2; i + 1 < args.Length; i += 2)
            {
                if (args[i] is not Symbol { Name: "ALIGNMENT" }) continue;
                if (args[i + 1] is not Fixnum al || al.Value < 1 || al.Value > 65536 || (al.Value & (al.Value - 1)) != 0)
                    throw new LispErrorException(new LispTypeError(
                        $"{fn}: alignment must be a power of two from 1 to 65536, got {args[i + 1]}", args[i + 1], Startup.Sym("FIXNUM")));
                alignment = (int)al.Value;
                break;
            }
        }
        if (args[0] is not Fixnum lenFx || lenFx.Value < 0 || lenFx.Value > int.MaxValue)
            throw new LispErrorException(new LispTypeError(
                $"{fn}: length must be a non-negative fixnum, got {args[0]}", args[0], Startup.Sym("FIXNUM")));
        string et = ParseElementTypeName(args[1]);
        var storageType = LispVector.StorageTypeFor(et, foreignWidth: true);
        int width = storageType == null ? 0 : StorageElementWidth(storageType);
        if (width == 0 || width != ForeignElementWidth(et))
            throw new LispErrorException(new LispError(
                $"{fn}: element type {args[1]} has no fixed-width storage. Supported: "
                + "(unsigned-byte N) and (signed-byte N) for N up to 64, "
                + "single-float and double-float."));
        GCHandle handle;
        var storage = alignment == 1
            ? AllocPinned(storageType!, (int)lenFx.Value, out handle)
            : AllocPinnedAligned(storageType!, (int)lenFx.Value, alignment, out handle);
        var v = LispVector.WithNumStorage(et, storage, foreignWidth: true);
        _pinnedVectors.Add(v, new PinnedStorage(storage, handle));
        return v;
    }

    // (dotcl:pinned-vector-address vector) -> integer address of element 0
    public static LispObject PinnedVectorAddress(LispObject[] args)
    {
        const string fn = "DOTCL:PINNED-VECTOR-ADDRESS";
        if (args.Length != 1) throw ArgError(fn, 1, args.Length);
        if (args[0] is not LispVector v || !_pinnedVectors.TryGetValue(v, out var ps))
            throw new LispErrorException(new LispTypeError(
                $"{fn}: {args[0]} is not a pinned vector (made by DOTCL:MAKE-PINNED-VECTOR and not unpinned)",
                args[0], Startup.Sym("VECTOR")));
        // ADJUST-ARRAY can give the vector new storage; that storage is not pinned.
        if (!ReferenceEquals(v._numData, ps.Storage))
            throw new LispErrorException(new LispError(
                $"{fn}: the storage of {args[0]} was replaced (ADJUST-ARRAY?) and is no longer pinned"));
        return PointerToLisp(Marshal.UnsafeAddrOfPinnedArrayElement(ps.Storage, 0));
    }

    // (dotcl:pinned-vector-p object) -> T if OBJECT is a pinned vector whose
    // storage is still the pinned one, else NIL. Never signals.
    public static LispObject PinnedVectorP(LispObject[] args)
    {
        if (args.Length != 1) throw ArgError("DOTCL:PINNED-VECTOR-P", 1, args.Length);
        return args[0] is LispVector v && _pinnedVectors.TryGetValue(v, out var ps)
               && ReferenceEquals(v._numData, ps.Storage)
            ? T.Instance : Nil.Instance;
    }

    // (dotcl:unpin-vector vector) -> T if VECTOR was pinned, else NIL
    public static LispObject UnpinVector(LispObject[] args)
    {
        if (args.Length != 1) throw ArgError("DOTCL:UNPIN-VECTOR", 1, args.Length);
        if (args[0] is not LispVector v || !_pinnedVectors.TryGetValue(v, out var ps))
            return Nil.Instance;
        _pinnedVectors.Remove(v);
        if (ps.Handle.IsAllocated) ps.Handle.Free();
        return T.Instance;
    }

    static LispErrorException ArgError(string fn, int expected, int got) =>
        new(new LispProgramError($"{fn}: expected {expected} args, got {got}"));
}

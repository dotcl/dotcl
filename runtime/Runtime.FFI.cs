namespace DotCL;

using System.Reflection;
using System.Reflection.Emit;
using DotCL.Emitter;
using System.Runtime.InteropServices;

/// <summary>
/// Dynamic native FFI via NativeLibrary + DynamicMethod + calli.
/// Supports (dotcl::%ffi-call dll func arg-types ret-type &rest args).
/// </summary>
internal static class NativeFFI
{
    // Cache: (dll, func, sigKey) -> DynamicMethod
    static readonly Dictionary<(string, string, string), DynamicMethod> _methodCache = new();
    // Cache: dll name -> library handle
    static readonly Dictionary<string, IntPtr> _libCache = new();

    static IntPtr LoadLib(string dll)
    {
        lock (_libCache)
        {
            if (_libCache.TryGetValue(dll, out var h)) return h;
            h = NativeLibrary.Load(dll);
            _libCache[dll] = h;
            return h;
        }
    }

    /// Map a Lisp keyword/symbol to a .NET type.
    static Type KeyToType(LispObject key)
    {
        var name = (key is Symbol sym ? sym.Name :
                    key is LispString s ? s.Value :
                    key.ToString() ?? "").ToUpperInvariant();
        return name switch
        {
            "POINTER" or "PTR" or ":POINTER" or ":PTR" => typeof(IntPtr),
            "INT" or "INT32" or ":INT" or ":INT32" => typeof(int),
            "UINT" or "UINT32" or ":UINT" or ":UINT32" => typeof(uint),
            "INT8" or ":INT8" => typeof(sbyte),
            "UINT8" or ":UINT8" or "CHAR" or ":CHAR" => typeof(byte),
            "INT16" or "SHORT" or ":INT16" or ":SHORT" => typeof(short),
            "UINT16" or "USHORT" or ":UINT16" or ":USHORT" => typeof(ushort),
            "INT64" or ":INT64" => typeof(long),
            "UINT64" or ":UINT64" => typeof(ulong),
            // C long follows the running OS: 32-bit on Windows, 64-bit on LP64.
            "LONG" or ":LONG" => Runtime.CLongSize == 8 ? typeof(long) : typeof(int),
            "ULONG" or ":ULONG" or "UNSIGNED-LONG" or ":UNSIGNED-LONG" or "UNSIGNED_LONG" =>
                Runtime.CLongSize == 8 ? typeof(ulong) : typeof(uint),
            "FLOAT" or ":FLOAT" => typeof(float),
            "DOUBLE" or ":DOUBLE" => typeof(double),
            "BOOL" or "BOOLEAN" or ":BOOL" or ":BOOLEAN" => typeof(int), // Win32 BOOL = int
            "VOID" or ":VOID" => typeof(void),
            "STRING" or ":STRING" or "LPCSTR" or ":LPCSTR" => typeof(IntPtr), // manual marshaling
            _ => throw new LispErrorException(new LispError($"dotnet:ffi: unknown type keyword: {name}"))
        };
    }

    static bool IsVoidType(Type t) => t == typeof(void);

    /// <summary>V when it is in [LO, HI] -- the signed and the unsigned range of the declared width, so that -1 and
    /// 4294967295 both pass for a 32-bit parameter as they do in C -- else a Lisp error that names the value and the
    /// type. A value outside both used to be cut to the low bits and passed (abs(2^40) was abs(0)).</summary>
    static long FitsWidth(long v, long lo, long hi, string type)
    {
        if (v < lo || v > hi)
            throw new LispErrorException(new LispError(
                $"dotnet:ffi: the integer {v} does not fit {type} (it takes {lo} to {hi})"));
        return v;
    }

    static LispErrorException IntegerArgTypeError(LispObject arg, string spec, int bits, bool signed)
    {
        LispObject ty = new Cons(Startup.Sym(signed ? "SIGNED-BYTE" : "UNSIGNED-BYTE"), new Cons(Fixnum.Make(bits), Nil.Instance));
        return new LispErrorException(new LispTypeError(
            $"dotnet:ffi: the value {(arg is Nil ? "NIL" : arg is T ? "T" : arg.ToString())} is not of type ({(signed ? "SIGNED-BYTE" : "UNSIGNED-BYTE")} {bits}) for a {spec} argument",
            arg, ty));
    }

    /// <summary>ARG as the value of a native parameter of TARGETTYPE. STRICT (a call argument that is not
    /// declared :bool) refuses NIL and T for an integer parameter, as a type error, the way an
    /// implementation with a typed foreign call does: NIL used to become 0 (a descriptor of 0 is stdin).
    /// A callback result is converted with STRICT false, where NIL for 0 stays.</summary>
    static object? ConvertArg(LispObject arg, Type targetType, bool strict = false)
    {
        if (targetType == typeof(IntPtr))
        {
            // 2^63..2^64-1 arrive as Bignum; they are the same pointer bits as
            // their negative spelling (e.g. SQLITE_TRANSIENT, (mod -1 (expt 2 64))).
            if (arg is Fixnum or Bignum) return new IntPtr(Runtime.ToPointerBits(arg, "dotnet:ffi"));
            if (arg is LispDotNetObject dno && dno.Value is IntPtr ip) return ip;
            if (arg is Nil) return IntPtr.Zero;
            if (arg is LispString ls)
                return TempString(ls.Value);
            if (arg is LispVector v && v.IsCharVector)
                return TempString(v.ToCharString());
            throw new LispErrorException(new LispError(
                $"dotnet:ffi: cannot convert {arg} to :ptr"));
        }
        if (targetType == typeof(bool) || targetType == typeof(int))
        {
            if (arg is Fixnum fx) return (int)FitsWidth(fx.Value, int.MinValue, uint.MaxValue, ":int32");
            if (strict && arg is Nil or T && targetType == typeof(int)) throw IntegerArgTypeError(arg, ":int", 32, true);
            if (arg is Nil) return 0;
            if (arg is T) return 1;
            throw new LispErrorException(new LispError(
                $"dotnet:ffi: cannot convert {arg} to :int32/:bool"));
        }
        if (targetType == typeof(uint))
        {
            if (arg is Fixnum fx) return (uint)FitsWidth(fx.Value, int.MinValue, uint.MaxValue, ":uint32");
            if (strict && arg is Nil or T) throw IntegerArgTypeError(arg, ":uint", 32, false);
            if (arg is Nil) return 0u;
            throw new LispErrorException(new LispError(
                $"dotnet:ffi: cannot convert {arg} to :uint32"));
        }
        if (targetType == typeof(long))
        {
            if (strict && arg is Nil or T) throw IntegerArgTypeError(arg, ":long", 64, true);
            if (arg is Nil) return 0L;
            if (arg is Fixnum or Bignum) return Runtime.ToLong(arg, "dotnet:ffi");
            throw new LispErrorException(new LispError(
                $"dotnet:ffi: cannot convert {arg} to :int64"));
        }
        if (targetType == typeof(ulong))
        {
            if (strict && arg is Nil or T) throw IntegerArgTypeError(arg, ":ulong", 64, false);
            if (arg is Nil) return 0UL;
            // 2^63..2^64-1 arrive as Bignum
            if (arg is Fixnum or Bignum) return Runtime.ToULong(arg, "dotnet:ffi");
            throw new LispErrorException(new LispError(
                $"dotnet:ffi: cannot convert {arg} to :uint64"));
        }
        // Any real converts, not just the float types and fixnums: a ratio or a
        // bignum is an ordinary result of Lisp arithmetic ((/ 1 3), (expt 2 70)),
        // and refusing it made the caller coerce by hand for no reason.
        if (targetType == typeof(float))
        {
            if (arg is DoubleFloat df) return (float)df.Value;
            if (arg is SingleFloat sf) return sf.Value;
            if (arg is Fixnum fx) return (float)fx.Value;
            if (arg is Bignum or Ratio) return (float)Arithmetic.ToDouble((Number)arg);
            throw new LispErrorException(new LispError(
                $"dotnet:ffi: cannot convert {arg} to :float"));
        }
        if (targetType == typeof(double))
        {
            if (arg is DoubleFloat df) return df.Value;
            if (arg is SingleFloat sf) return (double)sf.Value;
            if (arg is Fixnum fx) return (double)fx.Value;
            if (arg is Bignum or Ratio) return Arithmetic.ToDouble((Number)arg);
            throw new LispErrorException(new LispError(
                $"dotnet:ffi: cannot convert {arg} to :double"));
        }
        if (targetType == typeof(short))
        {
            if (arg is Fixnum fx) return (short)FitsWidth(fx.Value, short.MinValue, ushort.MaxValue, ":int16");
            throw new LispErrorException(new LispError(
                $"dotnet:ffi: cannot convert {arg} to :int16"));
        }
        if (targetType == typeof(ushort))
        {
            if (arg is Fixnum fx) return (ushort)FitsWidth(fx.Value, short.MinValue, ushort.MaxValue, ":uint16");
            throw new LispErrorException(new LispError(
                $"dotnet:ffi: cannot convert {arg} to :uint16"));
        }
        if (targetType == typeof(sbyte))
        {
            if (arg is Fixnum fx) return (sbyte)FitsWidth(fx.Value, sbyte.MinValue, byte.MaxValue, ":int8");
            throw new LispErrorException(new LispError(
                $"dotnet:ffi: cannot convert {arg} to :int8"));
        }
        if (targetType == typeof(byte))
        {
            if (arg is Fixnum fx) return (byte)FitsWidth(fx.Value, sbyte.MinValue, byte.MaxValue, ":uint8");
            throw new LispErrorException(new LispError(
                $"dotnet:ffi: cannot convert {arg} to :uint8"));
        }
        throw new LispErrorException(new LispError(
            $"dotnet:ffi: unsupported target type {targetType.Name}"));
    }

    static LispObject ConvertReturn(object? result, Type retType)
    {
        if (IsVoidType(retType) || result == null) return Nil.Instance;
        return result switch
        {
            IntPtr ip => Runtime.PointerToLisp(ip),
            int i => Fixnum.Make(i),
            uint u => Fixnum.Make((long)u),
            long l => Fixnum.Make(l),
            ulong ul => Runtime.MakeUnsigned64(ul),
            short s => Fixnum.Make(s),
            ushort us => Fixnum.Make(us),
            sbyte sb => Fixnum.Make(sb),
            byte b => Fixnum.Make(b),
            float f => new SingleFloat(f),   // binary32; see DotNetToLisp
            double d => new DoubleFloat(d),
            bool bv => bv ? T.Instance : Nil.Instance,
            _ => Runtime.DotNetToLisp(result)
        };
    }

    /// <summary>
    /// Parse an :args list into CLR types, honouring a :VARARGS marker that says
    /// where the variadic part begins -- what libffi needs ffi_prep_cif_var for.
    /// Without it every argument looked fixed, and a variadic float never
    /// arrived: on ARM64 the fixed and the variadic calling conventions put
    /// floats in different places.
    /// </summary>
    static (List<Type> Types, int FixedCount, ulong BoolMask) ParseArgTypes(LispObject argTypesList)
    {
        var types = new List<Type>();
        int fixedCount = -1;
        ulong boolMask = 0;
        for (var cur = argTypesList; cur is Cons c; cur = c.Cdr)
        {
            if (IsVarargsMarker(c.Car))
            {
                if (fixedCount >= 0)
                    throw new LispErrorException(new LispError(
                        "dotnet:ffi: :varargs may appear only once in the argument type list"));
                fixedCount = types.Count;
                continue;
            }
            if (types.Count < 64 && IsBoolKey(c.Car)) boolMask |= 1UL << types.Count;
            types.Add(KeyToType(c.Car));
        }
        return (types, fixedCount < 0 ? types.Count : fixedCount, boolMask);
    }

    /// <summary>A :bool / :boolean argument key: it takes T and NIL as 1 and 0, where an integer parameter does not.</summary>
    static bool IsBoolKey(LispObject key)
    {
        var name = (key is Symbol sym ? sym.Name : key is LispString s ? s.Value : "").ToUpperInvariant();
        return name is "BOOL" or "BOOLEAN" or ":BOOL" or ":BOOLEAN";
    }

    static bool IsVarargsMarker(LispObject o)
    {
        var name = o is Symbol s ? s.Name : o is LispString ls ? ls.Value : null;
        if (name == null) return false;
        name = name.TrimStart(':').ToUpperInvariant();
        return name == "VARARGS" || name == "...";
    }

    /// <summary>
    /// The CLR type to give an argument in the variadic part.
    ///
    /// C promotes a variadic float to double everywhere. On Windows the variadic
    /// callee reads its arguments from the general-purpose registers (spilled to
    /// the home area on x64) and the stack -- never from xmm0-3 / v0-v7 -- so a
    /// double declared as such is written where the callee never looks, and
    /// sprintf("%.0f", x) printed 0. Declaring it as a 64-bit integer (and passing
    /// the double's bit pattern) puts it exactly where the variadic callee reads.
    ///
    /// Not applied elsewhere: System V x64 passes variadic floats in the SSE
    /// registers the ordinary convention already uses, and ARM64 macOS puts the
    /// whole variadic part on the stack, which PlanCall handles separately.
    /// </summary>
    static bool VariadicFloatsAsIntegerBits => Compat.IsWindows();

    /// <summary>
    /// Apple's ARM64 ABI passes the whole variadic part on the stack, each
    /// argument in its own 8-byte slot, while a CALLI can only describe the
    /// ordinary (non-variadic) convention, which fills x0-x7 and v0-v7 first.
    /// The two agree once the registers are used up: the call is made with
    /// dummy arguments that fill the remaining general-purpose and FP argument
    /// registers after the fixed part, and every variadic argument is declared
    /// as a 64-bit integer (a double travels as its bit pattern). The ordinary
    /// convention then lays the variadic part out on the stack in 8-byte slots,
    /// in order, which is exactly where the variadic callee reads it.
    /// </summary>
    static bool AppleArm64Variadic =>
        Compat.IsMacOS()
        && System.Runtime.InteropServices.RuntimeInformation.ProcessArchitecture
           == System.Runtime.InteropServices.Architecture.Arm64;

    const int Arm64ArgRegs = 8;

    /// <summary>x86-64 System V: a variadic callee takes AL as the number of vector
    /// registers used, and a CALLI cannot set it, so the call goes through a
    /// thunk that sets EAX and jumps to the target.</summary>
    static bool SysVX64Variadic =>
        (Compat.IsLinux() || Compat.IsMacOS())
        && System.Runtime.InteropServices.RuntimeInformation.ProcessArchitecture
           == System.Runtime.InteropServices.Architecture.X64;

    static readonly Dictionary<(IntPtr, int), IntPtr> _alThunks = new();

    [DllImport("libc", EntryPoint = "mmap", SetLastError = true)]
    static extern IntPtr Mmap(IntPtr addr, UIntPtr len, int prot, int flags, int fd, IntPtr off);
    [DllImport("libc", EntryPoint = "mprotect", SetLastError = true)]
    static extern int Mprotect(IntPtr addr, UIntPtr len, int prot);

    static IntPtr SetAlThunk(IntPtr target, int al)
    {
        lock (_alThunks)
        {
            if (_alThunks.TryGetValue((target, al), out var t)) return t;
            const int PROT_READ = 1, PROT_WRITE = 2, PROT_EXEC = 4, MAP_PRIVATE = 2;
            int mapAnon = Compat.IsMacOS() ? 0x1000 : 0x20;
            var len = (UIntPtr)4096;
            var page = Mmap(IntPtr.Zero, len, PROT_READ | PROT_WRITE, MAP_PRIVATE | mapAnon, -1, IntPtr.Zero);
            if (page == new IntPtr(-1))
                throw new LispErrorException(new LispError(
                    $"dotnet:ffi: mmap for a variadic call thunk failed (errno {Marshal.GetLastWin32Error()})"));
            var code = new byte[18];
            code[0] = 0x49; code[1] = 0xBB;                      // mov r11, imm64
            BitConverter.GetBytes(target.ToInt64()).CopyTo(code, 2);
            code[10] = 0xB8;                                     // mov eax, imm32
            BitConverter.GetBytes(al).CopyTo(code, 11);
            code[15] = 0x41; code[16] = 0xFF; code[17] = 0xE3;   // jmp r11
            Marshal.Copy(code, 0, page, code.Length);
            if (Mprotect(page, len, PROT_READ | PROT_EXEC) != 0)
                throw new LispErrorException(new LispError(
                    $"dotnet:ffi: mprotect for a variadic call thunk failed (errno {Marshal.GetLastWin32Error()})"));
            _alThunks[(target, al)] = page;
            return page;
        }
    }

    /// <summary>The call shape: CLR types the calli is made with, and how many
    /// register-filling dummies sit between the fixed and the variadic part.</summary>
    sealed class CallPlan
    {
        public List<Type> CallTypes = null!;
        public int PadGp, PadFp;
        public bool StackSlots;   // variadic part passed as 8-byte integer slots
        public int SysVAl = -1;   // >= 0: call through SetAlThunk with this AL
    }

    static bool IsFpType(Type t) => t == typeof(float) || t == typeof(double);

    static CallPlan PlanCall(List<Type> argTypes, int fixedCount, string who)
    {
        var plan = new CallPlan();
        if (AppleArm64Variadic && fixedCount < argTypes.Count)
        {
            int gp = 0, fp = 0;
            for (int i = 0; i < fixedCount; i++)
                if (IsFpType(argTypes[i])) fp++; else gp++;
            if (gp > Arm64ArgRegs || fp > Arm64ArgRegs)
                throw new LispErrorException(new LispError(
                    $"{who}: a variadic call whose fixed part does not fit in the argument registers is not supported on Apple ARM64"));
            plan.StackSlots = true;
            plan.PadGp = Arm64ArgRegs - gp;
            plan.PadFp = Arm64ArgRegs - fp;
            var ct = new List<Type>(argTypes.Take(fixedCount));
            for (int i = 0; i < plan.PadGp; i++) ct.Add(typeof(long));
            for (int i = 0; i < plan.PadFp; i++) ct.Add(typeof(double));
            for (int i = fixedCount; i < argTypes.Count; i++) ct.Add(typeof(long));
            plan.CallTypes = ct;
            return plan;
        }
        plan.CallTypes = argTypes.Select((t, i) => i < fixedCount ? t : VariadicCallType(t)).ToList();
        if (SysVX64Variadic && fixedCount < argTypes.Count)
            plan.SysVAl = Math.Min(argTypes.Count(IsFpType), 8);
        return plan;
    }

    static object?[] BuildInvokeArgs(IntPtr funcPtr, List<Type> argTypes, int fixedCount,
                                     CallPlan plan, LispObject[] nativeArgs, ulong boolMask = 0)
    {
        var invokeArgs = new object?[plan.CallTypes.Count + 1];
        invokeArgs[0] = plan.SysVAl >= 0 ? SetAlThunk(funcPtr, plan.SysVAl) : funcPtr;
        int k = 1;
        try
        {
            for (int i = 0; i < fixedCount; i++)
                invokeArgs[k++] = ConvertArg(nativeArgs[i], argTypes[i], strict: !IsBoolArg(boolMask, i));
            for (int i = 0; i < plan.PadGp; i++) invokeArgs[k++] = 0L;
            for (int i = 0; i < plan.PadFp; i++) invokeArgs[k++] = 0.0;
            for (int i = fixedCount; i < argTypes.Count; i++)
                invokeArgs[k++] = plan.StackSlots
                    ? VariadicSlot(nativeArgs[i], argTypes[i], !IsBoolArg(boolMask, i))
                    : ConvertVariadicArg(nativeArgs[i], argTypes[i], !IsBoolArg(boolMask, i));
        }
        catch
        {
            // An argument that did not convert: the strings the earlier ones were copied to are no call's to free.
            FreeTempStrings(TakeTempStrings());
            throw;
        }
        return invokeArgs;
    }

    /// <summary>A variadic argument as the 64-bit stack slot Apple ARM64 passes it
    /// in: integers sign- or zero-extended per their declared type, floats promoted
    /// to double and passed as its bits.</summary>
    static bool IsBoolArg(ulong mask, int i) => i < 64 && (mask >> i & 1UL) != 0;

    static long VariadicSlot(LispObject arg, Type declared, bool strict)
    {
        if (IsFpType(declared))
            return BitConverter.DoubleToInt64Bits((double)ConvertArg(arg, typeof(double))!);
        return ConvertArg(arg, declared, strict) switch
        {
            IntPtr ip => ip.ToInt64(),
            int i => i,
            uint u => u,
            long l => l,
            ulong ul => unchecked((long)ul),
            short s => s,
            ushort us => us,
            sbyte sb => sb,
            byte b => b,
            var o => throw new LispErrorException(new LispError(
                $"dotnet:ffi: cannot pass {o} as a variadic argument"))
        };
    }

    static Type VariadicCallType(Type t)
    {
        if (t == typeof(float) || t == typeof(double))
            return VariadicFloatsAsIntegerBits ? typeof(long) : typeof(double);
        return t;
    }

    /// <summary>The value for a variadic argument declared as T: a float is
    /// promoted to double, and passed as its bits where the ABI wants it in an
    /// integer register.</summary>
    static object? ConvertVariadicArg(LispObject arg, Type declared, bool strict)
    {
        if (declared == typeof(float) || declared == typeof(double))
        {
            var d = (double)ConvertArg(arg, typeof(double))!;
            return VariadicFloatsAsIntegerBits ? BitConverter.DoubleToInt64Bits(d) : (object)d;
        }
        return ConvertArg(arg, declared, strict);
    }

    public static LispObject Call(
        string dll, string func,
        LispObject argTypesList, LispObject retTypeKw,
        LispObject[] nativeArgs)
    {
        Emitter.CilAssembler.EnsureEmitAllowed("native FFI call");
        var (argTypes, fixedCount, boolMask) = ParseArgTypes(argTypesList);

        var retType = retTypeKw is Nil ? typeof(void) : KeyToType(retTypeKw);

        if (nativeArgs.Length != argTypes.Count)
            throw new LispErrorException(new LispError(
                $"dotnet:ffi: {func} expects {argTypes.Count} args, got {nativeArgs.Length}"));

        // The types the call is MADE with: the variadic part may travel
        // differently from how it is declared (see VariadicCallType, PlanCall).
        var plan = PlanCall(argTypes, fixedCount, "dotnet:ffi");
        var callTypes = plan.CallTypes;

        // Build or reuse DynamicMethod
        var sigKey = string.Join(",", callTypes.Select(t => t.Name)) + "->" + retType.Name
                     + "|fixed" + fixedCount;
        var cacheKey = (dll, func, sigKey);
        DynamicMethod dm;
        lock (_methodCache)
        {
            if (!_methodCache.TryGetValue(cacheKey, out dm!))
            {
                // DynamicMethod params: (IntPtr funcPtr, arg0Type, arg1Type, ...)
                var allParams = callTypes.Prepend(typeof(IntPtr)).ToArray();
                var actualRet = IsVoidType(retType) ? null : retType;
                dm = new DynamicMethod($"ffi_{func}_{sigKey}", actualRet, allParams,
                                       typeof(NativeFFI), skipVisibility: true);
                var il = dm.GetILGenerator();
                // Push native args (positions 1..n)
                for (int i = 0; i < callTypes.Count; i++)
                    il.Emit(OpCodes.Ldarg, i + 1);
                // Push funcPtr (position 0): must be last before calli
                il.Emit(OpCodes.Ldarg_0);
                // calli: pops funcPtr last, args before it
                il.EmitCalli(OpCodes.Calli, CallingConvention.StdCall,
                             actualRet, callTypes.ToArray());
                il.Emit(OpCodes.Call, _noteErrnoMI);
                il.Emit(OpCodes.Ret);
                _methodCache[cacheKey] = dm;
            }
        }

        // Get function pointer
        var libHandle = LoadLib(dll);
        var funcPtr = NativeLibrary.GetExport(libHandle, func);

        // Build invoke args: [funcPtr, nativeArg0, nativeArg1, ...]
        var invokeArgs = BuildInvokeArgs(funcPtr, argTypes, fixedCount, plan, nativeArgs, boolMask);

        var result = InvokeNative(dm, invokeArgs);
        return ConvertReturn(result, retType);
    }

    // What a call through %FFI-CALL-PTR needs that depends only on the argument type list and the
    // return type: the parsed types, the plan, and the DynamicMethod. A call site passes the same
    // quoted list every time, so this is found by the list's identity (and checked element by element,
    // so a list that was changed since is parsed again), instead of parsing the keywords, building the
    // signature string and taking the method cache's lock on every call.
    sealed class PtrCallEntry
    {
        public LispObject[] Keys = null!;
        public LispObject Ret = null!;
        public List<Type> ArgTypes = null!;
        public int FixedCount;
        public ulong BoolMask;
        public Type RetType = null!;
        public CallPlan Plan = null!;
        public DynamicMethod Dm = null!;
        // Dm called without reflection: takes the argument array InvokeNative builds, unboxes each
        // element and makes the native call. DynamicMethod.Invoke binds and boxes on every call.
        public Func<object?[], object?> Call = null!;
        // The typed fast stub (see TryCallPtrFast), when the signature is one it takes.
        public FastKind[]? FastArgs;
        public FastKind FastRet;
        public FastStub? Fast;
        public LispObject? ListRef;
    }

    static Func<object?[], object?> BuildCallStub(IList<Type> callTypes, Type retType)
    {
        var actualRet = IsVoidType(retType) ? null : retType;
        var wrapper = new DynamicMethod("ffi_stub", typeof(object), new[] { typeof(object?[]) },
                                        typeof(NativeFFI), skipVisibility: true);
        var il = wrapper.GetILGenerator();
        for (int i = 0; i < callTypes.Count; i++)
        {
            il.Emit(OpCodes.Ldarg_0);
            il.Emit(OpCodes.Ldc_I4, i + 1);
            il.Emit(OpCodes.Ldelem_Ref);
            il.Emit(OpCodes.Unbox_Any, callTypes[i]);
        }
        il.Emit(OpCodes.Ldarg_0);
        il.Emit(OpCodes.Ldc_I4_0);
        il.Emit(OpCodes.Ldelem_Ref);
        il.Emit(OpCodes.Unbox_Any, typeof(IntPtr));
        il.EmitCalli(OpCodes.Calli, CallingConvention.StdCall, actualRet, callTypes.ToArray());
        il.Emit(OpCodes.Call, _noteErrnoMI);
        if (actualRet == null) il.Emit(OpCodes.Ldnull);
        else if (actualRet.IsValueType) il.Emit(OpCodes.Box, actualRet);
        il.Emit(OpCodes.Ret);
        return (Func<object?[], object?>)wrapper.CreateDelegate(typeof(Func<object?[], object?>));
    }

    static readonly System.Runtime.CompilerServices.ConditionalWeakTable<LispObject, List<PtrCallEntry>>
        _ptrCallEntries = new();

    // The same entries by the keywords in the list (and the return type), for a call site that builds
    // its list at call time: the identity of such a list is new on every call. The key is a hash of the
    // identities of the keywords; the entries under it are checked element by element.
    static readonly Dictionary<int, List<PtrCallEntry>> _ptrCallEntriesByContent = new();

    static int PtrCallContentHash(LispObject argTypesList, LispObject retTypeKw)
    {
        int h = System.Runtime.CompilerServices.RuntimeHelpers.GetHashCode(retTypeKw);
        for (var cur = argTypesList; cur is Cons c; cur = c.Cdr)
            h = h * 31 + System.Runtime.CompilerServices.RuntimeHelpers.GetHashCode(c.Car);
        return h;
    }

    static PtrCallEntry? MatchPtrCallEntry(List<PtrCallEntry> entries, LispObject argTypesList, LispObject retTypeKw)
    {
        foreach (var e in entries)
        {
            if (!ReferenceEquals(e.Ret, retTypeKw)) continue;
            int i = 0;
            var cur = argTypesList;
            for (; cur is Cons c && i < e.Keys.Length; cur = c.Cdr, i++)
                if (!ReferenceEquals(e.Keys[i], c.Car)) break;
            if (i == e.Keys.Length && cur is not Cons) return e;
        }
        return null;
    }

    static PtrCallEntry? FindPtrCallEntry(LispObject argTypesList, LispObject retTypeKw)
    {
        if (_ptrCallEntries.TryGetValue(argTypesList, out var entries))
        {
            lock (entries)
            {
                var hit = MatchPtrCallEntry(entries, argTypesList, retTypeKw);
                if (hit != null) return hit;
            }
        }
        var key = PtrCallContentHash(argTypesList, retTypeKw);
        lock (_ptrCallEntriesByContent)
        {
            return _ptrCallEntriesByContent.TryGetValue(key, out var byContent)
                ? MatchPtrCallEntry(byContent, argTypesList, retTypeKw) : null;
        }
    }

    static void RememberPtrCallEntry(LispObject argTypesList, PtrCallEntry entry)
    {
        var keys = new List<LispObject>();
        for (var cur = argTypesList; cur is Cons c; cur = c.Cdr) keys.Add(c.Car);
        entry.Keys = keys.ToArray();
        var entries = _ptrCallEntries.GetOrCreateValue(argTypesList);
        lock (entries)
        {
            if (entries.Count > 8) entries.RemoveAt(0);
            entries.Add(entry);
        }
        var key = PtrCallContentHash(argTypesList, entry.Ret);
        lock (_ptrCallEntriesByContent)
        {
            if (!_ptrCallEntriesByContent.TryGetValue(key, out var byContent))
                _ptrCallEntriesByContent[key] = byContent = new List<PtrCallEntry>();
            if (MatchPtrCallEntry(byContent, argTypesList, entry.Ret) == null)
            {
                if (byContent.Count > 8) byContent.RemoveAt(0);
                byContent.Add(entry);
            }
        }
    }

    /// <summary>
    /// Call a native function by pointer (no DLL/symbol lookup).
    /// Reuses the DynamicMethod infrastructure from Call().
    /// </summary>
    public static LispObject CallPtr(
        IntPtr funcPtr,
        LispObject argTypesList, LispObject retTypeKw,
        LispObject[] nativeArgs)
    {
        Emitter.CilAssembler.EnsureEmitAllowed("native FFI call");
        var known = FindPtrCallEntry(argTypesList, retTypeKw);
        if (known != null && nativeArgs.Length == known.ArgTypes.Count)
        {
            var fast = BuildInvokeArgs(funcPtr, known.ArgTypes, known.FixedCount, known.Plan, nativeArgs, known.BoolMask);
            return ConvertReturn(InvokeNative(known.Dm, fast, known.Call), known.RetType);
        }
        var (argTypes, fixedCount, boolMask) = ParseArgTypes(argTypesList);

        var retType = retTypeKw is Nil ? typeof(void) : KeyToType(retTypeKw);

        if (nativeArgs.Length != argTypes.Count)
            throw new LispErrorException(new LispError(
                $"dotnet:%ffi-call-ptr: expects {argTypes.Count} args, got {nativeArgs.Length}"));

        // See Call: the variadic part may travel differently from how it is declared.
        var plan = PlanCall(argTypes, fixedCount, "dotnet:%ffi-call-ptr");
        var callTypes = plan.CallTypes;
        var sigKey = string.Join(",", callTypes.Select(t => t.Name)) + "->" + retType.Name
                     + "|fixed" + fixedCount;
        var cacheKey = ("*ptr*", "*ptr*", sigKey);
        DynamicMethod dm;
        lock (_methodCache)
        {
            if (!_methodCache.TryGetValue(cacheKey, out dm!))
            {
                var allParams = callTypes.Prepend(typeof(IntPtr)).ToArray();
                var actualRet = IsVoidType(retType) ? null : retType;
                dm = new DynamicMethod($"ffi_ptr_{sigKey}", actualRet, allParams,
                                       typeof(NativeFFI), skipVisibility: true);
                var il = dm.GetILGenerator();
                for (int i = 0; i < callTypes.Count; i++)
                    il.Emit(OpCodes.Ldarg, i + 1);
                il.Emit(OpCodes.Ldarg_0);
                il.EmitCalli(OpCodes.Calli, CallingConvention.StdCall,
                             actualRet, callTypes.ToArray());
                il.Emit(OpCodes.Call, _noteErrnoMI);
                il.Emit(OpCodes.Ret);
                _methodCache[cacheKey] = dm;
            }
        }

        var invokeArgs = BuildInvokeArgs(funcPtr, argTypes, fixedCount, plan, nativeArgs, boolMask);

        var result = InvokeNative(dm, invokeArgs);
        var converted = ConvertReturn(result, retType);
        var newEntry = new PtrCallEntry
        {
            Ret = retTypeKw, ArgTypes = argTypes, FixedCount = fixedCount, BoolMask = boolMask, RetType = retType, Plan = plan, Dm = dm, Call = BuildCallStub(plan.CallTypes, retType)
        };
        PrepareFast(newEntry);
        RememberPtrCallEntry(argTypesList, newEntry);
        return converted;
    }

    // ---- Typed fast path -------------------------------------------------------------------
    // A call whose arguments are all integers or pointers (at most 6) and whose result is an integer,
    // a pointer or void goes through a stub typed (IntPtr, long x6) -> long: no argument array, no
    // boxing, no reflection. Everything else (floats, variadic, small integer types, a string or a
    // vector as a pointer argument) takes the general path above, as do arguments the fast conversion
    // does not accept; those conversions, and their errors, are the ones ConvertArg makes.
    /// <summary>Off: every call goes the general way. For comparing the two paths.</summary>
    public static bool TypedStubs = true;

    enum FastKind : byte { None, I32, U32, I64, U64, Ptr, Void }

    static FastKind FastKindOf(Type t) =>
        t == typeof(int) ? FastKind.I32 : t == typeof(uint) ? FastKind.U32
        : t == typeof(long) ? FastKind.I64 : t == typeof(ulong) ? FastKind.U64
        : t == typeof(IntPtr) ? FastKind.Ptr : t == typeof(void) ? FastKind.Void : FastKind.None;

    delegate long FastStub(IntPtr fn, long a0, long a1, long a2, long a3, long a4, long a5);

    static FastStub? BuildFastStub(FastKind[] args, FastKind ret, IList<Type> callTypes, Type retType)
    {
        var dm = new DynamicMethod("ffi_fast", typeof(long),
            new[] { typeof(IntPtr), typeof(long), typeof(long), typeof(long), typeof(long), typeof(long), typeof(long) },
            typeof(NativeFFI), skipVisibility: true);
        var il = dm.GetILGenerator();
        for (int i = 0; i < args.Length; i++)
        {
            il.Emit(OpCodes.Ldarg, i + 1);
            switch (args[i])
            {
                case FastKind.I32: il.Emit(OpCodes.Conv_I4); break;
                case FastKind.U32: il.Emit(OpCodes.Conv_U4); break;
                case FastKind.Ptr: il.Emit(OpCodes.Conv_I); break;
            }
        }
        il.Emit(OpCodes.Ldarg_0);
        var actualRet = ret == FastKind.Void ? null : retType;
        il.EmitCalli(OpCodes.Calli, CallingConvention.StdCall, actualRet, callTypes.ToArray());
        il.Emit(OpCodes.Call, _noteErrnoMI);
        switch (ret)
        {
            case FastKind.Void: il.Emit(OpCodes.Ldc_I8, 0L); break;
            case FastKind.I32: il.Emit(OpCodes.Conv_I8); break;
            case FastKind.U32: il.Emit(OpCodes.Conv_U8); break;
            case FastKind.Ptr: il.Emit(OpCodes.Conv_I8); break;
        }
        il.Emit(OpCodes.Ret);
        return (FastStub)dm.CreateDelegate(typeof(FastStub));
    }

    /// <summary>The fast stub for an entry, or null when its signature is not one the fast path takes.</summary>
    static void PrepareFast(PtrCallEntry e)
    {
        if (e.FixedCount != e.ArgTypes.Count || e.ArgTypes.Count > 6) return;
        if (e.Plan.SysVAl >= 0 || e.Plan.PadGp != 0 || e.Plan.PadFp != 0 || e.Plan.StackSlots) return;
        if (e.Plan.CallTypes.Count != e.ArgTypes.Count) return;
        var kinds = new FastKind[e.ArgTypes.Count];
        for (int i = 0; i < kinds.Length; i++)
        {
            kinds[i] = FastKindOf(e.ArgTypes[i]);
            if (kinds[i] == FastKind.None || kinds[i] == FastKind.Void) return;
        }
        var ret = FastKindOf(e.RetType);
        if (ret == FastKind.None) return;
        e.FastArgs = kinds;
        e.FastRet = ret;
        e.Fast = BuildFastStub(kinds, ret, e.Plan.CallTypes, e.RetType);
    }

    /// <summary>One argument as the 64-bit slot the fast stub takes; false when the general path
    /// has to convert it.</summary>
    static bool FastArg(LispObject arg, FastKind kind, bool strict, out long slot)
    {
        slot = 0;
        if (strict && kind is FastKind.I32 or FastKind.U32 or FastKind.I64 or FastKind.U64 && arg is Nil or T) return false;
        switch (kind)
        {
            case FastKind.I32:
                if (arg is Fixnum f32) { slot = (int)f32.Value; return true; }
                if (arg is Nil) return true;
                if (arg is T) { slot = 1; return true; }
                return false;
            case FastKind.U32:
                if (arg is Fixnum fu32) { slot = (uint)fu32.Value; return true; }
                return arg is Nil;
            case FastKind.I64:
                if (arg is Nil) return true;
                if (arg is Fixnum or Bignum) { slot = Runtime.ToLong(arg, "dotnet:ffi"); return true; }
                return false;
            case FastKind.U64:
                if (arg is Nil) return true;
                if (arg is Fixnum or Bignum) { slot = (long)Runtime.ToULong(arg, "dotnet:ffi"); return true; }
                return false;
            case FastKind.Ptr:
                if (arg is Fixnum or Bignum) { slot = Runtime.ToPointerBits(arg, "dotnet:ffi"); return true; }
                if (arg is LispDotNetObject dno && dno.Value is IntPtr ip) { slot = ip.ToInt64(); return true; }
                return arg is Nil;
            default: return false;
        }
    }

    // The entries of the fast path by the identity of the call site's type list: a small direct-mapped
    // table checked without a lock, then the keys of the list element by element (so a list that was
    // changed since is looked up again). The general lookup behind it takes a lock.
    static readonly PtrCallEntry?[] s_fastEntries = new PtrCallEntry?[64];

    static PtrCallEntry? FastEntryFor(LispObject argTypesList, LispObject retTypeKw)
    {
        int slot = (System.Runtime.CompilerServices.RuntimeHelpers.GetHashCode(argTypesList) * 31
                    ^ System.Runtime.CompilerServices.RuntimeHelpers.GetHashCode(retTypeKw)) & 63;
        var c = System.Threading.Volatile.Read(ref s_fastEntries[slot]);
        if (c != null && ReferenceEquals(c.ListRef, argTypesList) && ReferenceEquals(c.Ret, retTypeKw))
        {
            var keys = c.Keys;
            int i = 0;
            var cur = argTypesList;
            for (; cur is Cons k && i < keys.Length; cur = k.Cdr, i++)
                if (!ReferenceEquals(keys[i], k.Car)) break;
            if (i == keys.Length && cur is not Cons) return c;
        }
        var e = FindPtrCallEntry(argTypesList, retTypeKw);
        if (e != null && e.Fast != null)
        {
            e.ListRef = argTypesList;
            System.Threading.Volatile.Write(ref s_fastEntries[slot], e);
        }
        return e;
    }

    /// <summary>The call through the fast stub, or null when this call has to take the general path.
    /// ARGS holds the native arguments from FIRST on.</summary>
    internal static LispObject? TryCallPtrFast(IntPtr funcPtr, LispObject argTypesList, LispObject retTypeKw,
                                               LispObject[] args, int first)
    {
        if (!TypedStubs) return null;
        var e = FastEntryFor(argTypesList, retTypeKw);
        var stub = e?.Fast;
        if (stub == null) return null;
        var kinds = e!.FastArgs!;
        int n = kinds.Length;
        if (args.Length - first != n) return null;
        long a0 = 0, a1 = 0, a2 = 0, a3 = 0, a4 = 0, a5 = 0;
        for (int i = 0; i < n; i++)
        {
            if (!FastArg(args[first + i], kinds[i], !IsBoolArg(e.BoolMask, i), out var slot)) return null;
            switch (i)
            {
                case 0: a0 = slot; break;
                case 1: a1 = slot; break;
                case 2: a2 = slot; break;
                case 3: a3 = slot; break;
                case 4: a4 = slot; break;
                default: a5 = slot; break;
            }
        }
        // As InvokeNative: the depth the callback trampoline looks at, and the error a callback left.
        t_nativeDepth++;
        long raw;
        try { raw = stub(funcPtr, a0, a1, a2, a3, a4, a5); }
        catch
        {
            t_callbackEscape = null;
            throw;
        }
        finally { t_nativeDepth--; }
        var escape = t_callbackEscape;
        if (escape != null)
        {
            t_callbackEscape = null;
            t_escapeReported = false;
            escape.Throw();
        }
        return e.FastRet switch
        {
            FastKind.I32 => Fixnum.Make((int)raw),
            FastKind.U32 or FastKind.I64 => Fixnum.Make(raw),
            FastKind.U64 => Runtime.MakeUnsigned64((ulong)raw),
            FastKind.Ptr => Runtime.PointerToLisp(new IntPtr(raw)),
            _ => Nil.Instance,
        };
    }

    // errno as the native call left it: read in the call stub right after the call, before the
    // runtime has had a chance to touch it, and kept per thread for LAST-ERRNO.
    [ThreadStatic] static int t_lastErrno;
    public static void NoteErrno()
    {
#if NET5_0_OR_GREATER
        t_lastErrno = Marshal.GetLastSystemError();
#endif
    }
    public static int LastErrno => t_lastErrno;
    static readonly MethodInfo _noteErrnoMI = typeof(NativeFFI).GetMethod(nameof(NoteErrno))!;

    // --- Reverse callbacks: expose a Lisp function as a native function pointer. ---

    sealed class CallbackEntry
    {
        public LispFunction Fn = null!;
        public Type[] ArgTypes = null!;
        public Type RetType = null!;
    }

    // Rooted so the GC never collects a delegate whose function pointer is live in
    // native code. Indexed by id (baked into the emitted thunk as a constant).
    static readonly List<CallbackEntry> _callbackEntries = new();
    static readonly List<Delegate> _callbackRoots = new();

    /// <summary>Invoked (via the emitted thunk) when native code calls the callback.
    /// Marshals native args -> Lisp, runs the Lisp function, marshals the result back.</summary>
    public static object? CallbackTrampoline(int id, object?[] nativeArgs)
    {
        CallbackEntry e;
        lock (_callbackEntries) e = _callbackEntries[id];
        if (t_nativeDepth == 0)
        {
            // A thread dotcl did not start (a C library's own thread) or a call that
            // did not go through InvokeNative: there is no Lisp caller to reach and
            // no native call of ours to wait for, and an exception can not unwind
            // through the native frames below. The error is reported and answered
            // with the return type's default, as at the other .NET-to-Lisp
            // boundaries (see InvokeForeignCallback).
            try { return RunCallback(e, nativeArgs, contained: true); }
            catch (Exception ex)
            {
                Console.Error.WriteLine($"FFI callback on a native thread: {ex.Message}");
                return NativeDefault(e.RetType);
            }
        }
        // An exception can not unwind through native frames (the process aborts),
        // so it waits until the native call returns to InvokeNative. Until then
        // further callbacks on this thread return a zero value without running.
        if (t_callbackEscape != null)
        {
            // A callback that arrives while an earlier one's error is still waiting for this native
            // call to return is dropped. For a call that does not return soon (an event loop) that
            // would otherwise be silent: say so, once for each deferred error.
            if (!t_escapeReported)
            {
                t_escapeReported = true;
                ReportDeferredCallbackError(t_callbackEscape.SourceException);
            }
            return NativeDefault(e.RetType);
        }
        try { return RunCallback(e, nativeArgs); }
        catch (Exception ex)
        {
            t_callbackEscape = System.Runtime.ExceptionServices.ExceptionDispatchInfo.Capture(ex);
            t_escapeReported = false;
            return NativeDefault(e.RetType);
        }
    }

    [ThreadStatic] static int t_nativeDepth;
    [ThreadStatic] static bool t_escapeReported;

    static void ReportDeferredCallbackError(Exception ex)
    {
        try
        {
            var w = Runtime.GetOutputWriter(DynamicBindings.Get(Startup.SymInPkg("*ERROR-OUTPUT*", "COMMON-LISP")));
            w.WriteLine("callback error deferred: " + (Runtime.IsLispControlFlowException(ex) ? "a non-local exit is waiting for the foreign call to return" : ex.Message));
            w.Flush();
        }
        catch (Exception) { }
    }
    [ThreadStatic] static System.Runtime.ExceptionServices.ExceptionDispatchInfo? t_callbackEscape;

    // A string passed where a pointer is declared is copied to native memory for the call, and freed when the
    // call returns (as P/Invoke does for a marshalled string): the pointers are kept here from the moment the
    // arguments are converted until the call that takes them has made its way back.
    [ThreadStatic] static List<IntPtr>? t_tempStrings;

    /// <summary>String arguments copied to native memory, and how many of them were freed (read by tests).</summary>
    internal static long StringArgsAllocated, StringArgsFreed;

    static IntPtr TempString(string s)
    {
        var p = Marshal.StringToHGlobalAnsi(s);
        (t_tempStrings ??= new List<IntPtr>()).Add(p);
        System.Threading.Interlocked.Increment(ref StringArgsAllocated);
        return p;
    }

    /// <summary>The strings the arguments just converted for this thread's next call own, taken off the list so that a call
    /// made from a callback while this one runs keeps its own.</summary>
    static List<IntPtr>? TakeTempStrings()
    {
        var l = t_tempStrings;
        if (l == null || l.Count == 0) return null;
        t_tempStrings = null;
        return l;
    }

    static void FreeTempStrings(List<IntPtr>? l)
    {
        if (l == null) return;
        foreach (var p in l) { Marshal.FreeHGlobal(p); System.Threading.Interlocked.Increment(ref StringArgsFreed); }
    }

    static object? InvokeNative(DynamicMethod dm, object?[] invokeArgs, Func<object?[], object?>? call = null)
    {
        var temps = TakeTempStrings();
        t_nativeDepth++;
        object? result;
        try { result = call != null ? call(invokeArgs) : dm.Invoke(null, invokeArgs); }
        catch
        {
            // The call itself failed (not a callback): an error that a callback
            // saved for this call is stale, and must not be thrown by the next one.
            t_callbackEscape = null;
            throw;
        }
        finally { t_nativeDepth--; FreeTempStrings(temps); }
        var escape = t_callbackEscape;
        if (escape != null)
        {
            t_callbackEscape = null;
            t_escapeReported = false;
            escape.Throw();
        }
        return result;
    }

    static object? NativeDefault(Type t)
        => IsVoidType(t) || !t.IsValueType ? null : Activator.CreateInstance(t);

    static object? RunCallback(CallbackEntry e, object?[] nativeArgs, bool contained = false)
    {
        var lispArgs = new LispObject[nativeArgs.Length];
        for (int i = 0; i < nativeArgs.Length; i++)
            lispArgs[i] = ConvertReturn(nativeArgs[i], e.ArgTypes[i]);
        var lispResult = contained ? Runtime.InvokeForeignCallback(e.Fn, lispArgs) : e.Fn.Invoke(lispArgs);
        if (IsVoidType(e.RetType)) return null;
        // A callback body that ends in a multiple-value form hands back an
        // MvReturn, which has no native representation and used to reach
        // ConvertArg as-is (TargetInvocationException at the call from C). One
        // value crosses the boundary, so take the primary and drop the rest --
        // which is what every other CL implementation's FFI does. cffi hits this
        // for every :string-returning callback, because its conversion calls
        // FOREIGN-STRING-ALLOC and that returns (values pointer size).
        return ConvertArg(MultipleValues.Primary(lispResult), e.RetType);
    }

    static readonly MethodInfo _trampolineMI =
        typeof(NativeFFI).GetMethod(nameof(CallbackTrampoline))!;

    // Non-generic delegate types (Marshal.GetFunctionPointerForDelegate rejects Func<>/
    // Action<>) built once per signature via Reflection.Emit.
    static readonly Dictionary<string, Type> _delegateTypeCache = new();
    static ModuleBuilder? _delegateModule;

    static Type GetNativeDelegateType(Type[] argTypes, Type retType)
    {
        var key = string.Join(",", argTypes.Select(t => t.Name)) + "->" + retType.Name;
        lock (_delegateTypeCache)
        {
            if (_delegateTypeCache.TryGetValue(key, out var cached)) return cached;
            if (_delegateModule == null)
            {
                var ab = AssemblyBuilder.DefineDynamicAssembly(
                    new AssemblyName("DotclFfiCallbacks"), RuntimeLoadContext.RunAccess);
                _delegateModule = ab.DefineDynamicModule("m");
            }
            var tb = _delegateModule.DefineType(
                "cb_" + _delegateTypeCache.Count,
                TypeAttributes.Public | TypeAttributes.Sealed | TypeAttributes.AutoClass,
                typeof(MulticastDelegate));
            // On x64/ARM64 the calling convention is unified; Cdecl matches C callbacks
            // like qsort and is CFFI's default.
            tb.SetCustomAttribute(new CustomAttributeBuilder(
                typeof(UnmanagedFunctionPointerAttribute).GetConstructor(new[] { typeof(CallingConvention) })!,
                new object[] { CallingConvention.Cdecl }));
            var ctor = tb.DefineConstructor(
                MethodAttributes.RTSpecialName | MethodAttributes.HideBySig | MethodAttributes.Public,
                CallingConventions.Standard, new[] { typeof(object), typeof(IntPtr) });
            ctor.SetImplementationFlags(MethodImplAttributes.Runtime | MethodImplAttributes.Managed);
            var invoke = tb.DefineMethod("Invoke",
                MethodAttributes.Public | MethodAttributes.HideBySig | MethodAttributes.NewSlot | MethodAttributes.Virtual,
                retType, argTypes);
            invoke.SetImplementationFlags(MethodImplAttributes.Runtime | MethodImplAttributes.Managed);
            var dt = tb.CreateType()!;
            _delegateTypeCache[key] = dt;
            return dt;
        }
    }

    /// <summary>Build a native function pointer that dispatches to LISPFN. ARGTYPES/RET are
    /// dotcl FFI type keywords (as used by %ffi-call-ptr).</summary>
    public static IntPtr MakeCallback(LispObject lispFn, LispObject argTypesList, LispObject retTypeKw)
    {
        Emitter.CilAssembler.EnsureEmitAllowed("native FFI callback");
        if (lispFn is not LispFunction fn)
            throw new LispErrorException(new LispError(
                "dotnet:make-ffi-callback: first argument must be a function"));

        var argTypes = new List<Type>();
        for (var cur = argTypesList; cur is Cons c; cur = c.Cdr)
            argTypes.Add(KeyToType(c.Car));
        var retType = retTypeKw is Nil ? typeof(void) : KeyToType(retTypeKw);

        int id;
        var entry = new CallbackEntry { Fn = fn, ArgTypes = argTypes.ToArray(), RetType = retType };
        lock (_callbackEntries) { id = _callbackEntries.Count; _callbackEntries.Add(entry); }

        // Emit a thunk with the exact native signature that boxes its args into an
        // object[] and calls CallbackTrampoline(id, args), then unboxes the result.
        var actualRet = IsVoidType(retType) ? null : retType;
        var dm = new DynamicMethod($"ffi_cb_{id}", actualRet, argTypes.ToArray(),
                                   typeof(NativeFFI), skipVisibility: true);
        var il = dm.GetILGenerator();
        var arr = il.DeclareLocal(typeof(object[]));
        il.Emit(OpCodes.Ldc_I4, argTypes.Count);
        il.Emit(OpCodes.Newarr, typeof(object));
        il.EmitLoc(OpCodes.Stloc, arr);
        for (int i = 0; i < argTypes.Count; i++)
        {
            il.EmitLoc(OpCodes.Ldloc, arr);
            il.Emit(OpCodes.Ldc_I4, i);
            il.Emit(OpCodes.Ldarg, i);
            il.Emit(OpCodes.Box, argTypes[i]);
            il.Emit(OpCodes.Stelem_Ref);
        }
        il.Emit(OpCodes.Ldc_I4, id);
        il.EmitLoc(OpCodes.Ldloc, arr);
        il.Emit(OpCodes.Call, _trampolineMI);
        if (actualRet == null) il.Emit(OpCodes.Pop);
        else il.Emit(OpCodes.Unbox_Any, retType);
        il.Emit(OpCodes.Ret);

        var delType = GetNativeDelegateType(argTypes.ToArray(), actualRet ?? typeof(void));
        var del = dm.CreateDelegate(delType);
        lock (_callbackRoots) _callbackRoots.Add(del);
        return Marshal.GetFunctionPointerForDelegate(del);
    }
}

public static partial class Runtime
{
    /// <summary>
    /// (dotnet:ffi dll func :args '(type ...) :ret type arg1 arg2 ...)
    /// Keyword-arg wrapper. Parses :args and :ret keywords then delegates to FfiCall.
    /// </summary>
    public static LispObject FfiCallKeyword(LispObject[] args)
    {
        if (args.Length < 2)
            throw new LispErrorException(new LispProgramError(
                "dotnet:ffi: requires at least dll and func arguments"));

        var dll = args[0] is LispString ds ? ds.Value :
                  args[0] is LispVector dv && dv.IsCharVector ? dv.ToCharString() :
                  throw new LispErrorException(new LispTypeError(
                      "dotnet:ffi: dll must be a string", args[0],
                      Startup.Sym("DOTNET:FFI")));

        var func = args[1] is LispString fs ? fs.Value :
                   args[1] is LispVector fv && fv.IsCharVector ? fv.ToCharString() :
                   throw new LispErrorException(new LispTypeError(
                       "dotnet:ffi: func must be a string", args[1],
                       Startup.Sym("DOTNET:FFI")));

        LispObject argTypes = Nil.Instance;
        LispObject retType = Nil.Instance;
        int i = 2;
        while (i + 1 < args.Length && args[i] is Symbol kw && kw.HomePackage == Startup.KeywordPkg)
        {
            switch (kw.Name)
            {
                case "ARGS": argTypes = args[i + 1]; i += 2; break;
                case "RET":  retType  = args[i + 1]; i += 2; break;
                default: i += 2; break;
            }
        }

        var nativeArgs = args.Skip(i).ToArray();
        return NativeFFI.Call(dll, func, argTypes, retType, nativeArgs);
    }

    /// <summary>
    /// (dotcl::%ffi-call dll func arg-types ret-type &rest args)
    /// Low-level native FFI call. dll and func are strings; arg-types is a list
    /// of type keywords; ret-type is a keyword or NIL for void; args are the values.
    /// </summary>
    public static LispObject FfiCall(LispObject[] args)
    {
        if (args.Length < 4)
            throw new LispErrorException(new LispProgramError(
                $"dotcl::%ffi-call: requires at least 4 arguments (dll func arg-types ret-type &rest)"));

        var dll = args[0] is LispString ds ? ds.Value :
                  args[0] is LispVector dv && dv.IsCharVector ? dv.ToCharString() :
                  throw new LispErrorException(new LispTypeError(
                      "dotcl::%ffi-call: dll must be a string", args[0],
                      Startup.Sym("DOTCL::%FFI-CALL")));

        var func = args[1] is LispString fs ? fs.Value :
                   args[1] is LispVector fv && fv.IsCharVector ? fv.ToCharString() :
                   throw new LispErrorException(new LispTypeError(
                       "dotcl::%ffi-call: func must be a string", args[1],
                       Startup.Sym("DOTCL::%FFI-CALL")));

        var argTypes = args[2];
        var retType = args[3];
        var nativeArgs = args.Skip(4).ToArray();

        return NativeFFI.Call(dll, func, argTypes, retType, nativeArgs);
    }

    /// <summary>
    /// (dotnet:make-ffi-callback fn arg-types ret-type) => pointer
    /// Expose the Lisp function FN as a native function pointer. ARG-TYPES is a list
    /// of type keywords, RET-TYPE a keyword or NIL for void. The pointer stays valid
    /// for the process lifetime (the delegate is rooted).
    /// </summary>
    public static LispObject MakeFfiCallback(LispObject[] args)
    {
        if (args.Length != 3)
            throw new LispErrorException(new LispProgramError(
                "dotnet:make-ffi-callback: requires (fn arg-types ret-type)"));
        var ptr = NativeFFI.MakeCallback(args[0], args[1], args[2]);
        return Runtime.PointerToLisp(ptr);
    }
}

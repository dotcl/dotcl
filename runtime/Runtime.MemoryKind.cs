namespace DotCL;

using System.Collections.Concurrent;

/// <summary>
/// DOTNET:MEM-READ / DOTNET:MEM-WRITE called with a type that is only known at run time (the shape a CFFI
/// backend has: the type keyword is a parameter). The type keyword is resolved once per symbol and the
/// access goes to the same direct methods a constant-keyword call is lowered to, with no argument array
/// and no type-name string work. A type name that is not one of the common keywords (a string, BOOL,
/// ULONG) takes the general entry, so every answer and every error is the one MemRead / MemWrite give.
/// </summary>
public static partial class Runtime
{
    private sealed class SymbolReferenceComparer : IEqualityComparer<Symbol>
    {
        public bool Equals(Symbol? a, Symbol? b) => ReferenceEquals(a, b);
        public int GetHashCode(Symbol s) => System.Runtime.CompilerServices.RuntimeHelpers.GetHashCode(s);
    }

    private static readonly ConcurrentDictionary<Symbol, int> s_memKinds = new(new SymbolReferenceComparer());

    // 0 I8, 1 U8, 2 I16, 3 U16, 4 I32, 5 U32, 6 LONG, 7 ULONG, 8 I64, 9 U64, 10 FLOAT, 11 DOUBLE, 12 POINTER; -1 other.
    private static int ClassifyMemKind(string name) => name switch
    {
        "CHAR" or "INT8" => 0,
        "UNSIGNED_CHAR" or "UINT8" => 1,
        "SHORT" or "INT16" => 2,
        "UNSIGNED_SHORT" or "UINT16" => 3,
        "INT" or "INT32" => 4,
        "UNSIGNED_INT" or "UINT32" => 5,
        "LONG" => 6,
        "UNSIGNED_LONG" => 7,
        "LONG_LONG" or "INT64" => 8,
        "UNSIGNED_LONG_LONG" or "UINT64" => 9,
        "FLOAT" => 10,
        "DOUBLE" => 11,
        "POINTER" or "PTR" => 12,
        _ => -1,
    };

    private static int MemKindOf(LispObject type)
    {
        if (type is not Symbol s) return -1;
        if (s_memKinds.TryGetValue(s, out var k)) return k;
        k = ClassifyMemKind(CffiTypeName(s));
        s_memKinds[s] = k;
        return k;
    }

    public static LispObject MemReadDynamic(LispObject type, LispObject ptr, LispObject off)
    {
        switch (MemKindOf(type))
        {
            case 0: return MemReadI8(ptr, off);
            case 1: return MemReadU8(ptr, off);
            case 2: return MemReadI16(ptr, off);
            case 3: return MemReadU16(ptr, off);
            case 4: return MemReadI32(ptr, off);
            case 5: return MemReadU32(ptr, off);
            case 6: return MemReadLong(ptr, off);
            case 7: return MemReadULong(ptr, off);
            case 8: return MemReadI64(ptr, off);
            case 9: return MemReadU64(ptr, off);
            case 10: return MemReadFloat(ptr, off);
            case 11: return MemReadDouble(ptr, off);
            case 12: return MemReadPtr(ptr, off);
            default: return MemRead(new[] { type, ptr, off });
        }
    }

    public static LispObject MemRead2(LispObject type, LispObject ptr) => MemReadDynamic(type, ptr, Fixnum.Make(0));
    public static LispObject MemRead3(LispObject type, LispObject ptr, LispObject off) => MemReadDynamic(type, ptr, off);

    public static LispObject MemWriteDynamic(LispObject v, LispObject type, LispObject ptr, LispObject off)
    {
        switch (MemKindOf(type))
        {
            case 0: case 1: return MemWriteI8(v, ptr, off);
            case 2: case 3: return MemWriteI16(v, ptr, off);
            case 4: case 5: return MemWriteI32(v, ptr, off);
            case 6: return MemWriteLong(v, ptr, off);
            case 7: return MemWriteULong(v, ptr, off);
            case 8: return MemWriteI64(v, ptr, off);
            case 9: return MemWriteU64(v, ptr, off);
            case 10: return MemWriteFloat(v, ptr, off);
            case 11: return MemWriteDouble(v, ptr, off);
            case 12: return MemWritePtr(v, ptr, off);
            default: return MemWrite(new[] { v, type, ptr, off });
        }
    }

    public static LispObject MemWrite3(LispObject v, LispObject type, LispObject ptr) => MemWriteDynamic(v, type, ptr, Fixnum.Make(0));
    public static LispObject MemWrite4(LispObject v, LispObject type, LispObject ptr, LispObject off) => MemWriteDynamic(v, type, ptr, off);
}

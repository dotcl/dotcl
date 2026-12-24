namespace DotCL;

using System.Runtime.InteropServices;

/// <summary>
/// DOTNET:MEM-READ / DOTNET:MEM-WRITE for a type that is a constant keyword at the call site: the
/// compiler calls one of these directly (no argument array, no type-name lookup). The answers are the
/// ones MemRead / MemWrite give; a value that is not a plain integer (or float) goes to MemWriteCore, so
/// the errors are the same too.
/// </summary>
public static partial class Runtime
{
    static IntPtr MemAt(LispObject ptr, LispObject off, string who)
    {
        long a = ptr is Fixnum pf ? pf.Value : AddressArg(ptr, who, "pointer");
        long o = off is Fixnum of ? of.Value : AddressArg(off, who, "offset");
        return new IntPtr(a + o);
    }

    public static LispObject MemReadI8(LispObject ptr, LispObject off) => Fixnum.Make((sbyte)Marshal.ReadByte(MemAt(ptr, off, "dotnet:mem-read")));
    public static LispObject MemReadU8(LispObject ptr, LispObject off) => Fixnum.Make(Marshal.ReadByte(MemAt(ptr, off, "dotnet:mem-read")));
    public static LispObject MemReadI16(LispObject ptr, LispObject off) => Fixnum.Make(Marshal.ReadInt16(MemAt(ptr, off, "dotnet:mem-read")));
    public static LispObject MemReadU16(LispObject ptr, LispObject off) => Fixnum.Make((ushort)Marshal.ReadInt16(MemAt(ptr, off, "dotnet:mem-read")));
    public static LispObject MemReadI32(LispObject ptr, LispObject off) => Fixnum.Make(Marshal.ReadInt32(MemAt(ptr, off, "dotnet:mem-read")));
    public static LispObject MemReadU32(LispObject ptr, LispObject off) => Fixnum.Make((uint)Marshal.ReadInt32(MemAt(ptr, off, "dotnet:mem-read")));
    public static LispObject MemReadI64(LispObject ptr, LispObject off) => Fixnum.Make(Marshal.ReadInt64(MemAt(ptr, off, "dotnet:mem-read")));
    public static LispObject MemReadU64(LispObject ptr, LispObject off) => MakeUnsigned64((ulong)Marshal.ReadInt64(MemAt(ptr, off, "dotnet:mem-read")));
    public static LispObject MemReadLong(LispObject ptr, LispObject off)
    {
        var p = MemAt(ptr, off, "dotnet:mem-read");
        return CLongSize == 8 ? Fixnum.Make(Marshal.ReadInt64(p)) : Fixnum.Make(Marshal.ReadInt32(p));
    }
    public static LispObject MemReadULong(LispObject ptr, LispObject off)
    {
        var p = MemAt(ptr, off, "dotnet:mem-read");
        return CLongSize == 8 ? MakeUnsigned64((ulong)Marshal.ReadInt64(p)) : Fixnum.Make((uint)Marshal.ReadInt32(p));
    }
    public static LispObject MemReadFloat(LispObject ptr, LispObject off) =>
        new SingleFloat(Compat.Int32BitsToSingle(Marshal.ReadInt32(MemAt(ptr, off, "dotnet:mem-read"))));
    public static LispObject MemReadDouble(LispObject ptr, LispObject off) =>
        new DoubleFloat(BitConverter.Int64BitsToDouble(Marshal.ReadInt64(MemAt(ptr, off, "dotnet:mem-read"))));
    public static LispObject MemReadPtr(LispObject ptr, LispObject off) => PointerToLisp(Marshal.ReadIntPtr(MemAt(ptr, off, "dotnet:mem-read")));

    public static LispObject MemWriteI8(LispObject v, LispObject ptr, LispObject off)
    {
        var p = MemAt(ptr, off, "dotnet:mem-write");
        if (v is Fixnum f) { if (f.Value >= sbyte.MinValue && f.Value <= byte.MaxValue) { Marshal.WriteByte(p, (byte)f.Value); return v; } }
        return MemWriteCore(v, "INT8", p);
    }
    public static LispObject MemWriteI16(LispObject v, LispObject ptr, LispObject off)
    {
        var p = MemAt(ptr, off, "dotnet:mem-write");
        if (v is Fixnum f) { if (f.Value >= short.MinValue && f.Value <= ushort.MaxValue) { Marshal.WriteInt16(p, (short)f.Value); return v; } }
        return MemWriteCore(v, "INT16", p);
    }
    public static LispObject MemWriteI32(LispObject v, LispObject ptr, LispObject off)
    {
        var p = MemAt(ptr, off, "dotnet:mem-write");
        if (v is Fixnum f) { if (f.Value >= int.MinValue && f.Value <= uint.MaxValue) { Marshal.WriteInt32(p, (int)f.Value); return v; } }
        return MemWriteCore(v, "INT32", p);
    }
    public static LispObject MemWriteI64(LispObject v, LispObject ptr, LispObject off)
    {
        var p = MemAt(ptr, off, "dotnet:mem-write");
        if (v is Fixnum f) { Marshal.WriteInt64(p, f.Value); return v; }
        return MemWriteCore(v, "INT64", p);
    }
    public static LispObject MemWriteU64(LispObject v, LispObject ptr, LispObject off)
    {
        var p = MemAt(ptr, off, "dotnet:mem-write");
        if (v is Fixnum f && f.Value >= 0) { Marshal.WriteInt64(p, f.Value); return v; }
        return MemWriteCore(v, "UINT64", p);
    }
    public static LispObject MemWriteLong(LispObject v, LispObject ptr, LispObject off)
        => MemWriteCore(v, "LONG", MemAt(ptr, off, "dotnet:mem-write"));
    public static LispObject MemWriteULong(LispObject v, LispObject ptr, LispObject off)
        => MemWriteCore(v, "UNSIGNED_LONG", MemAt(ptr, off, "dotnet:mem-write"));
    public static LispObject MemWriteFloat(LispObject v, LispObject ptr, LispObject off)
        => MemWriteCore(v, "FLOAT", MemAt(ptr, off, "dotnet:mem-write"));
    public static LispObject MemWriteDouble(LispObject v, LispObject ptr, LispObject off)
    {
        var p = MemAt(ptr, off, "dotnet:mem-write");
        if (v is DoubleFloat d) { Marshal.WriteInt64(p, BitConverter.DoubleToInt64Bits(d.Value)); return v; }
        return MemWriteCore(v, "DOUBLE", p);
    }
    public static LispObject MemWritePtr(LispObject v, LispObject ptr, LispObject off)
    {
        var p = MemAt(ptr, off, "dotnet:mem-write");
        if (v is Fixnum f) { Marshal.WriteIntPtr(p, new IntPtr(f.Value)); return v; }
        return MemWriteCore(v, "POINTER", p);
    }
}

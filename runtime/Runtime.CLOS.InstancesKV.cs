namespace DotCL;

// MAKE-INSTANCE of a literal class name with literal keywords, four to twelve of them (and none):
// the initargs arrive as arguments and are read from a stack buffer, so a call builds no argument
// array. See MakeInstanceKV1 for the one to three keyword forms.
public static partial class Runtime
{
    public static LispObject MakeInstanceKV0(LispObject classSpec)
    {
        if (classSpec is Symbol sym
            && (sym.ClassMemo is { } memo && memo.Epoch == ClassRegistry.Epoch
                    ? memo.AsClass : FindClassOrNil(sym) as LispClass) is { } cls
            && LivePlan(cls) is { } plan && plan.TryMakeKVSpan(default) is { } made)
            return MultipleValues.Alone(made);
        return MakeInstanceWithInitargs(classSpec, System.Array.Empty<LispObject>());
    }

    private static LispObject MakeKVSpan(LispObject classSpec, System.ReadOnlySpan<LispObject> kv)
    {
        if (classSpec is Symbol sym
            && (sym.ClassMemo is { } memo && memo.Epoch == ClassRegistry.Epoch
                    ? memo.AsClass : FindClassOrNil(sym) as LispClass) is { } cls
            && LivePlan(cls) is { } plan && plan.TryMakeKVSpan(kv) is { } made)
            return MultipleValues.Alone(made);
        return MakeKVSpanSlow(classSpec, kv.ToArray());
    }

    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
    private static LispObject MakeKVSpanSlow(LispObject classSpec, LispObject[] args)
        => MakeInstanceWithInitargs(classSpec, args);

    public static LispObject MakeInstanceKV4(LispObject classSpec, LispObject k0, LispObject v0, LispObject k1, LispObject v1, LispObject k2, LispObject v2, LispObject k3, LispObject v3)
        => MakeKVSpan(classSpec, [k0, v0, k1, v1, k2, v2, k3, v3]);

    public static LispObject MakeInstanceKV5(LispObject classSpec, LispObject k0, LispObject v0, LispObject k1, LispObject v1, LispObject k2, LispObject v2, LispObject k3, LispObject v3, LispObject k4, LispObject v4)
        => MakeKVSpan(classSpec, [k0, v0, k1, v1, k2, v2, k3, v3, k4, v4]);

    public static LispObject MakeInstanceKV6(LispObject classSpec, LispObject k0, LispObject v0, LispObject k1, LispObject v1, LispObject k2, LispObject v2, LispObject k3, LispObject v3, LispObject k4, LispObject v4, LispObject k5, LispObject v5)
        => MakeKVSpan(classSpec, [k0, v0, k1, v1, k2, v2, k3, v3, k4, v4, k5, v5]);

    public static LispObject MakeInstanceKV7(LispObject classSpec, LispObject k0, LispObject v0, LispObject k1, LispObject v1, LispObject k2, LispObject v2, LispObject k3, LispObject v3, LispObject k4, LispObject v4, LispObject k5, LispObject v5, LispObject k6, LispObject v6)
        => MakeKVSpan(classSpec, [k0, v0, k1, v1, k2, v2, k3, v3, k4, v4, k5, v5, k6, v6]);

    public static LispObject MakeInstanceKV8(LispObject classSpec, LispObject k0, LispObject v0, LispObject k1, LispObject v1, LispObject k2, LispObject v2, LispObject k3, LispObject v3, LispObject k4, LispObject v4, LispObject k5, LispObject v5, LispObject k6, LispObject v6, LispObject k7, LispObject v7)
        => MakeKVSpan(classSpec, [k0, v0, k1, v1, k2, v2, k3, v3, k4, v4, k5, v5, k6, v6, k7, v7]);

    public static LispObject MakeInstanceKV9(LispObject classSpec, LispObject k0, LispObject v0, LispObject k1, LispObject v1, LispObject k2, LispObject v2, LispObject k3, LispObject v3, LispObject k4, LispObject v4, LispObject k5, LispObject v5, LispObject k6, LispObject v6, LispObject k7, LispObject v7, LispObject k8, LispObject v8)
        => MakeKVSpan(classSpec, [k0, v0, k1, v1, k2, v2, k3, v3, k4, v4, k5, v5, k6, v6, k7, v7, k8, v8]);

    public static LispObject MakeInstanceKV10(LispObject classSpec, LispObject k0, LispObject v0, LispObject k1, LispObject v1, LispObject k2, LispObject v2, LispObject k3, LispObject v3, LispObject k4, LispObject v4, LispObject k5, LispObject v5, LispObject k6, LispObject v6, LispObject k7, LispObject v7, LispObject k8, LispObject v8, LispObject k9, LispObject v9)
        => MakeKVSpan(classSpec, [k0, v0, k1, v1, k2, v2, k3, v3, k4, v4, k5, v5, k6, v6, k7, v7, k8, v8, k9, v9]);

    public static LispObject MakeInstanceKV11(LispObject classSpec, LispObject k0, LispObject v0, LispObject k1, LispObject v1, LispObject k2, LispObject v2, LispObject k3, LispObject v3, LispObject k4, LispObject v4, LispObject k5, LispObject v5, LispObject k6, LispObject v6, LispObject k7, LispObject v7, LispObject k8, LispObject v8, LispObject k9, LispObject v9, LispObject k10, LispObject v10)
        => MakeKVSpan(classSpec, [k0, v0, k1, v1, k2, v2, k3, v3, k4, v4, k5, v5, k6, v6, k7, v7, k8, v8, k9, v9, k10, v10]);

    public static LispObject MakeInstanceKV12(LispObject classSpec, LispObject k0, LispObject v0, LispObject k1, LispObject v1, LispObject k2, LispObject v2, LispObject k3, LispObject v3, LispObject k4, LispObject v4, LispObject k5, LispObject v5, LispObject k6, LispObject v6, LispObject k7, LispObject v7, LispObject k8, LispObject v8, LispObject k9, LispObject v9, LispObject k10, LispObject v10, LispObject k11, LispObject v11)
        => MakeKVSpan(classSpec, [k0, v0, k1, v1, k2, v2, k3, v3, k4, v4, k5, v5, k6, v6, k7, v7, k8, v8, k9, v9, k10, v10, k11, v11]);
}

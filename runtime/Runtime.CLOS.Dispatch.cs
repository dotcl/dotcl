using System.Collections.Concurrent;
using System.Runtime.CompilerServices;

namespace DotCL;

public static partial class Runtime
{
    /// <summary>A generic function that dispatches through DISPATCHGF, with the
    /// arity-1 entry point installed. Every GF whose dispatch is the standard one is
    /// built here, so the entry points a GF carries are decided in one place.</summary>
    internal static unsafe GenericFunction NewDispatchingGF(Symbol name, int arity)
    {
        GenericFunction? gf = null;
        gf = new GenericFunction(name, arity, args => GFEntryArgs(gf!, args));
        gf.SetDirectDelegate(GFEntries.E1.CreateDelegate(typeof(Func<LispObject, LispObject>), gf));
        gf.SetDirectDelegate(GFEntries.E2.CreateDelegate(typeof(Func<LispObject, LispObject, LispObject>), gf));
        gf.SetDirectDelegate(GFEntries.E3.CreateDelegate(typeof(Func<LispObject, LispObject, LispObject, LispObject>), gf));
        gf.SetDirectDelegate(GFEntries.E4.CreateDelegate(typeof(Func<LispObject, LispObject, LispObject, LispObject, LispObject>), gf));
        gf.SetDirectDelegate(GFEntries.E5.CreateDelegate(typeof(Func<LispObject, LispObject, LispObject, LispObject, LispObject, LispObject>), gf));
        gf.SetDirectDelegate(GFEntries.E6.CreateDelegate(typeof(Func<LispObject, LispObject, LispObject, LispObject, LispObject, LispObject, LispObject>), gf));
        gf.SetDirectDelegate(GFEntries.E7.CreateDelegate(typeof(Func<LispObject, LispObject, LispObject, LispObject, LispObject, LispObject, LispObject, LispObject>), gf));
        gf.SetDirectDelegate(GFEntries.E8.CreateDelegate(typeof(Func<LispObject, LispObject, LispObject, LispObject, LispObject, LispObject, LispObject, LispObject, LispObject>), gf));
        gf.MarkMvModeEntry(1);
        gf.MarkMvModeEntry(2);
        gf.MarkMvModeEntry(3);
        gf.MarkMvModeEntry(4);
        gf.MarkMvModeEntry(5);
        gf.MarkMvModeEntry(6);
        gf.MarkMvModeEntry(7);
        gf.MarkMvModeEntry(8);
        gf.MarkMvModeEntry(31);
        nint entry = arity switch
        {
            1 => (nint)(delegate*<LispFunction, LispObject, LispObject>)&GFEntry1,
            2 => (nint)(delegate*<LispFunction, LispObject, LispObject, LispObject>)&GFEntry2,
            3 => (nint)(delegate*<LispFunction, LispObject, LispObject, LispObject, LispObject>)&GFEntry3,
            4 => (nint)(delegate*<LispFunction, LispObject, LispObject, LispObject, LispObject, LispObject>)&GFEntry4,
            _ => 0,
        };
        gf.SetSelfFramedEntry(entry, arity);
        return gf;
    }

    private static class GFEntries
    {
        private static System.Reflection.MethodInfo M(string name) =>
            typeof(Runtime).GetMethod(name, System.Reflection.BindingFlags.NonPublic | System.Reflection.BindingFlags.Static)!;
        internal static readonly System.Reflection.MethodInfo E1 = M(nameof(GFEntry1));
        internal static readonly System.Reflection.MethodInfo E2 = M(nameof(GFEntry2));
        internal static readonly System.Reflection.MethodInfo E3 = M(nameof(GFEntry3));
        internal static readonly System.Reflection.MethodInfo E4 = M(nameof(GFEntry4));
        internal static readonly System.Reflection.MethodInfo E5 = M(nameof(GFEntry5));
        internal static readonly System.Reflection.MethodInfo E6 = M(nameof(GFEntry6));
        internal static readonly System.Reflection.MethodInfo E7 = M(nameof(GFEntry7));
        internal static readonly System.Reflection.MethodInfo E8 = M(nameof(GFEntry8));
    }

    // A generic function links its own debugger frame, as a self-framed DEFUN body
    // does (Function.SelfFramed.cs).
    // The entries take the caller's value mode and hand it to the method on the
    // loose-cache path (arity 1 and 2) or the plain primary chain (3 and 4) only;
    // every other path drops it.
    private static unsafe LispObject GFEntry1(LispFunction self, LispObject a)
    {
        int mode = MultipleValues.PeekMode();
        var n = self.FrameNameField;
        if (n == null) { MultipleValues.DropMode(mode); LispFunction.DropBorrow(); return DispatchGF1(Unsafe.As<GenericFunction>(self), a, mode); }
        Unsafe.SkipInit(out LispFunction.Frame fr);
        LispFunction.Enter1(ref fr, n, a);
        var gf = Unsafe.As<GenericFunction>(self);
        LispObject r;
        if (gf.DispatchFunction == null && !AnyInvocationProtocolCustomized && LooseFast1(gf, a) is { } sl)
        {
            if (fr.Depth >= 0 && sl.Entry1 != 0)
            {
                if (mode != 0 && !sl.Fn.MvModeEntry(1)) MultipleValues.DropMode(mode);
                r = ((delegate*<LispObject, LispObject>)sl.Entry1)(a); GC.KeepAlive(sl);
            }
            else if (fr.Depth >= 0 && sl.Chain != null) { MultipleValues.DropMode(mode); r = InvokeChainLoose(sl.ChainGf!, sl.Chain, a, null, null, null, 1); }
            else if (fr.Depth >= 0 && sl.Direct1 != null) { MultipleValues.DropMode(mode); r = sl.Direct1(a); }
            else
            {
                MultipleValues.DropMode(mode);
                r = mode != 0 ? sl.Fn.InvokeFast1M(a, mode) : sl.Fn.InvokeArgc(1, a, null, null, null);
            }
        }
        else { MultipleValues.DropMode(mode); r = DispatchGF1(gf, a, mode); }
        LispFunction.Leave(ref fr);
        return r;
    }

    /// <summary>A one-argument call of a generic function through the call site's
    /// cache CELL. An argument of the class the site first saw runs its method body
    /// on a frame of the caller's (FR), as GFENTRY1 runs it on its own; another class
    /// goes through the generic function's loose cache, as in GFENTRY1. MODE is the
    /// caller's value mode, or -1 when the call passes none. Null when neither
    /// applies; the caller then calls FN as usual.</summary>
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    public static unsafe LispObject? GFCallIC1(GFCallCache cell, LispFunction fn, LispObject a, int mode,
                                               ref LispFunction.Frame fr)
    {
        var e = cell.E;
        if (e != null && ReferenceEquals(e.Gf, fn) && e.Epoch == GenericFunction.MethodEpoch
            && (e.Kind == GFCallCache.KindFixnum ? a is Fixnum
                : e.Kind == GFCallCache.KindInstance ? a is LispInstance inst && ReferenceEquals(inst.Class, e.C0)
                : e.Kind == GFCallCache.KindStruct ? LispStruct.TryAs(a, out var st) && ReferenceEquals(st.TypeName, e.StructName)
                  && e.ClassEpoch == ClassRegistry.Epoch
                : e.Kind == GFCallCache.KindClass ? a is LispClass lcA && ReferenceEquals(MetaclassOfClass(lcA), e.C0)
                : e.Kind == GFCallCache.KindType && a.GetType() == e.ExactType && e.ClassEpoch == ClassRegistry.Epoch))
        {
            var sl = e.Slot;
            if (sl.EqlKeys != null && (sl = sl.PickEql(a)) == null) return null;
            LispObject r;
            LispFunction.Enter1(ref fr, e.Name, a);
            if (fr.Depth >= 0 && sl.Entry1 != 0)
            {
                if (mode >= 0 && sl.Fn.MvModeEntry(1)) MultipleValues.SetMode(mode);
                r = ((delegate*<LispObject, LispObject>)sl.Entry1)(a); GC.KeepAlive(sl);
            }
            else if (fr.Depth >= 0 && sl.Chain != null) r = InvokeChainLoose(sl.ChainGf!, sl.Chain, a, null, null, null, 1);
            else if (fr.Depth >= 0 && sl.Direct1 != null) r = sl.Direct1(a);
            else r = GFCallIC1Invoke(sl, a, mode);
            LispFunction.Leave(ref fr);
            return r;
        }
        return GFCallIC1Miss(cell, fn, a, mode);
    }

    [MethodImpl(MethodImplOptions.NoInlining)]
    private static LispObject GFCallIC1Invoke(GenericFunction.LooseSlot sl, LispObject a, int mode) =>
        mode >= 0 ? sl.Fn.InvokeFast1M(a, mode) : sl.Fn.InvokeArgc(1, a, null, null, null);

    internal static long GfIc1Misses;

    [MethodImpl(MethodImplOptions.NoInlining)]
    private static unsafe LispObject? GFCallIC1Miss(GFCallCache cell, LispFunction fn, LispObject a, int mode)
    {
        GfIc1Misses++;
        var e = cell.E;
        if (e != null && ReferenceEquals(e.Gf, fn) && e.Epoch == GenericFunction.MethodEpoch)
        {
            var gf = e.Gf;
            int classEpoch = ClassRegistry.Epoch;
            var ca = LooseArgClass(a, classEpoch);
            var sl = gf.LooseFront;
            if (sl == null || !ReferenceEquals(sl.C0, ca))
            {
                sl = LooseProbe1(gf, ca);
                if (sl == null) return null;
            }
            // Now and then the class at hand takes the entry, so that a site whose
            // first class was not its usual one still ends up with the usual one.
            if ((++cell.Misses & GFCallCache.RefillMask) == 0)
                cell.E = new GFCallCache.Entry(gf, sl, a, e.Epoch, classEpoch, e.Name);
            if (sl.EqlKeys != null && (sl = sl.PickEql(a)) == null) return null;
            Unsafe.SkipInit(out LispFunction.Frame fr);
            LispFunction.Enter1(ref fr, e.Name, a);
            LispObject r;
            if (fr.Depth >= 0 && sl.Entry1 != 0)
            {
                if (mode >= 0 && sl.Fn.MvModeEntry(1)) MultipleValues.SetMode(mode);
                r = ((delegate*<LispObject, LispObject>)sl.Entry1)(a); GC.KeepAlive(sl);
            }
            else if (fr.Depth >= 0 && sl.Chain != null) r = InvokeChainLoose(sl.ChainGf!, sl.Chain, a, null, null, null, 1);
            else if (fr.Depth >= 0 && sl.Direct1 != null) r = sl.Direct1(a);
            else r = mode >= 0 ? sl.Fn.InvokeFast1M(a, mode) : sl.Fn.InvokeArgc(1, a, null, null, null);
            LispFunction.Leave(ref fr);
            return r;
        }
        if (cell.Fails < GFCallCache.MaxFails) GFCallIC1Fill(cell, fn, a);
        return null;
    }

    [MethodImpl(MethodImplOptions.NoInlining)]
    private static void GFCallIC1Fill(GFCallCache cell, LispFunction fn, LispObject a)
    {
        if (fn is not GenericFunction gf || gf.DispatchFunction != null || AnyInvocationProtocolCustomized
            || gf.FrameNameField is not { } name)
        {
            cell.GiveUp();
            return;
        }
        int epoch = GenericFunction.MethodEpoch, classEpoch = ClassRegistry.Epoch;
        var ca = LooseArgClass(a, classEpoch);
        var sl = gf.LooseFront;
        if (sl == null || !ReferenceEquals(sl.C0, ca)) sl = LooseProbe1(gf, ca);
        if (sl == null)
        {
            if (++cell.Fails >= GFCallCache.MaxFails) cell.GiveUp();
            return;
        }
        cell.Fails = 0;
        cell.E = new GFCallCache.Entry(gf, sl, a, epoch, classEpoch, name);
    }

    private static unsafe LispObject GFEntry2(LispFunction self, LispObject a, LispObject b)
    {
        int mode = MultipleValues.TakeMode();
        var n = self.FrameNameField;
        if (n == null) { LispFunction.DropBorrow(); return DispatchGF2(Unsafe.As<GenericFunction>(self), a, b, mode); }
        Unsafe.SkipInit(out LispFunction.Frame fr);
        LispFunction.Enter2(ref fr, n, a, b);
        var gf = Unsafe.As<GenericFunction>(self);
        LispObject r;
        if (gf.DispatchFunction == null && !AnyInvocationProtocolCustomized && LooseFast(gf, a, b, 2) is { } sl)
        {
            if (fr.Depth >= 0 && sl.Entry2 != 0)
            {
                if (mode != 0 && sl.Fn.MvModeEntry(2)) MultipleValues.SetMode(mode);
                r = ((delegate*<LispObject, LispObject, LispObject>)sl.Entry2)(a, b); GC.KeepAlive(sl);
            }
            else if (fr.Depth >= 0 && sl.Chain != null) r = InvokeChainLoose(sl.ChainGf!, sl.Chain, a, b, null, null, 2);
            else if (fr.Depth >= 0 && sl.Direct2 != null) r = sl.Direct2(a, b);
            else r = mode != 0 ? sl.Fn.InvokeFast2M(a, b, mode) : sl.Fn.InvokeArgc(2, a, b, null, null);
        }
        else r = DispatchGF2(gf, a, b, mode);
        LispFunction.Leave(ref fr);
        return r;
    }

    private static LispObject GFEntry3(LispFunction self, LispObject a, LispObject b, LispObject c)
    {
        int mode = MultipleValues.TakeMode();
        var n = self.FrameNameField;
        if (n == null) { LispFunction.DropBorrow(); return DispatchGF3(Unsafe.As<GenericFunction>(self), a, b, c, mode); }
        Unsafe.SkipInit(out LispFunction.Frame fr);
        LispFunction.Enter3(ref fr, n, a, b, c);
        var r = DispatchGF3(Unsafe.As<GenericFunction>(self), a, b, c, mode);
        LispFunction.Leave(ref fr);
        return r;
    }

    private static LispObject GFEntry4(LispFunction self, LispObject a, LispObject b, LispObject c, LispObject d)
    {
        int mode = MultipleValues.TakeMode();
        var n = self.FrameNameField;
        if (n == null) { LispFunction.DropBorrow(); return DispatchGF4(Unsafe.As<GenericFunction>(self), a, b, c, d, mode); }
        Unsafe.SkipInit(out LispFunction.Frame fr);
        LispFunction.Enter4(ref fr, n, a, b, c, d);
        var r = DispatchGF4(Unsafe.As<GenericFunction>(self), a, b, c, d, mode);
        LispFunction.Leave(ref fr);
        return r;
    }

    // The entries for 5 to 8 arguments. They are plain direct entries (Invoke5-8 link the debugger frame of
    // the call): the arguments stay in locals instead of an array, the dispatch looks the argument classes
    // and the keywords up in place, and a method that cannot reach the next-method state is called through its
    // own fixed-arity entry with the caller's value mode. Every other shape builds the array and goes through
    // DISPATCHGF as before.
    private static LispObject GFEntry5(LispFunction self, LispObject a, LispObject b, LispObject c, LispObject d, LispObject e)
        => GFEntryN(self, 5, a, b, c, d, e, null, null, null);
    private static LispObject GFEntry6(LispFunction self, LispObject a, LispObject b, LispObject c, LispObject d, LispObject e, LispObject f)
        => GFEntryN(self, 6, a, b, c, d, e, f, null, null);
    private static LispObject GFEntry7(LispFunction self, LispObject a, LispObject b, LispObject c, LispObject d, LispObject e, LispObject f, LispObject g)
        => GFEntryN(self, 7, a, b, c, d, e, f, g, null);
    private static LispObject GFEntry8(LispFunction self, LispObject a, LispObject b, LispObject c, LispObject d, LispObject e, LispObject f, LispObject g, LispObject h)
        => GFEntryN(self, 8, a, b, c, d, e, f, g, h);

    // A generic function whose own arity is ARGC links its own debugger frame (it is marked self-framed for
    // that arity, so the caller links none); any other arity is framed by the caller's InvokeN.
    private static unsafe LispObject GFEntryN(LispFunction self, int argc, LispObject a, LispObject b, LispObject c,
        LispObject d, LispObject e, LispObject? f, LispObject? g, LispObject? h)
    {
        int mode = MultipleValues.TakeMode();
        var gf = Unsafe.As<GenericFunction>(self);
        var n = self.FrameNameField;
        if (n == null || (self._sfMask & (1 << argc)) == 0)
            return DispatchGFN(gf, argc, a, b, c, d, e, f, g, h, mode);
        Unsafe.SkipInit(out LispFunction.Frame fr);
        Unsafe.SkipInit(out LispFunction.FrameExt x);
        LispFunction.EnterN(ref fr, ref x, n, argc, a, b, c, d, e, f, g, h);
        var r = DispatchGFN(gf, argc, a, b, c, d, e, f, g, h, mode);
        LispFunction.Leave(ref fr);
        return r;
    }

    private static LispObject[] PackArgs(int argc, LispObject a, LispObject b, LispObject c, LispObject d,
        LispObject e, LispObject? f, LispObject? g, LispObject? h)
    {
        var args = new LispObject[argc];
        args[0] = a; args[1] = b; args[2] = c; args[3] = d; args[4] = e;
        if (argc > 5) args[5] = f!;
        if (argc > 6) args[6] = g!;
        if (argc > 7) args[7] = h!;
        return args;
    }

    private static LispObject? ArgN(int i, LispObject a, LispObject b, LispObject c, LispObject d,
        LispObject e, LispObject? f, LispObject? g, LispObject? h)
        => i switch { 0 => a, 1 => b, 2 => c, 3 => d, 4 => e, 5 => f, 6 => g, _ => h };

    private static LispObject DispatchGFN(GenericFunction gf, int argc, LispObject a, LispObject b, LispObject c,
        LispObject d, LispObject e, LispObject? f, LispObject? g, LispObject? h, int mode)
    {
        if (gf.DispatchFunction == null && !(AnyInvocationProtocolCustomized && UsesInvocationProtocol(gf)))
        {
            var entry = LooseEntryN(gf, argc, a, b, c, d, e, f, g, h);
            if (entry != null)
            {
                if (entry.PlainPrimaryChain)
                {
                    var p0 = entry.Primary[0];
                    if (!p0.IgnoresNextMethodState || p0.Function.HasFixedEntry(argc))
                        return InvokeChainLooseN(gf, entry.Primary, argc, a, b, c, d, e, f, g, h, mode);
                }
                else if (entry.PrimaryChainWithBeforeAfter)
                    return InvokeCombinationLooseN(gf, entry, argc, a, b, c, d, e, f, g, h);
                else if (entry.AroundPlainChain)
                    return InvokeChainLooseN(gf, entry.AroundChain!, argc, a, b, c, d, e, f, g, h, 0);
            }
        }
        return DispatchGF(gf, PackArgs(argc, a, b, c, d, e, f, g, h), mode);
    }


    // ---- loose chains of 5 to 8 arguments: the same shapes as the 1-4 argument entries (a plain chain whose
    // bodies reach CALL-NEXT-METHOD, :around methods, :before / :after around the primaries) with the
    // arguments kept in the next-method state's slots instead of an array.

    /// <summary>The cache entry for a call of ARGC (5 to 8) loose arguments when it is a plain primary chain,
    /// :around methods around one, or :before / :after around one, with the keywords of the call checked
    /// against it; else null and the caller takes the array path, which reports every error.</summary>
    private static CachedDispatch? LooseEntryN(GenericFunction gf, int n, LispObject a, LispObject b, LispObject c,
        LispObject d, LispObject e, LispObject? f, LispObject? g, LispObject? h)
    {
        if (!gf.LambdaListInfoSet) return null;
        var dcache = gf.DispatchCache;
        if (dcache == null) return null;
        int req = gf.RequiredCount, opt = gf.OptionalCount;
        if (n < req) return null;
        if (n > req + opt && !gf.HasRest && !gf.HasKey) return null;
        int epoch = ClassRegistry.Epoch;
        for (int i = 0; i < dcache.Length; i++)
        {
            var entry = dcache[i];
            var types = entry.ArgTypes;
            if (types.Length > n) continue;
            bool match = true;
            for (int j = 0; j < types.Length; j++)
                if (!ReferenceEquals(LooseArgClass(ArgN(j, a, b, c, d, e, f, g, h)!, epoch), types[j])) { match = false; break; }
            if (!match) continue;
            if (entry.FallbackOnly || entry.EffectiveMethodFunction != null
                || !(entry.PlainPrimaryChain || entry.PrimaryChainWithBeforeAfter || entry.AroundPlainChain))
                return null;
            if (gf.HasKey && !gf.HasAllowOtherKeys && n > req + opt)
            {
                int keyStart = req + opt;
                if (((n - keyStart) & 1) != 0) return null;
                if (!entry.KeyReady) PrepareLooseKeys(gf, entry);
                if (entry.KeyUnsupported) return null;
                for (int k = keyStart; k < n; k += 2)
                    if (ArgN(k, a, b, c, d, e, f, g, h) is not Symbol ks || !KeyAccepted(entry, ks)) return null;
            }
            return entry;
        }
        return null;
    }

    /// <summary>INVOKECHAINLOOSE for 5 to 8 arguments.</summary>
    private static unsafe LispObject InvokeChainLooseN(
        GenericFunction gf, List<LispMethod> primary, int argc, LispObject a, LispObject b, LispObject c,
        LispObject d, LispObject e, LispObject? f, LispObject? g, LispObject? h, int mode)
    {
        var first = primary[0];
        if (first.IgnoresNextMethodState)
        {
            var fn = first.Function;
            if (mode == 0) return InvokeArgcN(fn, argc, a, b, c, d, e, f, g, h);
            return argc switch
            {
                5 => fn.Invoke5M(a, b, c, d, e, mode),
                6 => fn.Invoke6M(a, b, c, d, e, f!, mode),
                7 => fn.Invoke7M(a, b, c, d, e, f!, g!, mode),
                _ => fn.Invoke8M(a, b, c, d, e, f!, g!, h!, mode),
            };
        }
        NextMethodState st = default;
        st.Gf = gf;
        st.Method = first;
        st.Chain = primary;
        st.Index = 1;
        st.Arg0 = a; st.Arg1 = b; st.Arg2 = c; st.Arg3 = d; st.Arg4 = e;
        st.Arg5 = f; st.Arg6 = g; st.Arg7 = h;
        st.Argc = argc;
        if (primary.Count == 1) st.CapturedNmp = _defaultNmp;
        NextMethodFramePushes++;
        st.Prev = _nmTop;
        _nmTop = (nint)Unsafe.AsPointer(ref st);
        try
        {
            return InvokeArgcN(first.Function, argc, a, b, c, d, e, f, g, h);
        }
        finally
        {
            _nmTop = st.Prev;
        }
    }

    /// <summary>INVOKELOOSE for 5 to 8 arguments: an auxiliary method has no next method.</summary>
    private static void InvokeLooseN(LispMethod m, int argc, LispObject a, LispObject b, LispObject c, LispObject d,
        LispObject e, LispObject? f, LispObject? g, LispObject? h)
    {
        var fn = m.Function;
        if (m.IgnoresNextMethodState) { InvokeArgcN(fn, argc, a, b, c, d, e, f, g, h); return; }
        ref var nm = ref Nm;
        var saved = nm;
        nm.Method = m;
        nm.Chain = null;
        nm.Args = null;
        nm.Arg0 = a; nm.Arg1 = b; nm.Arg2 = c; nm.Arg3 = d; nm.Arg4 = e;
        nm.Arg5 = f; nm.Arg6 = g; nm.Arg7 = h;
        nm.Argc = argc;
        nm.Fallback = null;
        nm.CapturedNmp = _defaultNmp;
        nm.CapturedCnm = null;
        try { InvokeArgcN(fn, argc, a, b, c, d, e, f, g, h); }
        finally
        {
            nm.Method = saved.Method;
            nm.Chain = saved.Chain;
            nm.Args = saved.Args;
            nm.Arg0 = saved.Arg0; nm.Arg1 = saved.Arg1; nm.Arg2 = saved.Arg2; nm.Arg3 = saved.Arg3;
            nm.Arg4 = saved.Arg4; nm.Arg5 = saved.Arg5; nm.Arg6 = saved.Arg6; nm.Arg7 = saved.Arg7;
            nm.Argc = saved.Argc;
            nm.Fallback = saved.Fallback;
            nm.CapturedNmp = saved.CapturedNmp;
            nm.CapturedCnm = saved.CapturedCnm;
        }
    }

    /// <summary>INVOKECOMBINATIONLOOSE for 5 to 8 arguments.</summary>
    private static LispObject InvokeCombinationLooseN(
        GenericFunction gf, CachedDispatch entry, int argc, LispObject a, LispObject b, LispObject c, LispObject d,
        LispObject e, LispObject? f, LispObject? g, LispObject? h)
    {
        ref var nm = ref Nm;
        var savedGf = nm.Gf;
        nm.Gf = gf;
        try
        {
            var before = entry.Before;
            for (int i = 0; i < before.Count; i++) InvokeLooseN(before[i], argc, a, b, c, d, e, f, g, h);
            if (before.Count != 0) MultipleValues.Reset();
            var result = InvokeChainLooseN(gf, entry.Primary, argc, a, b, c, d, e, f, g, h, 0);
            var after = entry.After;
            if (after.Count == 0) return result;
            var held = MultipleValues.Hold(result);
            for (int i = 0; i < after.Count; i++) InvokeLooseN(after[i], argc, a, b, c, d, e, f, g, h);
            MultipleValues.RestoreHeld(held);
            return result;
        }
        finally
        {
            nm.Gf = savedGf;
        }
    }

    /// <summary>ARRAYFASTENTRY for arguments held in locals: the cache entry DISPATCHGFCORE would run when it is a
    /// plain chain of primary methods (the keywords of the call checked against it), else null.</summary>
    private static CachedDispatch? FastEntryN(GenericFunction gf, int n, LispObject a, LispObject b, LispObject c,
        LispObject d, LispObject e, LispObject? f, LispObject? g, LispObject? h)
    {
        if (!gf.LambdaListInfoSet) return null;
        var dcache = gf.DispatchCache;
        if (dcache == null) return null;
        int req = gf.RequiredCount, opt = gf.OptionalCount;
        if (n < req) return null;
        if (n > req + opt && !gf.HasRest && !gf.HasKey) return null;
        int epoch = ClassRegistry.Epoch;
        for (int i = 0; i < dcache.Length; i++)
        {
            var entry = dcache[i];
            var types = entry.ArgTypes;
            if (types.Length > n) continue;
            bool match = true;
            for (int j = 0; j < types.Length; j++)
                if (!ReferenceEquals(LooseArgClass(ArgN(j, a, b, c, d, e, f, g, h)!, epoch), types[j])) { match = false; break; }
            if (!match) continue;
            if (!entry.PlainPrimaryChain || entry.FallbackOnly || entry.EffectiveMethodFunction != null)
                return null;
            if (gf.HasKey && !gf.HasAllowOtherKeys && n > req + opt)
            {
                int keyStart = req + opt;
                if (((n - keyStart) & 1) != 0) return null;
                if (!entry.KeyReady) PrepareLooseKeys(gf, entry);
                if (entry.KeyUnsupported) return null;
                for (int k = keyStart; k < n; k += 2)
                    if (ArgN(k, a, b, c, d, e, f, g, h) is not Symbol ks || !KeyAccepted(entry, ks)) return null;
            }
            return entry;
        }
        return null;
    }

    /// <summary>Whether the keyword KS is one the entry accepts (it is not :ALLOW-OTHER-KEYS, which DISPATCHGF
    /// handles). A keyword accepted once is remembered by identity, so the same keyword in a later call is a
    /// reference comparison instead of a comparison of names as strings.</summary>
    private static bool KeyAccepted(CachedDispatch e, Symbol ks)
    {
        var known = e.KeyAcceptedSyms;
        if (known != null)
            for (int i = 0; i < known.Length; i++)
                if (ReferenceEquals(known[i], ks)) return true;
        var name = ks.Name;
        if (name == "ALLOW-OTHER-KEYS") return false;
        if (!e.KeyAny)
        {
            var names = e.KeyNames!;
            bool found = false;
            for (int j = 0; j < names.Length; j++)
                if (ReferenceEquals(names[j], name) || names[j] == name) { found = true; break; }
            if (!found) return false;
        }
        if (known == null || known.Length < 16)
        {
            var grown = new Symbol[(known?.Length ?? 0) + 1];
            if (known != null) Array.Copy(known, grown, known.Length);
            grown[^1] = ks;
            e.KeyAcceptedSyms = grown;
        }
        return true;
    }

    private static LispObject GFEntryArgs(GenericFunction gf, LispObject[] args)
    {
        int mode = MultipleValues.TakeMode();
        var n = gf.FrameNameField;
        if (n == null) { LispFunction.DropBorrow(); return DispatchGF(gf, args, mode); }
        Unsafe.SkipInit(out LispFunction.Frame fr);
        LispFunction.EnterArgs(ref fr, n, args);
        var r = DispatchGF(gf, args, mode);
        LispFunction.Leave(ref fr);
        return r;
    }

    /// <summary>One-argument entry point for generic-function calls, installed as the
    /// GF's arity-1 direct delegate so INVOKE1 reaches dispatch without building an
    /// argument array.
    ///
    /// Runs every cached shape that needs nothing but the single argument: a primary
    /// chain (with or without :before/:after), an EQL-specialized entry, and the slot
    /// reader shortcut. Everything else: a miss, :around methods, built-in
    /// combinations, an effective method built by the protocol, keyword checking,
    /// arity errors: builds the array and goes through DISPATCHGF unchanged, so this
    /// adds a fast path rather than a second dispatcher.</summary>
    private static LispObject DispatchGF1(GenericFunction gf, LispObject a, int mode = 0)
    {
        if (gf.DispatchFunction is LispFunction df1) return df1.Invoke(new[] { a });
        // The protocol route needs the argument array anyway; the check itself is one
        // static bool read until someone specialises one of the three.
        if (AnyInvocationProtocolCustomized && UsesInvocationProtocol(gf))
            return DispatchGFCore(gf, new[] { a });
        if (LooseFast1(gf, a) is { } sl)
            return mode != 0 ? sl.Fn.InvokeFast1M(a, mode) : sl.Fn.InvokeArgc(1, a, null, null, null);
        var entry = LooseEntry(gf, a, null, null, null, 1);
        if (entry != null)
        {
            if (entry.FallbackOnly && gf.FallbackFunction is { } fb1) return fb1.Invoke1(a);
            if (entry.PlainPrimaryChain)
            {
                NoteLoose(gf, entry, 1);
                return InvokeChainLoose(gf, entry.Primary, a, null, null, null, 1);
            }
            if (entry.PrimaryChainWithBeforeAfter)
            {
                ComboDispatchCalls++;
                NoteLooseCombo(gf, entry, 1);
                return InvokeCombinationLoose(gf, entry, a, null, null, null, 1);
            }
            if (entry.AroundPlainChain)
            {
                NoteLooseChain(gf, entry, 1, entry.AroundChain!);
                return InvokeChainLoose(gf, entry.AroundChain!, a, null, null, null, 1);
            }
            // EQL-specialized generic functions are cached only for one required
            // argument, so this is the only arity that can take them without an array.
            if (entry.HasEqlSpecializers)
            {
                NoteLooseEql(gf, entry);
                var eqlChain = EqlLooseChain(entry, a);
                if (eqlChain != null) return InvokeChainLoose(gf, eqlChain, a, null, null, null, 1);
            }
            // A cached slot-reader shortcut: the array path would only hand args[0] to
            // the same SLOTVALUEDIRECT. It is reached by every call of an accessor whose
            // generic function holds anything besides reader methods, since the
            // compile-time READERIC shortcut stands down for such a function.
            else if (entry.ReaderSlotIndex >= 0 && entry.EffectiveMethodFunction == null
                     && a is LispInstance readerInst)
                return SlotValueDirect(readerInst, entry.ReaderSlotIndex,
                                       entry.ReaderSlotName!, entry.ReaderSlotName!.Name);
        }
        return DispatchGF(gf, new[] { a }, mode);
    }

    /// <summary>The method chain a warm EQL-specialized cache entry runs for A, or null
    /// when the entry is not one the loose-argument path can take (:around/:before/:after,
    /// a built-in combination, or one of the slot reader/writer shortcuts) or no method
    /// applies. A matching EQL method runs at the head of the precomputed [eql-method,
    /// non-EQL primaries...] chain; with no match the non-EQL primaries are the whole
    /// chain. Mirrors the entry-selection half of DISPATCHGF's cache-hit path.</summary>
    private static List<LispMethod>? EqlLooseChain(CachedDispatch entry, LispObject a)
    {
        if (entry.EqlValues == null || entry.EqlChains == null) return null;
        if (entry.IsBuiltinCombination || entry.Around.Count != 0
            || entry.Before.Count != 0 || entry.After.Count != 0
            || entry.ReaderSlotIndex >= 0 || entry.WriterSlotIndex >= 0
            || entry.EffectiveMethodFunction != null)
            return null;
        var eqlValues = entry.EqlValues;
        for (int i = 0; i < eqlValues.Length; i++)
        {
            // Same comparison the array path uses: identity, then fixnum value,
            // then the general EQL for the mixed cases.
            var v = eqlValues[i];
            if (ReferenceEquals(a, v)
                || (a is Fixnum fa
                    ? v is Fixnum fv && fa.Value == fv.Value
                    : v is not Fixnum && IsTrueEql(a, v)))
                return entry.EqlChains[i];
        }
        // No EQL value matched: the class-specialized primaries are what applies.
        // An empty set is "no applicable method", which DISPATCHGF reports.
        return entry.Primary.Count > 0 ? entry.Primary : null;
    }

    /// <summary>Two-argument twin of DISPATCHGF1.</summary>
    private static LispObject DispatchGF2(GenericFunction gf, LispObject a, LispObject b, int mode = 0)
    {
        if (gf.DispatchFunction is LispFunction df2) return df2.Invoke(new[] { a, b });
        if (AnyInvocationProtocolCustomized && UsesInvocationProtocol(gf))
            return DispatchGFCore(gf, new[] { a, b });
        if (LooseFast(gf, a, b, 2) is { } sl)
            return mode != 0 ? sl.Fn.InvokeFast2M(a, b, mode) : sl.Fn.InvokeArgc(2, a, b, null, null);
        if (gf.EqlSigCache is { } sig2 && gf.LambdaListInfoSet && gf.RequiredCount == 2 && gf.OptionalCount == 0 && !gf.HasRest && !gf.HasKey
            && EqlSigLookup2(gf, sig2, a, b) is { } hit2
            && hit2.Around.Count == 0 && hit2.Before.Count == 0 && hit2.After.Count == 0
            && hit2.Primary.Count > 0 && hit2.EffectiveMethodFunction == null)
        {
            EqlSigLooseHits++;
            var first2 = hit2.Primary[0];
            if (first2.IgnoresNextMethodState)
                return mode != 0 ? first2.Function.InvokeFast2M(a, b, mode) : first2.Function.InvokeArgc(2, a, b, null, null);
            return InvokeChainLoose(gf, hit2.Primary, a, b, null, null, 2);
        }
        var entry = LooseEntry(gf, a, b, null, null, 2);
        if (entry != null)
        {
            if (entry.FallbackOnly && gf.FallbackFunction is { } fb2) return fb2.Invoke2(a, b);
            if (entry.WriterSlotIndex >= 0 && b is LispInstance writerInst)
                return SetSlotValueDirect(writerInst, entry.WriterSlotIndex,
                                          entry.WriterSlotName!.Name, a);
            if (entry.PlainPrimaryChain)
            {
                NoteLoose(gf, entry, 2);
                return InvokeChainLoose(gf, entry.Primary, a, b, null, null, 2);
            }
            if (entry.PrimaryChainWithBeforeAfter)
            {
                ComboDispatchCalls++;
                NoteLooseCombo(gf, entry, 2);
                return InvokeCombinationLoose(gf, entry, a, b, null, null, 2);
            }
            if (entry.AroundPlainChain)
            {
                NoteLooseChain(gf, entry, 2, entry.AroundChain!);
                return InvokeChainLoose(gf, entry.AroundChain!, a, b, null, null, 2);
            }
        }
        return DispatchGF(gf, new[] { a, b }, mode);
    }

    /// <summary>Three-argument twin of DISPATCHGF1.</summary>
    private static LispObject DispatchGF3(GenericFunction gf, LispObject a, LispObject b, LispObject c, int mode = 0)
    {
        if (gf.DispatchFunction is LispFunction df3) return df3.Invoke(new[] { a, b, c });
        if (AnyInvocationProtocolCustomized && UsesInvocationProtocol(gf))
            return DispatchGFCore(gf, new[] { a, b, c });
        var entry = LooseEntry(gf, a, b, c, null, 3);
        if (entry != null && LooseKeywordsOk(gf, entry, a, b, c, null, 3))
        {
            if (entry.PlainPrimaryChain)
                return InvokeChainLoose(gf, entry.Primary, a, b, c, null, 3, mode);
            if (entry.PrimaryChainWithBeforeAfter)
            {
                ComboDispatchCalls++;
                NoteLooseCombo(gf, entry, 3);
                return InvokeCombinationLoose(gf, entry, a, b, c, null, 3);
            }
            if (entry.AroundPlainChain)
            {
                NoteLooseChain(gf, entry, 3, entry.AroundChain!);
                return InvokeChainLoose(gf, entry.AroundChain!, a, b, c, null, 3);
            }
        }
        return DispatchGF(gf, new[] { a, b, c }, mode);
    }

    /// <summary>Run a one-primary-with-:before/:after combination on loose arguments.
    ///
    /// The auxiliary methods run purely for effect on the same arguments the primary
    /// gets -- CLHS 7.6.6.2: :before methods most specific first, then the primary,
    /// then :after methods least specific first, and the value is the primary's.
    /// None of them can reach CALL-NEXT-METHOD past the single primary, so the whole
    /// combination needs no arguments array; INVOKECHAINLOOSE handles the primary and
    /// its next-method state, and the auxiliaries invoke directly by arity.</summary>
    private static LispObject InvokeCombinationLoose(
        GenericFunction gf, CachedDispatch entry, LispObject a, LispObject? b,
        LispObject? c, LispObject? d, int argc)
    {
        if (entry.AuxAllIgnore) return InvokeComboIgnoring(entry, a, b, c, d, argc);
        ref var nm = ref Nm;
        var savedGf = nm.Gf;
        nm.Gf = gf;
        try
        {
            var before = entry.Before;
            for (int i = 0; i < before.Count; i++) InvokeLoose(before[i], a, b, c, d, argc);
            if (before.Count != 0) MultipleValues.Reset();
            var result = InvokeChainLoose(gf, entry.Primary, a, b, c, d, argc);
            var after = entry.After;
            if (after.Count == 0) return result;
            var held = MultipleValues.Hold(result);
            for (int i = 0; i < after.Count; i++) InvokeLoose(after[i], a, b, c, d, argc);
            MultipleValues.RestoreHeld(held);
            return result;
        }
        finally
        {
            nm.Gf = savedGf;
        }
    }

    /// <summary>Calls of the loose-argument entry points that reached a before/after combination through
    /// the dispatcher, rather than through a loose-cache slot or a call site cache. A diagnostic: the
    /// combination runs from a slot once the generic function has seen the class.</summary>
    public static long ComboDispatchCalls;

    /// <summary>The before/primary/after combination of ENTRY when none of its methods can reach the
    /// next-method state: each is called as it is, with nothing published and nothing to restore.</summary>
    private static LispObject InvokeComboIgnoring(
        CachedDispatch entry, LispObject a, LispObject? b, LispObject? c, LispObject? d, int argc)
    {
        if (argc == 1 && entry.Primary1 is { } p1)
        {
            var bf = entry.Before1!;
            for (int i = 0; i < bf.Length; i++) bf[i](a);
            if (bf.Length != 0) MultipleValues.Reset();
            var r1 = p1(a);
            var af = entry.After1!;
            if (af.Length == 0) return r1;
            var h1 = MultipleValues.Hold(r1);
            for (int i = 0; i < af.Length; i++) af[i](a);
            MultipleValues.RestoreHeld(h1);
            return r1;
        }
        if (argc == 2 && entry.Primary2 is { } p2)
        {
            var bf = entry.Before2!;
            for (int i = 0; i < bf.Length; i++) bf[i](a, b!);
            if (bf.Length != 0) MultipleValues.Reset();
            var r2 = p2(a, b!);
            var af = entry.After2!;
            if (af.Length == 0) return r2;
            var h2 = MultipleValues.Hold(r2);
            for (int i = 0; i < af.Length; i++) af[i](a, b!);
            MultipleValues.RestoreHeld(h2);
            return r2;
        }
        var before = entry.Before;
        for (int i = 0; i < before.Count; i++) before[i].Function.InvokeArgc(argc, a, b, c, d);
        if (before.Count != 0) MultipleValues.Reset();
        var result = entry.Primary[0].Function.InvokeArgc(argc, a, b, c, d);
        var after = entry.After;
        if (after.Count == 0) return result;
        var held = MultipleValues.Hold(result);
        for (int i = 0; i < after.Count; i++) after[i].Function.InvokeArgc(argc, a, b, c, d);
        MultipleValues.RestoreHeld(held);
        return result;
    }

    /// <summary>The combination of ENTRY as one function: its before methods, its primary chain and its
    /// after methods on the arguments it is called with. It is the method function of a loose-cache slot
    /// (so a call site that has seen the classes reaches it without the dispatcher), and the last link
    /// of an :around chain.</summary>
    internal static LispFunction BuildComboFunction(GenericFunction gf, CachedDispatch entry)
    {
        var fn = new LispFunction(args => args.Length >= 1 && args.Length <= 4
                ? InvokeCombinationLoose(gf, entry, args[0], args.Length > 1 ? args[1] : null,
                                         args.Length > 2 ? args[2] : null, args.Length > 3 ? args[3] : null, args.Length)
                : InvokeStandardCombination(gf, entry.Before, entry.Primary, entry.After, args),
            gf.Name.Name, -1);
        fn.SetDirectDelegate((Func<LispObject, LispObject>)(a => InvokeCombinationLoose(gf, entry, a, null, null, null, 1)));
        fn.SetDirectDelegate((Func<LispObject, LispObject, LispObject>)((a, b) => InvokeCombinationLoose(gf, entry, a, b, null, null, 2)));
        fn.SetDirectDelegate((Func<LispObject, LispObject, LispObject, LispObject>)((a, b, c) => InvokeCombinationLoose(gf, entry, a, b, c, null, 3)));
        fn.SetDirectDelegate((Func<LispObject, LispObject, LispObject, LispObject, LispObject>)((a, b, c, d) => InvokeCombinationLoose(gf, entry, a, b, c, d, 4)));
        if (entry.AuxAllIgnore)
        {
            var b1 = new Func<LispObject, LispObject>?[entry.Before.Count]; var a1 = new Func<LispObject, LispObject>?[entry.After.Count];
            var b2 = new Func<LispObject, LispObject, LispObject>?[entry.Before.Count]; var a2 = new Func<LispObject, LispObject, LispObject>?[entry.After.Count];
            bool ok1 = true, ok2 = true;
            for (int i = 0; i < b1.Length; i++) { b1[i] = entry.Before[i].Function.PlainFunc1; b2[i] = entry.Before[i].Function.PlainFunc2; ok1 &= b1[i] != null; ok2 &= b2[i] != null; }
            for (int i = 0; i < a1.Length; i++) { a1[i] = entry.After[i].Function.PlainFunc1; a2[i] = entry.After[i].Function.PlainFunc2; ok1 &= a1[i] != null; ok2 &= a2[i] != null; }
            var pf = entry.Primary[0].Function;
            if (ok1 && pf.PlainFunc1 != null) { entry.Before1 = b1!; entry.After1 = a1!; entry.Primary1 = pf.PlainFunc1; }
            if (ok2 && pf.PlainFunc2 != null) { entry.Before2 = b2!; entry.After2 = a2!; entry.Primary2 = pf.PlainFunc2; }
        }
        return fn;
    }

    /// <summary>Put the combination of ENTRY in GF's loose cache, as NOTELOOSE does for a single
    /// method, when the cache is keyed on the classes the entry is.</summary>
    private static void NoteLooseCombo(GenericFunction gf, CachedDispatch entry, int argc)
    {
        if (entry.ComboFn is not { } fn || entry.Loose != null) return;
        var types = entry.ArgTypes;
        int known = gf.LooseKnown(argc);
        if (known > 2 || types.Length != known) return;
        var sl = new GenericFunction.LooseSlot(types[0], known > 1 ? types[1] : null, fn);
        sl.Direct1 = fn.PlainFunc1; sl.Direct2 = fn.PlainFunc2;
        entry.Loose = sl;
        gf.AddLoose(sl);
    }

    /// <summary>Invoke one method on loose arguments, by arity.</summary>
    private static void InvokeLoose(
        LispMethod m, LispObject a, LispObject? b, LispObject? c, LispObject? d, int argc)
    {
        var fn = m.Function;
        if (m.IgnoresNextMethodState) { fn.InvokeArgc(argc, a, b, c, d); return; }
        // An auxiliary method has no next method, whatever the state around it has.
        ref var nm = ref Nm;
        var savedMethod = nm.Method;
        var savedChain = nm.Chain;
        var savedArgs = nm.Args;
        var savedFallback = nm.Fallback;
        var savedNmp = nm.CapturedNmp;
        var savedCnm = nm.CapturedCnm;
        var savedArg0 = nm.Arg0;
        var savedArg1 = nm.Arg1;
        var savedArg2 = nm.Arg2;
        var savedArg3 = nm.Arg3;
        var savedArgc = nm.Argc;
        nm.Method = m;
        nm.Chain = null;
        nm.Args = null;
        nm.Arg0 = a;
        nm.Arg1 = b;
        nm.Arg2 = c;
        nm.Arg3 = d;
        nm.Argc = argc;
        nm.Fallback = null;
        nm.CapturedNmp = _defaultNmp;
        nm.CapturedCnm = null;
        try { fn.InvokeArgc(argc, a, b, c, d); }
        finally
        {
            nm.Method = savedMethod;
            nm.Chain = savedChain;
            nm.Args = savedArgs;
            nm.Arg0 = savedArg0;
            nm.Arg1 = savedArg1;
            nm.Arg2 = savedArg2;
            nm.Arg3 = savedArg3;
            nm.Argc = savedArgc;
            nm.Fallback = savedFallback;
            nm.CapturedNmp = savedNmp;
            nm.CapturedCnm = savedCnm;
        }
    }

    private static void InvokeAux(LispMethod m, LispObject[] args)
    {
        if (m.IgnoresNextMethodState) { m.Function.Invoke(args); return; }
        ref var nm = ref Nm;
        var savedMethod = nm.Method;
        var savedChain = nm.Chain;
        var savedArgs = nm.Args;
        var savedFallback = nm.Fallback;
        var savedNmp = nm.CapturedNmp;
        var savedCnm = nm.CapturedCnm;
        nm.Method = m;
        nm.Chain = null;
        nm.Args = args;
        nm.Fallback = null;
        nm.CapturedNmp = _defaultNmp;
        nm.CapturedCnm = null;
        try { m.Function.Invoke(args); }
        finally
        {
            nm.Method = savedMethod;
            nm.Chain = savedChain;
            nm.Args = savedArgs;
            nm.Fallback = savedFallback;
            nm.CapturedNmp = savedNmp;
            nm.CapturedCnm = savedCnm;
        }
    }

    /// <summary>Four-argument twin of DISPATCHGF1. The arity cliff was real: a
    /// generic function of 1-3 arguments allocated nothing on a warm cache while
    /// one of 4 allocated 72 B a call, purely because the loose path stopped at
    /// three. SHARED-INITIALIZE reaches it on every (instance slot-names . initargs)
    /// call with one initarg pair.</summary>
    private static LispObject DispatchGF4(
        GenericFunction gf, LispObject a, LispObject b, LispObject c, LispObject d, int mode = 0)
    {
        if (gf.DispatchFunction is LispFunction df4) return df4.Invoke(new[] { a, b, c, d });
        if (AnyInvocationProtocolCustomized && UsesInvocationProtocol(gf))
            return DispatchGFCore(gf, new[] { a, b, c, d });
        var entry = LooseEntry(gf, a, b, c, d, 4);
        if (entry != null && LooseKeywordsOk(gf, entry, a, b, c, d, 4))
        {
            if (entry.PlainPrimaryChain)
                return InvokeChainLoose(gf, entry.Primary, a, b, c, d, 4, mode);
            if (entry.PrimaryChainWithBeforeAfter)
            {
                ComboDispatchCalls++;
                NoteLooseCombo(gf, entry, 4);
                return InvokeCombinationLoose(gf, entry, a, b, c, d, 4);
            }
            if (entry.AroundPlainChain)
            {
                NoteLooseChain(gf, entry, 4, entry.AroundChain!);
                return InvokeChainLoose(gf, entry.AroundChain!, a, b, c, d, 4);
            }
        }
        return DispatchGF(gf, new[] { a, b, c, d }, mode);
    }


    /// <summary>Whether the keyword portion of a loose call (ARGC arguments, the keywords starting at
    /// the generic function's first keyword position) is one the entry accepts, so the call may run
    /// without an argument array. False sends the call to DISPATCHGF, which reports an odd count, a
    /// non-symbol key, an unknown keyword, and honours :ALLOW-OTHER-KEYS.</summary>
    private static bool LooseKeywordsOk(GenericFunction gf, CachedDispatch e,
        LispObject a, LispObject? b, LispObject? c, LispObject? d, int argc)
    {
        if (!(gf.LambdaListInfoSet && gf.HasKey && !gf.HasAllowOtherKeys)) return true;
        int keyStart = gf.RequiredCount + gf.OptionalCount;
        if (argc <= keyStart) return true;
        if (((argc - keyStart) & 1) != 0) return false;
        if (!e.KeyReady) PrepareLooseKeys(gf, e);
        if (e.KeyUnsupported) return false;
        for (int i = keyStart; i < argc; i += 2)
        {
            var k = i == 0 ? a : i == 1 ? b : i == 2 ? c : d;
            if (k is not Symbol ks || !KeyAccepted(e, ks)) return false;
        }
        return true;
    }

    private static void PrepareLooseKeys(GenericFunction gf, CachedDispatch e)
    {
        var names = new List<string>();
        bool any = false;
        void AddList(List<LispMethod>? ms)
        {
            if (ms == null) return;
            for (int i = 0; i < ms.Count; i++)
            {
                var m = ms[i];
                if (m.HasAllowOtherKeys || (m.HasRest && !m.HasKey)) any = true;
                names.AddRange(m.KeywordNames);
            }
        }
        if (e.Applicable is { } appl) AddList(appl);
        else { AddList(e.Around); AddList(e.Before); AddList(e.Primary); AddList(e.After); }
        names.AddRange(gf.KeywordNames);
        e.KeyUnsupported = e.EqlMethods != null || e.HasEqlSpecializers;
        e.KeyAny = any;
        e.KeyNames = names.ToArray();
        e.KeyReady = true;
    }

    /// <summary>The cache entry for these loose arguments, from the front cache or the
    /// table behind it, or null when there is none or when this call must go through
    /// DISPATCHGF anyway (keyword checking, or an argument count DISPATCHGF reports).
    /// The caller decides whether the entry's shape is one it can run.
    ///
    /// The classes of the dispatched arguments are computed once, up front: an entry
    /// holds the classes of the required arguments (an entry may hold fewer classes
    /// than the call has arguments, so the rest are ignored, the same rule DISPATCHGF's
    /// own scan uses).</summary>
    private static CachedDispatch? LooseEntry(
        GenericFunction gf, LispObject a, LispObject? b, LispObject? c, LispObject? d, int argc)
    {
        var dcache = gf.DispatchCache;
        if (dcache == null) return null;
        // Keyword checking and an argument count DISPATCHGF reports as an error
        // (INVOKE2 on a one-argument generic function would otherwise match an entry
        // keyed on its one argument) both leave KNOWN at 0.
        int known = gf.LooseKnown(argc);
        if (known == 0) return null;
        int epoch = ClassRegistry.Epoch;
        var ca = LooseArgClass(a, epoch);
        var cb = known > 1 ? LooseArgClass(b!, epoch) : null;
        var cc = known > 2 ? LooseArgClass(c!, epoch) : null;
        var cd = known > 3 ? LooseArgClass(d!, epoch) : null;
        for (int i = 0; i < dcache.Length; i++)
        {
            var entry = dcache[i];
            var types = entry.ArgTypes;
            int n = types.Length;
            if (n == 0 || n > known) continue;
            if (!ReferenceEquals(types[0], ca)) continue;
            if (n > 1 && !ReferenceEquals(types[1], cb)) continue;
            if (n > 2 && !ReferenceEquals(types[2], cc)) continue;
            if (n > 3 && !ReferenceEquals(types[3], cd)) continue;
            // Nothing else in the cache can match these classes.
            return entry;
        }
        var table = gf.DispatchByClasses;
        if (table == null || table.Width > known || table.Epoch != GenericFunction.MethodEpoch)
            return null;
        int w = table.Width;
        return table.Lookup(ca, w > 1 ? cb : null, w > 2 ? cc : null, w > 3 ? cd : null);
    }

    /// <summary>The entry for these arguments in GF's LOOSECACHE, or null.</summary>
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    private static GenericFunction.LooseSlot? LooseFast(GenericFunction gf, LispObject a, LispObject? b, int argc)
    {
        var lc = gf.LooseCache;
        if (lc == null) return null;
        int known = gf.LooseKnown(argc);
        if (known == 0 || known > 2) return null;
        int epoch = ClassRegistry.Epoch;
        var ca = LooseArgClass(a, epoch);
        var cb = known > 1 ? LooseArgClass(b!, epoch) : null;
        int mask = lc.Length - 1;
        int i = GenericFunction.LooseIndex(ca, cb, mask);
        for (int n = 0; n < GenericFunction.LooseProbes; n++, i = (i + 1) & mask)
        {
            var sl = lc[i];
            if (sl == null) return null;
            if (ReferenceEquals(sl.C0, ca) && ReferenceEquals(sl.C1, cb))
                return sl.EqlKeys == null ? sl : sl.PickEql(a);
        }
        return null;
    }

    /// <summary>LOOSEFAST for one argument. The slot of the first class looked up
    /// in the cache is tried before the hash probe.</summary>
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    private static GenericFunction.LooseSlot? LooseFast1(GenericFunction gf, LispObject a)
    {
        var ca = LooseArgClass(a, ClassRegistry.Epoch);
        var sl = gf.LooseFront;
        if (sl == null || !ReferenceEquals(sl.C0, ca))
        {
            sl = LooseProbe1(gf, ca);
            if (sl == null) return null;
        }
        return sl.EqlKeys == null ? sl : sl.PickEql(a);
    }

    private static GenericFunction.LooseSlot? LooseProbe1(GenericFunction gf, LispClass? ca)
    {
        var lc = gf.LooseCache;
        if (lc == null || gf.LooseKnown(1) != 1) return null;
        int mask = lc.Length - 1;
        int i = GenericFunction.LooseIndex(ca, null, mask);
        for (int n = 0; n < GenericFunction.LooseProbes; n++, i = (i + 1) & mask)
        {
            var sl = lc[i];
            if (sl == null) return null;
            if (ReferenceEquals(sl.C0, ca) && sl.C1 == null)
            {
                if (gf.LooseFront == null) gf.SetLooseFront(sl, lc);
                return sl;
            }
        }
        return null;
    }

    /// <summary>Whether a warm EQL-specialized entry can live in the loose cache: the
    /// shape EQLLOOSECHAIN takes, every chain's first method called as it is, and
    /// EQL values whose EQL is identity or a fixnum compare.</summary>
    private static bool EqlLooseEligible(CachedDispatch entry)
    {
        if (entry.EqlValues == null || entry.EqlChains == null || entry.ArgTypes.Length != 1) return false;
        if (entry.IsBuiltinCombination || entry.Around.Count != 0
            || entry.Before.Count != 0 || entry.After.Count != 0
            || entry.ReaderSlotIndex >= 0 || entry.WriterSlotIndex >= 0
            || entry.EffectiveMethodFunction != null)
            return false;
        if (entry.Primary.Count > 0 && !entry.Primary[0].IgnoresNextMethodState) return false;
        if (entry.Primary.Count == 0 && entry.EqlChains.Length == 0) return false;
        foreach (var v in entry.EqlValues)
            if (!(v is Fixnum || v is Symbol || v is Nil || v is T))
                return false;
        foreach (var chain in entry.EqlChains)
            if (!chain[0].IgnoresNextMethodState) return false;
        return true;
    }

    private static void NoteLooseEql(GenericFunction gf, CachedDispatch entry)
    {
        if (entry.Loose != null || gf.LooseCache == null || gf.LooseKnown(1) != 1
            || !EqlLooseEligible(entry))
            return;
        var c0 = entry.ArgTypes[0];
        var chains = entry.EqlChains!;
        var hits = new GenericFunction.LooseSlot[chains.Length];
        for (int i = 0; i < chains.Length; i++)
            hits[i] = new GenericFunction.LooseSlot(c0, null, chains[i][0].Function);
        bool noDefault = entry.Primary.Count == 0;
        var fn = noDefault ? chains[0][0].Function : entry.Primary[0].Function;
        var sl = new GenericFunction.LooseSlot(c0, fn, noDefault, (LispObject[])entry.EqlValues!.Clone(), hits);
        entry.Loose = sl;
        gf.AddLoose(sl);
    }

    /// <summary>The chain CHAIN of ENTRY as one function that runs it on loose arguments the way
    /// INVOKECHAINLOOSE does, for a loose-cache slot whose first method needs the next-method state
    /// (so cannot be the slot function itself).</summary>
    internal static long ChainClosureCalls;

    private static LispFunction BuildChainFunction(GenericFunction gf, List<LispMethod> chain)
    {
        var fn = new LispFunction(args => args.Length >= 1 && args.Length <= 4
                ? InvokeChainLoose(gf, chain, args[0], args.Length > 1 ? args[1] : null,
                                   args.Length > 2 ? args[2] : null, args.Length > 3 ? args[3] : null, args.Length)
                : InvokeWithNextMethods(chain, 0, args, null, gf),
            gf.Name.Name, -1);
        fn.SetDirectDelegate((Func<LispObject, LispObject>)(a => { ChainClosureCalls++; return InvokeChainLoose(gf, chain, a, null, null, null, 1); }));
        fn.SetDirectDelegate((Func<LispObject, LispObject, LispObject>)((a, b) => { ChainClosureCalls++; return InvokeChainLoose(gf, chain, a, b, null, null, 2); }));
        return fn;
    }

    private static void NoteLooseChain(GenericFunction gf, CachedDispatch entry, int argc, List<LispMethod> chain)
    {
        var types = entry.ArgTypes;
        int known = gf.LooseKnown(argc);
        if (known > 2 || types.Length != known) return;
        var sl = entry.Loose;
        if (sl == null)
        {
            if (chain[0].IgnoresNextMethodState)
                sl = new GenericFunction.LooseSlot(types[0], known > 1 ? types[1] : null, chain[0].Function);
            else
            {
                var fn = BuildChainFunction(gf, chain);
                sl = new GenericFunction.LooseSlot(types[0], known > 1 ? types[1] : null, fn);
                sl.Direct1 = fn.PlainFunc1; sl.Direct2 = fn.PlainFunc2;
                sl.ChainGf = gf; sl.Chain = chain;
            }
            entry.Loose = sl;
        }
        gf.AddLoose(sl);
    }

    private static void NoteLoose(GenericFunction gf, CachedDispatch entry, int argc)
    {
        var first = entry.Primary[0];
        if (!first.IgnoresNextMethodState) { NoteLooseChain(gf, entry, argc, entry.Primary); return; }
        var types = entry.ArgTypes;
        int known = gf.LooseKnown(argc);
        if (known > 2 || types.Length != known) return;
        var fn = first.Function;
        var sl = entry.Loose;
        if (sl == null || !ReferenceEquals(sl.Fn, fn))
            entry.Loose = sl = new GenericFunction.LooseSlot(types[0], known > 1 ? types[1] : null, fn);
        gf.AddLoose(sl);
    }

    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    private static LispClass? LooseArgClass(LispObject obj, int epoch)
    {
        if (obj is LispInstance inst) return inst.Class;
        if (LispStruct.TryAs(obj, out var st) && st.TypeName.ClassMemo is { } memo && memo.Epoch == epoch)
            return memo.AsClass;
        if (obj is Fixnum && _dcFixnum is { } fc) return fc;
        return LooseBuiltinClass(obj);
    }

    // The common built-in arguments from ArgDispatchClass's memos, without its type
    // switch. Kept out of line so the instance and structure tests above stay small.
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
    private static LispClass? LooseBuiltinClass(LispObject obj)
    {
        if (obj is Cons) { if (_dcCons is { } c) return c; }
        else if (obj is Nil) { if (_dcNull is { } c) return c; }
        else if (obj is Symbol) { if (_dcSymbol is { } c) return c; }
        else if (obj is Fixnum) { if (_dcFixnum is { } c) return c; }
        else if (obj is LispFunction lf && lf.GetType() == typeof(LispFunction)) { if (_dcFunction is { } c) return c; }
        else if (obj is LispStream st) { if (StreamDispatchClass(st) is { } c) return c; }
        return ArgDispatchClass(obj);
    }

    /// <summary>Run CHAIN[0] on ARGC loose arguments with the next-method state a method
    /// body expects. The counterpart of INVOKESTANDARDCOMBINATION for the callers that
    /// hold the arguments rather than an array. A one-method chain has nowhere for
    /// CALL-NEXT-METHOD to go, so the body must see the default closures; a longer one
    /// leaves the captured slots empty, which is how CAPTUREDCNM knows to build from the
    /// chain state (an EQL-specialized method followed by the class-specialized primaries
    /// is the case that has more than one). The arguments of the current invocation are
    /// published lazily: only CALL-NEXT-METHOD with no arguments needs them as a list,
    /// and it materialises them from the loose slots through CURRENTGFARGS.</summary>
    private static unsafe LispObject InvokeChainLoose(
        GenericFunction gf, List<LispMethod> primary, LispObject a, LispObject? b,
        LispObject? c, LispObject? d, int argc, int mode = 0)
    {
        var first = primary[0];
        // A body that cannot reach the next-method state is called as it is: nothing
        // it runs reads the state, and the rest of the chain is reachable only through
        // CALL-NEXT-METHOD from it.
        if (first.IgnoresNextMethodState)
        {
            if (mode == 0) return first.Function.InvokeArgc(argc, a, b, c, d);
            return argc == 3 ? first.Function.InvokeFast3M(a, b!, c!, mode)
                             : first.Function.InvokeFast4M(a, b!, c!, d!, mode);
        }
        return InvokeChainLooseWithState(gf, primary, first, a, b, c, d, argc);
    }

    [MethodImpl(MethodImplOptions.NoInlining)]
    private static unsafe LispObject InvokeChainLooseWithState(
        GenericFunction gf, List<LispMethod> primary, LispMethod first, LispObject a, LispObject? b,
        LispObject? c, LispObject? d, int argc)
    {
        // The invocation's next-method state lives in this frame, and the thread points at it
        // for the duration of the call: entering is filling a local and one pointer write, and
        // leaving puts the previous pointer back. Nothing of the enclosing invocation's state
        // is saved or restored, because nothing of it is written.
        NextMethodState st = default;
        st.Gf = gf;
        st.Method = first;
        st.Chain = primary;
        st.Index = 1;
        st.Arg0 = a;
        st.Arg1 = b;
        st.Arg2 = c;
        st.Arg3 = d;
        st.Argc = argc;
        // Leave the slot empty so a capture builds from this chain state.
        if (primary.Count == 1) st.CapturedNmp = _defaultNmp;
        NextMethodFramePushes++;
        st.Prev = _nmTop;
        _nmTop = (nint)Unsafe.AsPointer(ref st);
        try
        {
            return InvokePlainArgc(first.Function, argc, a, b, c, d);
        }
        finally
        {
            _nmTop = st.Prev;
        }
    }

    private static LispObject DispatchGF(GenericFunction gf, LispObject[] args, int mode = 0)
    {
        // A discriminating function installed on this generic function replaces
        // dispatch entirely -- applicable methods, the cache and the combination are
        // all its business now. Checked at every entry point, arity fast paths
        // included, or an installed function would be bypassed by exactly the calls
        // that are most common. Null on every generic function until something
        // installs one, so the cost on the usual path is a field read.
        if (gf.DispatchFunction is LispFunction dfN) return dfN.Invoke(args);
        if (ArrayFastEntry(gf, args) is { } fast)
        {
            // A body that cannot reach the next-method state runs as it is (as INVOKECHAINLOOSE does).
            var first = fast.Primary[0];
            if (first.IgnoresNextMethodState) return InvokeArrayM(first.Function, args, mode);
            return InvokeStandardCombination(gf, fast.Before, fast.Primary, fast.After, args, mode);
        }
        return DispatchGFCore(gf, args, mode);
    }

    /// <summary>The cache entry DISPATCHGFCORE would run for ARGS when that is a plain chain of primary
    /// methods (no :around/:before/:after, no EQL, no built-in combination, no slot shortcut), found
    /// without entering DISPATCHGFCORE, whose frame is large; or null, and the caller takes the full
    /// dispatcher. Keywords are checked against the entry, and anything the full dispatcher reports
    /// (too few or too many arguments, an odd keyword portion, an unknown keyword) is left to it.</summary>
    private static CachedDispatch? ArrayFastEntry(GenericFunction gf, LispObject[] args)
    {
        if (!gf.LambdaListInfoSet) return null;
        var dcache = gf.DispatchCache;
        if (dcache == null) return null;
        int req = gf.RequiredCount, opt = gf.OptionalCount, n = args.Length;
        if (n < req) return null;
        if (n > req + opt && !gf.HasRest && !gf.HasKey) return null;
        int epoch = ClassRegistry.Epoch;
        for (int e = 0; e < dcache.Length; e++)
        {
            var entry = dcache[e];
            var types = entry.ArgTypes;
            if (types.Length > n) continue;
            bool match = true;
            for (int i = 0; i < types.Length; i++)
                if (!ReferenceEquals(LooseArgClass(args[i], epoch), types[i])) { match = false; break; }
            if (!match) continue;
            if (!entry.PlainPrimaryChain || entry.FallbackOnly || entry.EffectiveMethodFunction != null)
                return null;
            if (gf.HasKey && !gf.HasAllowOtherKeys && n > req + opt && !ArrayKeywordsOk(gf, entry, args, req + opt))
                return null;
            return entry;
        }
        return null;
    }

    private static bool ArrayKeywordsOk(GenericFunction gf, CachedDispatch e, LispObject[] args, int keyStart)
    {
        if (((args.Length - keyStart) & 1) != 0) return false;
        if (!e.KeyReady) PrepareLooseKeys(gf, e);
        if (e.KeyUnsupported) return false;
        for (int i = keyStart; i < args.Length; i += 2)
            if (args[i] is not Symbol ks || !KeyAccepted(e, ks)) return false;
        return true;
    }


    /// <summary>dotcl.s own dispatch with the discriminating-function check skipped.
    /// COMPUTE-DISCRIMINATING-FUNCTION.s default method hands this back, so a user
    /// method that calls CALL-NEXT-METHOD and installs the result gets standard
    /// dispatch instead of looping back through the function it just installed.</summary>
    /// <summary>Whether METHOD has an EQL specializer and could apply to some call whose
    /// arguments have the classes ARGS have: its class specializers match, and each EQL
    /// value is of the class of the argument there (an EQL value can only be matched by
    /// an object of its own class). When no EQL method can, the call's effective methods
    /// depend on the classes alone, and are cached by them.</summary>
    private static bool EqlMethodMayApply(LispMethod method, LispObject[] args)
    {
        bool hasEql = false;
        var specs = method.Specializers;
        for (int i = 0; i < specs.Length; i++)
        {
            var spec = specs[i];
            if (EqlSpecializerValue(spec) is { } v)
            {
                hasEql = true;
                if (i >= args.Length) return false;
                if (!ReferenceEquals(ArgDispatchClass(args[i]), ArgDispatchClass(v))) return false;
            }
            else if (spec is LispClass cls)
            {
                if (i >= args.Length) return false;
                if (cls.Name.Name == "T") continue;
                var argClass = ArgDispatchClass(args[i]);
                if (argClass != null)
                {
                    bool found = false;
                    foreach (var c in argClass.ClassPrecedenceList)
                        if (ReferenceEquals(c, cls)) { found = true; break; }
                    if (!found && !DotNetVarianceApplicable(cls, argClass)) return false;
                }
            }
        }
        return hasEql;
    }

    internal static LispObject DispatchGFCore(GenericFunction gf, LispObject[] args, int mode = 0)
    {
        // Arity check: signal program-error for too few/too many arguments
        int requiredCount = gf.LambdaListInfoSet ? gf.RequiredCount : (gf.Arity >= 0 ? gf.Arity : 0);
        // A generic function with no required parameters has nothing to dispatch on:
        // every call sees the same applicable set, so the cache key is the empty class
        // vector and the entry matches unconditionally. Only when the lambda list is
        // actually known -- with LAMBDALISTINFOSET false and no arity, REQUIREDCOUNT is
        // 0 because nothing was recorded, not because the function takes no arguments,
        // and an empty key would then match calls that really do dispatch.
        bool zeroDispatch = gf.LambdaListInfoSet && gf.RequiredCount == 0;
        if (requiredCount > 0 && args.Length < requiredCount)
            throw new LispErrorException(new LispProgramError(
                $"{gf.Name.Name}: too few arguments ({args.Length}), expected at least {requiredCount}"));
        // Check max args: if GF has no &rest and no &key, reject excess arguments
        if (gf.LambdaListInfoSet && !gf.HasRest && !gf.HasKey)
        {
            int maxArgs = gf.RequiredCount + gf.OptionalCount;
            if (args.Length > maxArgs)
                throw new LispErrorException(new LispProgramError(
                    $"{gf.Name.Name}: too many arguments ({args.Length}), expected at most {maxArgs}"));
        }

        // Cache check: N-way polymorphic inline cache. Scan the recent
        // dispatches for one whose argument classes match this call, then fall into
        // the (unchanged) hit logic below. The old single-entry cache missed on every
        // alternation between 2+ classes at a call site (3.5-4.6x on poly sites).
        CachedDispatch? cached = null;
        {
            var dcache = gf.DispatchCache;
            if (dcache != null)
            {
                foreach (var entry in dcache)
                {
                    var cachedTypes = entry.ArgTypes;
                    if (cachedTypes.Length > args.Length) continue;
                    bool match = true;
                    for (int i = 0; i < cachedTypes.Length; i++)
                    {
                        if (!ReferenceEquals(ArgDispatchClass(args[i]), cachedTypes[i]))
                        { match = false; break; }
                    }
                    if (match) { cached = entry; break; }
                }
            }
            // Not among the recent ones: the per-class table remembers the rest, so
            // the applicable methods are not recomputed for a class seen before.
            cached ??= DispatchTableHit(gf, args);
        }
        if (cached == null && gf.EqlSigCache is { } sigCache && args.Length >= requiredCount)
        {
            var hit = EqlSigLookup(gf, sigCache, args);
            if (hit != null)
            {
                if (gf.LambdaListInfoSet && gf.HasKey && !gf.HasAllowOtherKeys
                    && args.Length > gf.RequiredCount + gf.OptionalCount)
                    ValidateGenericKeywords(gf, hit.Applicable!, args);
                if (hit.Around.Count > 0)
                    return InvokeAroundCombination(gf, hit.Around, hit.Before, hit.Primary, hit.After, args);
                return InvokeStandardCombination(gf, hit.Before, hit.Primary, hit.After, args);
            }
        }
        if (cached != null)
        {
                if (cached.FallbackOnly)
                    return gf.FallbackFunction is { } cachedFallback
                        ? cachedFallback.Invoke(args) : CallNoApplicableMethod(gf, args);
                // The AMOP route: this generic function's effective method for these
                // argument classes was built by the protocol on the miss below.
                if (cached.EffectiveMethodFunction is { } cachedEmf)
                    return cachedEmf.Invoke(args);
                // Item2: specialized standard slot reader: read the slot directly,
                // skipping keyword/eql checks and effective-method construction. The cache
                // entry was only stored for this shape (1 dispatch arg, single accessor
                // primary, no aux methods, standard metaclass, instance-allocated slot), so
                // args[0] is a LispInstance of ArgTypes[0] and ReaderSlotIndex is its slot.
                if (cached.ReaderSlotIndex >= 0 && args[0] is LispInstance readerInst)
                    return SlotValueDirect(readerInst, cached.ReaderSlotIndex,
                                           cached.ReaderSlotName!, cached.ReaderSlotName!.Name);
                // Item2b: specialized standard slot writer: write the slot directly.
                // (setf accessor) is arity 2: object = args[1], new value = args[0].
                if (cached.WriterSlotIndex >= 0 && args.Length >= 2 && args[1] is LispInstance writerInst)
                    return SetSlotValueDirect(writerInst, cached.WriterSlotIndex,
                                              cached.WriterSlotName!.Name, args[0]);
                // Keyword validation must run on the cache-hit path too: a warm
                // monomorphic cache otherwise skips the unknown-keyword check that the
                // cache-miss path performs (ANSI DEFMETHOD.ERROR.14/15).
                //
                // Only when a keyword was actually passed. The applicable list below
                // is collected into a fresh List whose sole use is this check, and the
                // check answers immediately when the call has no keyword portion --
                // so a plain call to a generic function that merely HAS &key was
                // building a list, and its backing array, for nothing.
                if (gf.LambdaListInfoSet && gf.HasKey && !gf.HasAllowOtherKeys
                    && args.Length > gf.RequiredCount + gf.OptionalCount)
                    ValidateGenericKeywords(gf, cached, args);
                // For EQL specializers: check if any EQL method matches (takes
                // priority: the cache is only stored for single-required-arg GFs,
                // where an applicable EQL method is always the most specific and at
                // most one EQL value can match; see the cache-store comment).
                if (cached.HasEqlSpecializers && cached.EqlValues != null)
                {
                    int eqlIdx = -1;
                    var eqlValues = cached.EqlValues;
                    var a0 = args[0];
                    for (int i = 0; i < eqlValues.Length; i++)
                    {
                        // Fast eql: identity (symbols/keywords/interned values) or
                        // fixnum value compare; a fixnum is never eql to a
                        // non-fixnum, so only mixed non-fixnum pairs (floats,
                        // chars, ...) take the generic IsTrueEql.
                        var v = eqlValues[i];
                        if (ReferenceEquals(a0, v)
                            || (a0 is Fixnum fa
                                ? v is Fixnum fv && fa.Value == fv.Value
                                : v is not Fixnum && IsTrueEql(a0, v)))
                        { eqlIdx = i; break; }
                    }
                    if (eqlIdx >= 0)
                    {
                        var eqlMatch = cached.EqlMethods![eqlIdx];
                        // Fast path: no around/before/after and no non-EQL primaries
                        // -> invoke EQL method directly with minimal overhead
                        if (cached.Around.Count == 0 && cached.Before.Count == 0
                            && cached.After.Count == 0 && cached.Primary.Count == 0)
                        {
                            var savedGf = _currentGF;
                            var savedMethod = _currentMethod;
                            var savedChain = _nextMethodChain;
                            var savedIndex = _nextMethodIndex;
                            var savedArgs = _currentGFArgs;
                            var savedFallback = _nextMethodFallback;
                            var savedNmp = _capturedNmp;
                            var savedCnm = _capturedCnm;
                            _currentGF = gf;
                            _currentMethod = eqlMatch;
                            _nextMethodChain = null;
                            _nextMethodIndex = 0;
                            _currentGFArgs = args;
                            _nextMethodFallback = null;
                            // A capture here is this invocation's, not an enclosing one.
                            _capturedNmp = null;
                            _capturedCnm = null;
                            try
                            {
                                return eqlMatch.Function.Invoke(args);
                            }
                            finally
                            {
                                _currentGF = savedGf;
                                _currentMethod = savedMethod;
                                _nextMethodChain = savedChain;
                                _nextMethodIndex = savedIndex;
                                _currentGFArgs = savedArgs;
                                _nextMethodFallback = savedFallback;
                                _capturedNmp = savedNmp;
                                _capturedCnm = savedCnm;
                            }
                        }
                        // General case: use the precomputed [eql-method, non-EQL
                        // primaries...] chain: no per-hit list building.
                        var eqlPrimary = cached.EqlChains![eqlIdx];
                        if (cached.Around.Count > 0)
                            return InvokeAroundCombination(gf, cached, eqlPrimary, args);
                        return InvokeStandardCombination(gf, cached.Before, eqlPrimary, cached.After, args);
                    }
                    // No EQL match: fall through to cached non-EQL result
                }
                // EQL cache with no matching EQL method and no non-EQL primaries:
                // mirror the miss path (no-applicable -> fallback fn or error;
                // applicable-but-no-primary -> error). Non-EQL caches always have
                // >= 1 primary (the miss path throws before storing otherwise).
                if (cached.HasEqlSpecializers && cached.Primary.Count == 0)
                {
                    if (cached.Around.Count == 0 && cached.Before.Count == 0
                        && cached.After.Count == 0)
                    {
                        if (gf.FallbackFunction != null)
                            return gf.FallbackFunction.Invoke(args);
                        return CallNoApplicableMethod(gf, args);
                    }
                    return CallNoPrimaryMethod(gf, args);
                }
                // Cache hit: reuse sorted method lists
                if (cached.IsBuiltinCombination && cached.BuiltinCombined != null)
                    return InvokeBuiltinCombination(gf, cached.BuiltinCombined, cached.BuiltinAround!, args);
                if (cached.IsBuiltinCombination && cached.Applicable != null)
                    return DispatchBuiltinCombination(gf, cached.Applicable, args);
                if (cached.Around.Count > 0)
                    return InvokeAroundCombination(gf, cached, cached.Primary, args);
                return InvokeStandardCombination(gf, cached.Before, cached.Primary, cached.After, args, mode);
        }

        // A generic function whose invocation protocol someone specialised is dispatched
        // through it. The answer is cached per argument-class vector like everything
        // else here, so the protocol runs on a miss rather than on every call. If it
        // cannot answer (no applicable methods, or the pieces are missing), fall through
        // to dotcl's own dispatch, which reports no-applicable-method the usual way.
        if (UsesInvocationProtocol(gf))
        {
            var protocolEmf = EffectiveMethodThroughProtocol(gf, args, out bool protocolCacheable);
            if (protocolEmf != null && !protocolCacheable) return protocolEmf.Invoke(args);
            if (protocolEmf != null)
            {
                var protocolTypes = new LispClass?[Math.Min(args.Length, Math.Max(1, requiredCount))];
                for (int i = 0; i < protocolTypes.Length; i++)
                    protocolTypes[i] = ArgDispatchClass(args[i]);
                AddDispatchCache(gf, new CachedDispatch
                {
                    ArgTypes = protocolTypes,
                    Around = new List<LispMethod>(),
                    Before = new List<LispMethod>(),
                    Primary = new List<LispMethod>(),
                    After = new List<LispMethod>(),
                    EffectiveMethodFunction = protocolEmf
                });
                return protocolEmf.Invoke(args);
            }
        }

        // Find applicable methods
        var applicable = new List<LispMethod>();
        bool hasEqlSpec = false;
        foreach (var method in gf.Methods)
        {
            if (IsMethodApplicable(method, args))
                applicable.Add(method);
            if (!hasEqlSpec && EqlMethodMayApply(method, args))
                hasEqlSpec = true;
        }

        if (applicable.Count == 0)
        {
            // Fall back to the saved original ordinary function (e.g. the C# built-in
            // for CL functions like CLOSE or STREAM-ELEMENT-TYPE when called with a
            // type that has no user-defined Gray-stream method).
            if (gf.FallbackFunction != null)
            {
                if (!hasEqlSpec)
                {
                    int n = zeroDispatch ? 0 : Math.Max(1, requiredCount);
                    var types = new LispClass?[n];
                    for (int i = 0; i < n && i < args.Length; i++)
                        types[i] = ArgDispatchClass(args[i]);
                    AddDispatchCache(gf, new CachedDispatch
                    {
                        ArgTypes = types,
                        FallbackOnly = true,
                        Around = new List<LispMethod>(),
                        Before = new List<LispMethod>(),
                        Primary = new List<LispMethod>(),
                        After = new List<LispMethod>()
                    });
                }
                return gf.FallbackFunction.Invoke(args);
            }
            return CallNoApplicableMethod(gf, args);
        }

        // Keyword argument validation (CLHS 7.6.5)
        ValidateGenericKeywords(gf, applicable, args);

        // Built-in operator method combinations (+, NCONC, APPEND, AND, OR, PROGN, MIN, MAX, LIST)
        if (gf.MethodCombination != null)
        {
            // Check for long-form method combination first
            if (TryGetMC(_longFormMCRegistry, gf.MethodCombination, out var longFormMC))
            {
                return DispatchLongFormCombination(gf, longFormMC, applicable, args);
            }

            // Sorted once here; the cache entry keeps the result for the hits.
            PartitionBuiltinCombination(gf, applicable, args, out var combined, out var around);
            // Cache for built-in combination
            if (!hasEqlSpec)
            {
                // Width 0 for a no-required-parameter GF: see ZERODISPATCH above.
                int n = zeroDispatch ? 0 : Math.Max(1, requiredCount);
                var types = new LispClass?[n];
                for (int i = 0; i < n && i < args.Length; i++)
                    types[i] = ArgDispatchClass(args[i]);
                AddDispatchCache(gf, new CachedDispatch
                {
                    ArgTypes = types,
                    Applicable = applicable,
                    BuiltinCombined = combined,
                    BuiltinAround = around,
                    HasEqlSpecializers = false,
                    IsBuiltinCombination = true,
                    Around = new List<LispMethod>(),
                    Before = new List<LispMethod>(),
                    Primary = new List<LispMethod>(),
                    After = new List<LispMethod>()
                });
            }
            return InvokeBuiltinCombination(gf, combined, around, args);
        }

        // STANDARD method combination: partition by qualifier
        var aroundMethods = new List<LispMethod>();
        var beforeMethods = new List<LispMethod>();
        var primaryMethods = new List<LispMethod>();
        var afterMethods = new List<LispMethod>();

        foreach (var m in applicable)
        {
            if (m.Qualifiers.Length == 0)
                primaryMethods.Add(m);
            else if (m.Qualifiers.Length == 1 && LispMethod.QualifierName(m.Qualifiers[0]) == "BEFORE")
                beforeMethods.Add(m);
            else if (m.Qualifiers.Length == 1 && LispMethod.QualifierName(m.Qualifiers[0]) == "AFTER")
                afterMethods.Add(m);
            else if (m.Qualifiers.Length == 1 && LispMethod.QualifierName(m.Qualifiers[0]) == "AROUND")
                aroundMethods.Add(m);
            else
                // CLHS INVALID-METHOD-ERROR: an applicable method whose qualifiers the method
                // combination does not accept is an error, not a method to skip.
                throw new LispErrorException(new LispError(
                    $"{gf.Name.Name}: invalid qualifiers {Runtime.List(m.Qualifiers.Cast<LispObject>().ToArray())} " +
                    "for an applicable method of the STANDARD method combination"));
        }

        if (primaryMethods.Count == 0 && gf.FallbackFunction == null)
            return CallNoPrimaryMethod(gf, args);

        // Sort: more specific first
        var bySpecificity = new SpecificityComparer(args, false);
        primaryMethods.Sort(bySpecificity);
        if (gf.FallbackFunction != null && (primaryMethods.Count == 0 || FallbackAppliesTo(gf, args)))
            primaryMethods.Add(FallbackMethodOf(gf, requiredCount));
        beforeMethods.Sort(bySpecificity);
        afterMethods.Sort(new SpecificityComparer(args, true)); // reverse for :after
        aroundMethods.Sort(bySpecificity);

        // Update monomorphic cache for STANDARD combination.
        //
        // EQL-specialized GFs need care: the cache key is the argument CLASSES
        // only, so two calls with the same classes but different EQL values
        // (e.g. (cv :seq x) vs (cv :other x)) share the single cache slot. A
        // class-keyed hit therefore must re-check the EQL methods against the
        // actual argument values: that is what the hit path's EqlMethods scan
        // does. Storing such a cache is only correct when the hit path's
        // reconstruction ("matching EQL method is the most specific primary,
        // prepended to the cached non-EQL primaries") provably matches CLHS
        // 7.6.6 ordering:
        //   - exactly 1 required (dispatch) position: with a single position an
        //     applicable EQL method always beats every class-specialized method,
        //     and two distinct EQL methods can never both be applicable: so
        //     "prepend the (unique) EQL match" IS the sorted order. With 2+
        //     positions a class method can out-rank an EQL method (leftmost
        //     comparison), so those GFs stay uncached.
        //   - all EQL methods unqualified: the hit path files the EQL match as a
        //     primary; an EQL :before/:after/:around would be misfiled.
        // GFs outside this shape keep the old behavior (recompute per call).
        if (!hasEqlSpec)
        {
            // Width 0 for a no-required-parameter GF: see ZERODISPATCH above.
            int n = zeroDispatch ? 0 : Math.Max(1, requiredCount);
            var types = new LispClass?[n];
            for (int i = 0; i < n && i < args.Length; i++)
                types[i] = ArgDispatchClass(args[i]);
            // Item2: specialize a standard slot READER: one dispatch arg, a single
            // accessor primary with no before/after/around, a standard-metaclass instance
            // and an instance-allocated slot. The hit path then reads the slot directly
            // (SlotValueDirect), which is exactly what the reader method's body does, minus
            // effective-method construction and the lambda call. requiredCount==1 excludes
            // (setf accessor) writers (arity 2). InvalidateCache on any method add clears it.
            int readerIdx = -1, writerIdx = -1;
            Symbol? readerName = null, writerName = null;
            if (primaryMethods.Count == 1
                && aroundMethods.Count == 0 && beforeMethods.Count == 0 && afterMethods.Count == 0
                && primaryMethods[0].AccessorSlot is { } asd)
            {
                if (requiredCount == 1
                    && args.Length >= 1 && args[0] is LispInstance rinst && !UsesSlotProtocol(rinst.Class)
                    && rinst.Class.TryGetSlotIndex(asd.Name, out int sidx)
                    && !rinst.Class.EffectiveSlots[sidx].IsClassAllocation)
                {
                    readerIdx = sidx;
                    readerName = asd.Name;
                }
                // Item2b: (setf accessor) writer: object is the last required arg
                // (args[requiredCount-1]), new value is args[0]. Write the slot directly.
                else if (requiredCount == 2
                    && args.Length >= 2 && args[1] is LispInstance winst && !UsesSlotProtocol(winst.Class)
                    && winst.Class.TryGetSlotIndex(asd.Name, out int widx)
                    && !winst.Class.EffectiveSlots[widx].IsClassAllocation)
                {
                    writerIdx = widx;
                    writerName = asd.Name;
                }
            }
            AddDispatchCache(gf, new CachedDispatch
            {
                ArgTypes = types,
                Around = aroundMethods,
                Before = beforeMethods,
                Primary = primaryMethods,
                After = afterMethods,
                HasEqlSpecializers = false,
                ReaderSlotIndex = readerIdx,
                ReaderSlotName = readerName,
                WriterSlotIndex = writerIdx,
                WriterSlotName = writerName
            });
        }
        else if (requiredCount == 1)
        {
            var eqlMethods = new List<LispMethod>();
            bool cacheable = true;
            foreach (var m in gf.Methods)
            {
                bool hasEql = false;
                foreach (var spec in m.Specializers)
                    if (EqlSpecializerValue(spec) != null) { hasEql = true; break; }
                if (!hasEql) continue;
                if (m.Qualifiers.Length != 0) { cacheable = false; break; }
                eqlMethods.Add(m);
            }
            if (cacheable)
            {
                // Cached partitions hold only the non-EQL methods; the hit path
                // re-checks EqlMethods per call and prepends the match. The
                // current call's own invocation below still uses the full
                // sorted primaryMethods (EQL included), so copy-on-filter.
                var nonEqlPrimary = new List<LispMethod>(primaryMethods.Count);
                foreach (var m in primaryMethods)
                {
                    bool hasEql = false;
                    foreach (var spec in m.Specializers)
                        if (EqlSpecializerValue(spec) != null) { hasEql = true; break; }
                    if (!hasEql) nonEqlPrimary.Add(m);
                }
                // Precompute per-EQL-method dispatch data: the EQL value (the
                // single required arg means the EQL specializer is at position
                // 0) and the effective primary chain [eql-method, non-EQL
                // primaries...], so a warm hit allocates nothing.
                var eqlArr = eqlMethods.ToArray();
                var eqlValues = new LispObject[eqlArr.Length];
                var eqlChains = new List<LispMethod>[eqlArr.Length];
                for (int i = 0; i < eqlArr.Length; i++)
                {
                    eqlValues[i] = EqlSpecializerValue(eqlArr[i].Specializers[0])!;
                    var chain = new List<LispMethod>(1 + nonEqlPrimary.Count) { eqlArr[i] };
                    chain.AddRange(nonEqlPrimary);
                    eqlChains[i] = chain;
                }
                var types = new LispClass?[1];
                if (args.Length > 0) types[0] = ArgDispatchClass(args[0]);
                AddDispatchCache(gf, new CachedDispatch
                {
                    ArgTypes = types,
                    Around = aroundMethods,
                    Before = beforeMethods,
                    Primary = nonEqlPrimary,
                    After = afterMethods,
                    HasEqlSpecializers = true,
                    EqlMethods = eqlArr,
                    EqlValues = eqlValues,
                    EqlChains = eqlChains
                });
            }
        }

        else if (args.Length >= requiredCount && requiredCount >= 2 && primaryMethods.Count > 0)
        {
            StoreEqlSigEntry(gf, requiredCount, args, applicable,
                             aroundMethods, beforeMethods, primaryMethods, afterMethods);
        }

        // Build effective method chain
        if (aroundMethods.Count > 0)
        {
            // :around wraps everything
            return InvokeAroundCombination(gf, aroundMethods, beforeMethods, primaryMethods,
                                           afterMethods, args);
        }
        else
        {
            return InvokeStandardCombination(gf, beforeMethods, primaryMethods, afterMethods, args);
        }
    }

    // --- Calls of a generic function with EQL specializers and 2+ required arguments ---
    //
    // Which methods apply to such a call, and in which order, depends on the classes of
    // the required arguments and on which EQL value each EQL-specialized position holds
    // (an argument is EQL to at most one of the distinct values listed for its position).
    // That is the key of the entries kept in GenericFunction.EqlSigCache; the entry holds
    // the complete partitioned, sorted method lists, so a hit does no applicability test
    // and no sort. Before this, such a call recomputed all of it every time.

    private static bool EqlSigMatches(LispObject a, LispObject v)
        => ReferenceEquals(a, v)
           || (a is Fixnum fa ? v is Fixnum fv && fa.Value == fv.Value
                              : a is not Symbol && v is not Fixnum && IsTrueEql(a, v));   // a symbol is eql to itself only

    private static int EqlSigIndex(LispObject a, LispObject[] values)
    {
        for (int i = 0; i < values.Length; i++)
            if (EqlSigMatches(a, values[i])) return i;
        return -1;
    }

    internal static long EqlSigLooseHits;

    // The dispatch class of each argument is worked out once per lookup, and so is the position of the argument
    // among the EQL values of a position (the entries of one generic function share those arrays, see
    // StoreEqlSigEntry): the scan over the entries then only compares.
    private static CachedDispatch? EqlSigLookup2(GenericFunction gf, CachedDispatch[] cache, LispObject a, LispObject b)
    {
        var ca = ArgDispatchClass(a); var cb = ArgDispatchClass(b);
        LispObject[]? memoVals = null; int memoPos = -1, memoIdx = 0;
        for (int ei = 0; ei < cache.Length; ei++)
        {
            var entry = cache[ei];
            var types = entry.ArgTypes;
            if (types.Length != 2) continue;
            if (!ReferenceEquals(ca, types[0]) || !ReferenceEquals(cb, types[1])) continue;
            var pos = entry.EqlSigPositions!; var vals = entry.EqlSigValues!; var sig = entry.EqlSig!;
            bool match = true;
            for (int k = 0; k < pos.Length; k++)
            {
                int idx;
                if (ReferenceEquals(vals[k], memoVals) && pos[k] == memoPos) idx = memoIdx;
                else { idx = EqlSigIndex(pos[k] == 0 ? a : b, vals[k]); memoVals = vals[k]; memoPos = pos[k]; memoIdx = idx; }
                if (idx != sig[k]) { match = false; break; }
            }
            if (match) return Promote(gf, cache, ei);
        }
        return null;
    }

    // A hit counts for its entry, and an entry hit clearly more often than the one before it swaps places with it (in a copy of the array), so the entries a program keeps asking for are the
    // ones the scan reaches first (a generic function with many EQL values -- cl-store dispatches on a type name
    // per object -- holds an entry for each).
    private static CachedDispatch Promote(GenericFunction gf, CachedDispatch[] cache, int at)
    {
        var hit = cache[at];
        hit.Hits++;
        if (at > 0 && hit.Hits > cache[at - 1].Hits + 16)
        {
            // Cache arrays are never written after publication: a reordered copy replaces the old one.
            var copy = (CachedDispatch[])cache.Clone();
            copy[at] = cache[at - 1]; copy[at - 1] = hit;
            System.Threading.Interlocked.CompareExchange(ref gf.EqlSigCache, copy, cache);
        }
        return hit;
    }

    private static CachedDispatch? EqlSigLookup(GenericFunction gf, CachedDispatch[] cache, LispObject[] args)
    {
        LispClass? c0 = null, c1 = null, c2 = null; bool h0 = false, h1 = false, h2 = false;
        LispObject[]? memoVals = null; int memoPos = -1, memoIdx = 0;
        for (int ei = 0; ei < cache.Length; ei++)
        {
            var entry = cache[ei];
            var types = entry.ArgTypes;
            bool match = true;
            for (int i = 0; i < types.Length; i++)
            {
                LispClass? c;
                switch (i)
                {
                    case 0: if (!h0) { c0 = ArgDispatchClass(args[0]); h0 = true; } c = c0; break;
                    case 1: if (!h1) { c1 = ArgDispatchClass(args[1]); h1 = true; } c = c1; break;
                    case 2: if (!h2) { c2 = ArgDispatchClass(args[2]); h2 = true; } c = c2; break;
                    default: c = ArgDispatchClass(args[i]); break;
                }
                if (!ReferenceEquals(c, types[i])) { match = false; break; }
            }
            if (!match) continue;
            var pos = entry.EqlSigPositions!; var vals = entry.EqlSigValues!; var sig = entry.EqlSig!;
            for (int k = 0; k < pos.Length; k++)
            {
                int idx;
                if (ReferenceEquals(vals[k], memoVals) && pos[k] == memoPos) idx = memoIdx;
                else { idx = EqlSigIndex(args[pos[k]], vals[k]); memoVals = vals[k]; memoPos = pos[k]; memoIdx = idx; }
                if (idx != sig[k]) { match = false; break; }
            }
            if (match) return Promote(gf, cache, ei);
        }
        return null;
    }

    private static bool SameEqlValues(LispObject[] a, LispObject[] b)
    {
        if (a.Length != b.Length) return false;
        for (int i = 0; i < a.Length; i++) if (!ReferenceEquals(a[i], b[i])) return false;
        return true;
    }

    private static void StoreEqlSigEntry(GenericFunction gf, int requiredCount, LispObject[] args,
        List<LispMethod> applicable, List<LispMethod> around, List<LispMethod> before,
        List<LispMethod> primary, List<LispMethod> after)
    {
        var posList = new List<int>(); var valLists = new List<List<LispObject>>();
        foreach (var m in gf.Methods)
        {
            var specs = m.Specializers;
            for (int p = 0; p < specs.Length && p < requiredCount; p++)
            {
                var v = EqlSpecializerValue(specs[p]);
                if (v == null) continue;
                int k = posList.IndexOf(p);
                if (k < 0) { posList.Add(p); valLists.Add(new List<LispObject>()); k = posList.Count - 1; }
                bool dup = false;
                foreach (var e in valLists[k]) if (EqlSigMatches(e, v) && EqlSigMatches(v, e)) { dup = true; break; }
                if (!dup) valLists[k].Add(v);
            }
        }
        if (posList.Count == 0) return;
        var vals = new LispObject[posList.Count][];
        var sig = new int[posList.Count];
        for (int k = 0; k < vals.Length; k++)
        {
            vals[k] = valLists[k].ToArray();
            // The same arrays as an entry already cached for this generic function holds, when they hold the same
            // values: the lookup recognises that it has already searched one.
            if (gf.EqlSigCache is { } cached)
                foreach (var ce in cached)
                {
                    var cp = ce.EqlSigPositions; var cv = ce.EqlSigValues;
                    if (cp == null || cv == null) continue;
                    int at = Array.IndexOf(cp, posList[k]);
                    if (at >= 0 && SameEqlValues(cv[at], vals[k])) { vals[k] = cv[at]; break; }
                }
            sig[k] = EqlSigIndex(args[posList[k]], vals[k]);
        }
        var types = new LispClass?[requiredCount];
        for (int i = 0; i < requiredCount; i++) types[i] = ArgDispatchClass(args[i]);
        var entry = new CachedDispatch
        {
            ArgTypes = types, Around = around, Before = before, Primary = primary, After = after,
            Applicable = applicable, HasEqlSpecializers = true,
            EqlSigPositions = posList.ToArray(), EqlSigValues = vals, EqlSig = sig
        };
        var old = gf.EqlSigCache;
        var list = new List<CachedDispatch>(GenericFunction.DispatchCacheWidth * 4) { entry };
        if (old != null)
            foreach (var e in old)
            {
                if (list.Count >= GenericFunction.DispatchCacheWidth * 4) break;
                list.Add(e);
            }
        gf.EqlSigCache = list.ToArray();
    }
}

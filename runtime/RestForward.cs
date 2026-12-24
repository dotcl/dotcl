using System.Runtime.CompilerServices;

namespace DotCL;

/// <summary>
/// Closures that only forward their &amp;rest arguments, the shape of alexandria's COMPOSE, CURRY and RCURRY and of
/// (lambda (&amp;rest args) (apply f x args)): the compiler marks the closure (Runtime.InstallRestForwarder) with a kind
/// and the environment slots it reads, and a call with zero to four arguments is passed on from here, without the
/// argument array the &amp;rest entry would take and without the apply that spreads it again. Any other call
/// (five or more arguments) takes the closure's ordinary entry.
///
/// Kinds: 1 (apply F R), 2 (apply F X R), 4 (funcall F (apply G R)),
/// 5 (multiple-value-call F (values-list L) (values-list R)), 6 (the same with R first).
/// </summary>
internal static class RestForward
{
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    private static LispObject Env(LispFunction fn, int i) => (LispObject)fn.Environment![i];

    private static LispObject Dispatch(LispFunction f, int n, LispObject a, LispObject b, LispObject c, LispObject d) => n switch
    {
        0 => f.Invoke0(),
        1 => f.Invoke1(a),
        2 => f.Invoke2(a, b),
        3 => f.Invoke3(a, b, c),
        _ => f.Invoke4(a, b, c, d),
    };

    internal static LispObject Call(LispFunction self, int n, LispObject a, LispObject b, LispObject c, LispObject d)
    {
        int kind = self._fwdKind, i1 = self._fwdA, i2 = self._fwdB;
        switch (kind)
        {
            case 1:
                return Dispatch(Runtime.CoerceToFunctionFor(Env(self, i1), "APPLY"), n, a, b, c, d);
            case 2:
            {
                var f = Runtime.CoerceToFunctionFor(Env(self, i1), "APPLY");
                var x = Env(self, i2);
                return n switch
                {
                    0 => f.Invoke1(x),
                    1 => f.Invoke2(x, a),
                    2 => f.Invoke3(x, a, b),
                    3 => f.Invoke4(x, a, b, c),
                    _ => f.Invoke(new[] { x, a, b, c, d }),
                };
            }
            case 4:
            {
                var g = Runtime.CoerceToFunctionFor(Env(self, i2), "APPLY");
                var r = Dispatch(g, n, a, b, c, d);
                var f = Runtime.CoerceToFunctionFor(Env(self, i1), "FUNCALL");
                return f.Invoke1(Runtime.Primary(r));
            }
            default:
                return CallList(self, kind == 6, n, a, b, c, d, i1, i2);
        }
    }

    /// <summary>(multiple-value-call F (values-list L) (values-list R)), or with R first (RESTFIRST).</summary>
    private static LispObject CallList(LispFunction self, bool restFirst, int n, LispObject a, LispObject b, LispObject c, LispObject d, int i1, int i2)
    {
        var func = Env(self, i1);
        var list = Env(self, i2);
        var fn = Runtime.CoerceToFunctionFor(func, "APPLY");
        int nl = Runtime.ListLengthForValuesList(list);
        if (nl + n <= 4)
        {
            LispObject x0 = null!, x1 = null!, x2 = null!, x3 = null!;
            int k = 0;
            void Put(LispObject v) { if (k == 0) x0 = v; else if (k == 1) x1 = v; else if (k == 2) x2 = v; else x3 = v; k++; }
            if (restFirst) { if (n > 0) Put(a); if (n > 1) Put(b); if (n > 2) Put(c); if (n > 3) Put(d); }
            for (var cur = list; cur is Cons cc; cur = cc.Cdr) Put(cc.Car);
            if (!restFirst) { if (n > 0) Put(a); if (n > 1) Put(b); if (n > 2) Put(c); if (n > 3) Put(d); }
            return Dispatch(fn, nl + n, x0, x1, x2, x3);
        }
        var rest = n switch
        {
            0 => System.Array.Empty<LispObject>(),
            1 => new[] { a },
            2 => new[] { a, b },
            3 => new[] { a, b, c },
            _ => new[] { a, b, c, d },
        };
        // The list is short (the arguments a CURRY was given): ApplyListRest puts the elements and the rest into
        // the callee's own fixed-arity entry when there are four or fewer. The rest array is the one thing left.
        return Runtime.ApplyListRest(func, list, rest, 0, restFirst ? 1 : 0);
    }
}

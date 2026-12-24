namespace DotCL;

public static partial class Runtime
{
    private static LispObject FormatDestinationType()
        => List(Startup.Sym("OR"), Startup.Sym("STRING"), Startup.Sym("BOOLEAN"), Startup.Sym("STREAM"));

    // --- Format ---

    public static LispObject Format(LispObject dest, LispObject[] args)
        => MultipleValues.Alone(FormatTo(dest, args));

    // The decimal text of the small non-negative integers, built on first use: the counts,
    // ids and indexes a page is made of print without allocating a string each time.
    private static readonly string?[] s_smallIntegerText = new string?[1024];
    private static string SmallIntegerText(long n)
    {
        if ((ulong)n >= (ulong)s_smallIntegerText.Length)
            return n.ToString(System.Globalization.CultureInfo.InvariantCulture);
        return s_smallIntegerText[n] ??= n.ToString(System.Globalization.CultureInfo.InvariantCulture);
    }

    /// <summary>What a parameterless ~D writes to STREAM: the decimal digits of an integer, any
    /// other object as ~A with *PRINT-BASE* 10. The compiler writes (FORMAT dest "~D" x) this way.</summary>
    public static LispObject FormatD(LispObject x, LispObject stream)
    {
        if (x is Fixnum f)
        {
            // A file or string stream itself, with no logical block open: the digits go
            // straight to its writer, with no string object around them.
            if (IsPlainOutputStream(stream))
            {
                try
                {
                    var w = GetTextWriter(stream);
                    if (w.GetType() == typeof(System.IO.StringWriter))
                        ((System.IO.StringWriter)w).GetStringBuilder().Append(f.Value);
                    else
                        w.Write(SmallIntegerText(f.Value));
                    ((LispStream)stream).AtLineStart = false;
                }
                catch (System.IO.IOException ex) { throw StreamIOError(stream, ex); }
                catch (System.ObjectDisposedException ex) { throw StreamIOError(stream, ex); }
                catch (System.Net.Sockets.SocketException ex) { throw StreamIOError(stream, ex); }
            }
            else
                WriteString2(new LispString(SmallIntegerText(f.Value)), stream);
        }
        else if (x is Bignum b)
        {
            if (IsPlainOutputStream(stream))
            {
                try
                {
                    var w = GetTextWriter(stream);
                    if (w.GetType() == typeof(System.IO.StringWriter))
                        AppendBigIntRadix(((System.IO.StringWriter)w).GetStringBuilder(), b.Value, 10);
                    else
                        w.Write(b.Value.ToString(System.Globalization.CultureInfo.InvariantCulture));
                    ((LispStream)stream).AtLineStart = false;
                }
                catch (System.IO.IOException ex) { throw StreamIOError(stream, ex); }
                catch (System.ObjectDisposedException ex) { throw StreamIOError(stream, ex); }
                catch (System.Net.Sockets.SocketException ex) { throw StreamIOError(stream, ex); }
            }
            else
                WriteString2(new LispString(b.Value.ToString(System.Globalization.CultureInfo.InvariantCulture)), stream);
        }
        else
        {
            var baseSym = PrintSyms.Base;
            DynamicBindings.Push(baseSym, Fixnum.Make(10));
            var radixSym = PrintSyms.Radix;
            DynamicBindings.Push(radixSym, Nil.Instance);
            try { Princ2(x, stream); }
            finally { DynamicBindings.Pop(radixSym); DynamicBindings.Pop(baseSym); }
        }
        return Nil.Instance;
    }

    public static LispObject FormatX(LispObject x, LispObject stream)
        => FormatRadix(x, stream, 16);

    public static LispObject FormatB(LispObject x, LispObject stream)
        => FormatRadix(x, stream, 2);

    private static LispObject FormatRadix(LispObject x, LispObject stream, int radix)
    {
        if (x is Fixnum f)
        {
            if (IsPlainOutputStream(stream))
            {
                try
                {
                    var w = GetTextWriter(stream);
                    if (w.GetType() == typeof(System.IO.StringWriter))
                        AppendLongRadix(((System.IO.StringWriter)w).GetStringBuilder(), f.Value, radix);
                    else
                        w.Write(ToRadixString(f.Value, radix));
                    ((LispStream)stream).AtLineStart = false;
                }
                catch (System.IO.IOException ex) { throw StreamIOError(stream, ex); }
                catch (System.ObjectDisposedException ex) { throw StreamIOError(stream, ex); }
                catch (System.Net.Sockets.SocketException ex) { throw StreamIOError(stream, ex); }
            }
            else
                WriteString2(new LispString(ToRadixString(f.Value, radix)), stream);
        }
        else if (x is Bignum b)
        {
            if (IsPlainOutputStream(stream))
            {
                try
                {
                    var w = GetTextWriter(stream);
                    if (w.GetType() == typeof(System.IO.StringWriter))
                        AppendBigIntRadix(((System.IO.StringWriter)w).GetStringBuilder(), b.Value, radix);
                    else
                        w.Write(BigIntToRadixString(b.Value, radix));
                    ((LispStream)stream).AtLineStart = false;
                }
                catch (System.IO.IOException ex) { throw StreamIOError(stream, ex); }
                catch (System.ObjectDisposedException ex) { throw StreamIOError(stream, ex); }
                catch (System.Net.Sockets.SocketException ex) { throw StreamIOError(stream, ex); }
            }
            else
                WriteString2(new LispString(BigIntToRadixString(b.Value, radix)), stream);
        }
        else
        {
            var baseSym = PrintSyms.Base;
            DynamicBindings.Push(baseSym, Fixnum.Make(radix));
            var radixSym = PrintSyms.Radix;
            DynamicBindings.Push(radixSym, Nil.Instance);
            try { Princ2(x, stream); }
            finally { DynamicBindings.Pop(radixSym); DynamicBindings.Pop(baseSym); }
        }
        return Nil.Instance;
    }

    [ThreadStatic] private static LispObject[][]? _fmtArgCache;
    [ThreadStatic] private static int _fmtArgDepth;

    private static LispObject[] RentFormatArgs(int n)
    {
        _fmtArgCache ??= new LispObject[8][];
        if (_fmtArgDepth == _fmtArgCache.Length)
            Array.Resize(ref _fmtArgCache, _fmtArgCache.Length * 2);
        var args = _fmtArgCache[_fmtArgDepth];
        if (args == null || args.Length != n)
            _fmtArgCache[_fmtArgDepth] = args = new LispObject[n];
        _fmtArgDepth++;
        return args;
    }

    private static string FormatNilTemplate(LispObject control)
        => control is LispString s ? s.Value
           : control is LispVector v && v.IsCharVector ? v.ToCharString()
           : throw new LispErrorException(new LispTypeError("FORMAT: format string must be a string", control));


    // ---- a control string of literal text and plain ~A / ~S / ~D, run without the directive parser ----

    /// <summary>A control string made only of literal text and the directives ~A, ~S, ~D (no parameters, no
    /// modifiers), ~~ and ~%: LITS[i] is the text before directive DIRS[i]; the last entry's directive is
    /// the NUL character and its text is what follows the last directive.</summary>
    private sealed class SimpleFormatPlan
    {
        internal readonly string[] Lits;
        internal readonly char[] Dirs;
        internal readonly int Directives;
        internal SimpleFormatPlan(string[] lits, char[] dirs, int directives)
        { Lits = lits; Dirs = dirs; Directives = directives; }
    }

    private static SimpleFormatPlan? ParseSimpleFormat(string t)
    {
        var lits = new List<string>(); var dirs = new List<char>();
        var cur = new System.Text.StringBuilder();
        int directives = 0;
        bool inCase = false;
        for (int i = 0; i < t.Length; i++)
        {
            char c = t[i];
            if (c != '~') { cur.Append(c); continue; }
            if (++i >= t.Length) return null;
            // A case conversion ~( ~:( ~@( ~:@( ... ~) around plain directives and text, not nested: its markers
            // are plan entries that take no argument ('1' lower, '2' capitalize, '3' first word, '4' upper, ')' end).
            if (t[i] == ':' || t[i] == '@' || t[i] == '(')
            {
                bool colon = false, at = false;
                while (i < t.Length && (t[i] == ':' || t[i] == '@')) { if (t[i] == ':') colon = true; else at = true; i++; }
                if (i >= t.Length || t[i] != '(' || inCase) return null;
                lits.Add(cur.ToString()); cur.Clear();
                dirs.Add(colon && at ? '4' : colon ? '2' : at ? '3' : '1');
                inCase = true;
                continue;
            }
            if (t[i] == ')')
            {
                if (!inCase) return null;
                lits.Add(cur.ToString()); cur.Clear(); dirs.Add(')');
                inCase = false;
                continue;
            }
            switch (t[i])
            {
                case '~': cur.Append('~'); break;
                case '%': cur.Append('\n'); break;
                case 'a': case 'A': lits.Add(cur.ToString()); dirs.Add('A'); cur.Clear(); directives++; break;
                case 's': case 'S': lits.Add(cur.ToString()); dirs.Add('S'); cur.Clear(); directives++; break;
                case 'd': case 'D': lits.Add(cur.ToString()); dirs.Add('D'); cur.Clear(); directives++; break;
                default: return null;
            }
        }
        lits.Add(cur.ToString()); dirs.Add('\0');
        if (inCase) return null;
        return directives == 0 ? null : new SimpleFormatPlan(lits.ToArray(), dirs.ToArray(), directives);
    }

    // The plans of the last control strings seen, by reference (a string never changes): a literal
    // control string is parsed once. A string that is not of this shape is remembered as such.
    private struct SimpleFormatSlot { internal string? Template; internal SimpleFormatPlan? Plan; }
    [ThreadStatic] private static SimpleFormatSlot[]? _simpleFormatPlans;
    [ThreadStatic] private static int _simpleFormatNext;

    private static SimpleFormatPlan? SimpleFormatPlanFor(string template)
    {
        var slots = _simpleFormatPlans ??= new SimpleFormatSlot[16];
        for (int i = 0; i < slots.Length; i++)
            if (ReferenceEquals(slots[i].Template, template)) return slots[i].Plan;
        var plan = ParseSimpleFormat(template);
        int k = _simpleFormatNext;
        slots[k].Template = template; slots[k].Plan = plan;
        _simpleFormatNext = (k + 1) & 15;
        return plan;
    }

    /// <summary>The text ~A prints for a string, or for a fixnum when the integer is printed in base 10 without a radix
    /// prefix; null for anything else (the printer then decides). A string is its characters whatever the
    /// printer variables say, as PRINC prints it.</summary>
    private static bool AppendPlainAesthetic(System.Text.StringBuilder sb, LispObject o)
    {
        if (o is LispString s) { sb.Append(s.Value); return true; }
        if (o is Fixnum f && GetPrintBase() == 10 && !GetPrintRadix()) { sb.Append(f.Value); return true; }
        return false;
    }

    // The builder TryFormatSimple fills, kept per thread: the only allocations of a call are then the result
    // string and its LispString. A nested use (never happens: an atom prints without running Lisp code) takes
    // a builder of its own.
    [ThreadStatic] private static System.Text.StringBuilder? _simpleFormatSb;

    private static readonly char[] QuoteOrBackslash = { '"', '\\' };

    /// <summary>Nothing that could print an atom differently from its plain text is in force: no pretty printing, no
    /// PRINT-OBJECT method of the program on a built-in class, no circularity bookkeeping under way.</summary>
    private static bool PlainFormatAllowed()
    {
        if (_pprintActive || _fmtToPretty || PrintObjectOnAtoms || _circleCollect != null || _circleTable != null)
            return false;
        if (!GetPrintPretty()) return true;
        // Pretty printing: an atom is dispatched on only when the table has an entry of the program's own
        // (the standard entries are for lists, vectors, arrays and structures).
        var tbl = PrintSyms.PprintDispatch;
        LispObject? tv = DynamicBindings.TryGet(tbl, out var bound) ? bound : (tbl.IsBound ? tbl.Value : null);
        return tv is LispPprintDispatchTable t && t.Entries.Count == 0;
    }

    private static bool PlainFormatAtom(LispObject o)
        => o is Fixnum || o is LispString || o is Symbol || o is Nil || o is T || o is LispChar || o is Bignum;

    /// <summary>(FORMAT NIL TEMPLATE ARGS...) for a control string of the shape above and arguments that are
    /// plain atoms (numbers, strings, symbols, characters: printing one runs no user code and asks for no
    /// column), when nothing pretty is in progress. Null when it does not apply; the general path then runs
    /// and reports whatever is wrong (too few arguments, a ~D of a non-integer).</summary>
    /// <summary>Calls that ran the simple path (tests read it).</summary>
    [ThreadStatic] public static long SimpleFormatRuns;

    private static LispObject? TryFormatSimple(string template, LispObject[] args, int n)
    {
        var text = TryFormatSimpleString(template, args, 0, n);
        return text == null ? null : new LispString(text);
    }

    /// <summary>The text the simple path produces, or null when the general path must run.</summary>
    internal static string? TryFormatSimpleString(string template, LispObject[] args, int offset, int n)
    {
        if (!PlainFormatAllowed()) return null;
        var plan = SimpleFormatPlanFor(template);
        if (plan == null || plan.Directives > n) return null;
        var sb = _simpleFormatSb ?? new System.Text.StringBuilder(128);
        _simpleFormatSb = null;
        sb.Clear();
        int ai = 0, caseStart = 0; char caseMode = '1';
        for (int i = 0; i < plan.Dirs.Length; i++)
        {
            sb.Append(plan.Lits[i]);
            char d = plan.Dirs[i];
            if (d == '\0') break;
            if (d >= '1' && d <= '4') { caseStart = sb.Length; caseMode = d; continue; }
            if (d == ')')
            {
                string inner = sb.ToString(caseStart, sb.Length - caseStart);
                sb.Length = caseStart;
                sb.Append(ApplyCaseConversion(inner, caseMode == '2' || caseMode == '4', caseMode == '3' || caseMode == '4'));
                continue;
            }
            var o = args[offset + ai++];
            if (!PlainFormatAtom(o)) { _simpleFormatSb = sb; return null; }
            switch (d)
            {
                case 'A':
                    if (!AppendPlainAesthetic(sb, o))
                    {
                        if (o is Symbol syA) sb.Append(ApplyPrintCase(syA.Name));
                        else sb.Append(FormatAesthetic(o));
                    }
                    break;
                case 'S':
                    if (o is Fixnum sf && GetPrintBase() == 10 && !GetPrintRadix())
                        sb.Append(sf.Value);
                    else if (o is LispString ss && ss.Value is var sv && sv.IndexOfAny(QuoteOrBackslash) < 0)
                        sb.Append('"').Append(sv).Append('"');
                    else if (o is Symbol syS) sb.Append(FormatSymbol(syS, true));
                    else sb.Append(FormatTop(o, true));
                    break;
                default:
                    if (o is Fixnum f) sb.Append(f.Value);
                    else if (o is Bignum b) sb.Append(b.Value.ToString(System.Globalization.CultureInfo.InvariantCulture));
                    else { _simpleFormatSb = sb; return null; }
                    break;
            }
        }
        SimpleFormatRuns++;
        var result = sb.ToString();
        if (sb.Capacity <= 4096) _simpleFormatSb = sb;
        return result;
    }

    /// <summary>Try the simple path with the format arguments in a list (no argument array allocated).</summary>
    internal static string? TryFormatSimpleStringList(string template, LispObject? argsList)
    {
        int n = 0;
        for (LispObject cur = argsList ?? Nil.Instance; cur is Cons c; cur = c.Cdr) n++;
        if (n == 0)
            return template.IndexOf('~') < 0 ? template : TryFormatSimpleString(template, Array.Empty<LispObject>(), 0, 0);
        if (n > 8) return null;
        var arr = RentFormatArgs(n);
        try
        {
            int i = 0;
            for (LispObject cur = argsList!; cur is Cons c; cur = c.Cdr) arr[i++] = c.Car;
            return TryFormatSimpleString(template, arr, 0, n);
        }
        finally { _fmtArgDepth--; }
    }

    private static LispObject FormatNilCore(string template, LispObject[] formatArgs)
    {
        if (!_pprintActive && !_fmtToPretty)
            return new LispString(FormatStringTop(template, formatArgs));
        var suspended = PprintSuspend();
        bool savedToPretty = _fmtToPretty;
        _fmtToPretty = false;
        try { return new LispString(FormatStringTop(template, formatArgs)); }
        finally { _fmtToPretty = savedToPretty; PprintResume(suspended); }
    }

    public static LispObject FormatNil0(LispObject control)
        => FormatNilCore(FormatNilTemplate(control), Array.Empty<LispObject>());

    public static LispObject FormatNil1(LispObject control, LispObject a)
    {
        string template = FormatNilTemplate(control);
        if (!_pprintActive && !_fmtToPretty && template.Length == 2 && template[0] == '~')
        {
            switch (CharCase.AsciiUpper(template[1]))
            {
                case 'A':
                    if (PlainFormatAllowed())
                    {
                        // The string itself, or the fixnum's digits: one string, as FormatAesthetic made.
                        if (a is LispString sa) return new LispString(sa.Value);
                        if (a is Fixnum fa && GetPrintBase() == 10 && !GetPrintRadix())
                            return new LispString(fa.Value.ToString(System.Globalization.CultureInfo.InvariantCulture));
                    }
                    return new LispString(FormatAesthetic(a));
                case 'S': return new LispString(FormatTop(a, true));
                case 'D':
                    if (a is Fixnum f)
                        return new LispString(f.Value.ToString(System.Globalization.CultureInfo.InvariantCulture));
                    if (a is Bignum b)
                        return new LispString(b.Value.ToString(System.Globalization.CultureInfo.InvariantCulture));
                    break;
            }
        }
        var args = RentFormatArgs(1);
        try { args[0] = a; if (TryFormatSimple(template, args, 1) is { } fast) return fast; return FormatNilCore(template, args); }
        finally { _fmtArgDepth--; }
    }

    public static LispObject FormatNil2(LispObject control, LispObject a, LispObject b)
    {
        var args = RentFormatArgs(2);
        try { args[0] = a; args[1] = b; var t2 = FormatNilTemplate(control); if (TryFormatSimple(t2, args, 2) is { } fast) return fast; return FormatNilCore(t2, args); }
        finally { _fmtArgDepth--; }
    }

    public static LispObject FormatNil3(LispObject control, LispObject a, LispObject b, LispObject c)
    {
        var args = RentFormatArgs(3);
        try { args[0] = a; args[1] = b; args[2] = c; var t3 = FormatNilTemplate(control); if (TryFormatSimple(t3, args, 3) is { } fast) return fast; return FormatNilCore(t3, args); }
        finally { _fmtArgDepth--; }
    }

    public static LispObject FormatNil4(LispObject control, LispObject a, LispObject b, LispObject c, LispObject d)
    {
        var args = RentFormatArgs(4);
        try
        {
            args[0] = a; args[1] = b; args[2] = c; args[3] = d;
            var t4 = FormatNilTemplate(control);
            if (TryFormatSimple(t4, args, 4) is { } fast) return fast;
            return FormatNilCore(t4, args);
        }
        finally { _fmtArgDepth--; }
    }

    /// <summary>A fill-pointer string destination, written as by VECTOR-PUSH-EXTEND.</summary>
    private static LispObject FormatDestination(LispObject dest)
        => dest is LispVector v && v.IsCharVector && v.HasFillPointer
            ? new LispFillPointerStringOutputStream(v)
            : dest;

    private static LispObject FormatTo(LispObject dest, LispObject[] args)
    {
        if (args.Length == 0)
            throw new LispErrorException(new LispError("FORMAT: missing format string"));

        dest = FormatDestination(dest);

        // Format control can be a string or a function (e.g. from formatter)
        if (args[0] is LispFunction fn)
        {
            // Function format control: call with stream and remaining args
            var formatArgs = new LispObject[args.Length]; // fn(stream, arg1, arg2, ...)
            Array.Copy(args, 1, formatArgs, 1, args.Length - 1);

            if (dest is Nil)
            {
                var sw = new System.IO.StringWriter();
                var stream = new LispStringOutputStream(sw);
                formatArgs[0] = stream;
                fn.Invoke(formatArgs);
                return new LispString(stream.GetString());
            }
            else if (dest is T)
            {
                var stdout = DynamicBindings.Get(Startup.Sym("*STANDARD-OUTPUT*"));
                formatArgs[0] = stdout;
                fn.Invoke(formatArgs);
                return Nil.Instance;
            }
            else
            {
                formatArgs[0] = dest;
                fn.Invoke(formatArgs);
                return Nil.Instance;
            }
        }

        // Format control must be a string (LispString or character vector per CLHS)
        string formatString;
        if (args[0] is LispString ls0)
            formatString = ls0.Value;
        else if (args[0] is LispVector lv0 && lv0.IsCharVector)
            formatString = lv0.ToCharString();
        else
            throw new LispErrorException(new LispTypeError("FORMAT: format string must be a string", args[0],
                List(Startup.Sym("OR"), Startup.Sym("STRING"), Startup.Sym("FUNCTION"))));

        // (format dest "no directives") is common enough that the empty argument
        // array is worth not allocating.
        LispObject[] formatArgs2;
        if (args.Length == 1)
            formatArgs2 = Array.Empty<LispObject>();
        else
        {
            formatArgs2 = new LispObject[args.Length - 1];
            Array.Copy(args, 1, formatArgs2, 0, formatArgs2.Length);
        }

        if (dest is Nil)
        {
            // (format nil ...) writes to a fresh string, never to an enclosing
            // pretty logical block: set the block's state aside, as for a ~mincol<
            // segment. Otherwise a nested ~? or ~{ inside it flushed the text
            // gathered so far to the block's stream and it went missing from the
            // returned string.
            if (!_pprintActive && !_fmtToPretty)
            {
                // Literal text, plain ~A ~S ~D and ~( ~) of plain atoms: no directive parser, no nested body.
                if (TryFormatSimpleString(formatString, formatArgs2, 0, formatArgs2.Length) is string simpleText)
                    return new LispString(simpleText);
                return new LispString(FormatStringTop(formatString, formatArgs2));
            }

            var suspended = PprintSuspend();
            bool savedToPretty = _fmtToPretty;
            _fmtToPretty = false;
            try { return new LispString(FormatStringTop(formatString, formatArgs2)); }
            finally { _fmtToPretty = savedToPretty; PprintResume(suspended); }
        }

        // Resolve the output stream to check AtLineStart
        LispObject resolvedStream = dest;
        if (dest is T)
            resolvedStream = DynamicBindings.Get(Startup.Sym("*STANDARD-OUTPUT*"));
        LispObject resolved = resolvedStream;
        resolved = ResolveOutputWrappers(resolved);
        // A Gray stream answers for itself (STREAM-START-LINE-P), so ~& at the
        // start of the control string is a fresh line on it as on any stream.
        // Only asked when the control string can contain ~&.
        bool atLineStart = resolved is LispStream ls2 ? ls2.AtLineStart
            : resolved is LispInstance gsl && IsGrayStream(gsl) ? GrayFormatAtLineStart(gsl, formatString)
            : true;

        bool savedToPretty2 = _fmtToPretty;
        _fmtToPretty = IsStagedPrettyDest(resolved);
        var savedDestObj = _fmtDestObj;
        _fmtDestObj = dest is T ? null : dest;
        // A string output stream that is neither the stream of the enclosing
        // pretty logical block nor a buffer staged for it is unrelated to that
        // block, like the string of (format nil ...): set the block's state aside
        // so a nested ~? does not flush this FORMAT's text to the block's stream.
        PprintSuspendedState? suspended2 = null;
        // The same holds for a Gray stream: its
        // text must not be flushed to the block's stream by a nested ~? or ~{.
        if (_pprintActive && !_fmtToPretty
            && ((resolved is LispStringOutputStream sos && !ReferenceEquals(sos.Writer, _pprintStream))
                || (resolved is LispInstance gdest && IsGrayStream(gdest)
                    && !(_pprintStream is GrayStreamTextWriter pgw && ReferenceEquals(pgw.Stream, gdest)))))
            suspended2 = PprintSuspend();
        string result2;
        try
        {
            result2 = FormatStringTop(formatString, formatArgs2, atLineStart,
                                      PendingFormatColumn(resolved));
        }
        finally { PprintResume(suspended2); _fmtToPretty = savedToPretty2; _fmtDestObj = savedDestObj; }

        // Write result and update AtLineStart
        if (dest is T)
        {
            if (resolvedStream is LispOutputStream os)
            {
                os.Writer.Write(result2);
                if (_pprintActive) PprintTrackWrite(result2);
            }
            // *standard-output* may be a Gray output stream (a CLOS instance, not a
            // LispOutputStream) or another LispStream: route it through GetTextWriter,
            // the same trampoline the explicit-stream path uses, so
            // (format t ...) reaches it instead of leaking to the console.
            else if (resolvedStream is LispStream
                     || (resolvedStream is LispInstance gi && IsGrayStream(gi)))
            {
                GetTextWriter(resolvedStream).Write(result2);
                if (_pprintActive) PprintTrackWrite(result2);
            }
            else
                Console.Write(result2);
        }
        else if (dest is LispBroadcastStream bs)
        {
            if (bs.IsClosed) throw new LispErrorException(MakeStreamError(dest, "WRITE"));
            foreach (var s in bs.Streams)
                GetTextWriter(s).Write(result2);
            if (_pprintActive) PprintTrackWrite(result2);
        }
        // A built-in stream, OR a Gray output stream (a CLOS instance, not a
        // LispStream): GetTextWriter trampolines the latter through
        // GrayStreamTextWriter -> stream-write-string / stream-write-char, the same
        // path write-string uses, so (format gray-stream ...) works.
        else if (dest is LispStream || (dest is LispInstance gdi && IsGrayStream(gdi)))
        {
            GetTextWriter(dest).Write(result2);
            if (_pprintActive) PprintTrackWrite(result2);
        }
        else
        {
            throw new LispErrorException(new LispTypeError("FORMAT: invalid destination", dest, FormatDestinationType()));
        }

        // Update AtLineStart on the resolved stream
        if (resolved is LispStream ls3 && result2.Length > 0)
            ls3.AtLineStart = result2[result2.Length - 1] == '\n';

        return dest is Nil ? new LispString(result2) : Nil.Instance;
    }

    /// <summary>A print base / radix must be an integer in [2, 36]. This used to
    /// throw ArgumentException, which the CLR-exception mapping reports as a
    /// PROGRAM-ERROR: but passing 40 for :base is a bad argument, not a broken
    /// program, and a handler could not see which value was rejected.</summary>
    private static void CheckRadix(int radix)
    {
        if (radix >= 2 && radix <= 36) return;
        throw new LispErrorException(new LispTypeError(
            $"invalid radix {radix} (must be between 2 and 36)",
            Fixnum.Make(radix),
            List(Startup.Sym("INTEGER"), Fixnum.Make(2), Fixnum.Make(36))));
    }

    private static string ToRadixString(long value, int radix)
    {
        const string digits = "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ";
        CheckRadix(radix);
        if (value == 0) return "0";
        bool neg = value < 0;
        ulong v = neg ? (ulong)(-value) : (ulong)value;
#if NETSTANDARD2_0
        var chars = new List<char>();
        while (v > 0) { chars.Add(digits[(int)(v % (ulong)radix)]); v /= (ulong)radix; }
        if (neg) chars.Add('-');
        chars.Reverse();
        return new string(chars.ToArray());
#else
        Span<char> buf = stackalloc char[65];
        int pos = buf.Length;
        while (v > 0) { buf[--pos] = digits[(int)(v % (ulong)radix)]; v /= (ulong)radix; }
        if (neg) buf[--pos] = '-';
        return new string(buf.Slice(pos, buf.Length - pos));
#endif
    }

    /// <summary>VALUE in RADIX (2..36), upper-case digits, a leading minus for a negative.
    /// Up to about a thousand decimal digits it is one conversion; past that the number
    /// is split by radix^(L * 2^k), the halves converted the same way and the low half
    /// padded with zeros to the width of its power, so the cost is a few multiplications
    /// and divisions instead of the quadratic digit-by-digit loop BigInteger.ToString
    /// is.</summary>
    internal static string BigIntToRadixString(System.Numerics.BigInteger value, int radix)
    {
        CheckRadix(radix);
        if (value.IsZero) return "0";
        bool neg = value.Sign < 0;
        var v = neg ? System.Numerics.BigInteger.Negate(value) : value;
        // L digits of this radix take about 3500 bits.
        int leafDigits = Math.Max(1, (int)(3500.0 / (Math.Log(radix) / Math.Log(2))));
        string body;
        if (v.GetBitLength() <= 3500)
            body = BigLeafToRadixString(v, radix);
        else
        {
            var powers = new List<System.Numerics.BigInteger> { System.Numerics.BigInteger.Pow(radix, leafDigits) };
            while (powers[powers.Count - 1] <= v)
                powers.Add(powers[powers.Count - 1] * powers[powers.Count - 1]);
            var sb = new System.Text.StringBuilder((int)(v.GetBitLength() / (Math.Log(radix) / Math.Log(2))) + 8);
            BigEmitRadix(v, powers.Count - 1, false, radix, leafDigits, powers, sb);
            body = sb.ToString();
        }
        return neg ? "-" + body : body;
    }

    private static void BigEmitRadix(System.Numerics.BigInteger v, int level, bool pad, int radix,
                                     int leafDigits, List<System.Numerics.BigInteger> powers,
                                     System.Text.StringBuilder sb)
    {
        if (level == 0)
        {
            string leaf = BigLeafToRadixString(v, radix);
            if (pad) sb.Append('0', leafDigits - leaf.Length);
            sb.Append(leaf);
            return;
        }
        if (!pad && v < powers[level - 1])
        {
            BigEmitRadix(v, level - 1, false, radix, leafDigits, powers, sb);
            return;
        }
        var q = System.Numerics.BigInteger.DivRem(v, powers[level - 1], out var r);
        BigEmitRadix(q, level - 1, pad, radix, leafDigits, powers, sb);
        BigEmitRadix(r, level - 1, true, radix, leafDigits, powers, sb);
    }

    /// <summary>The digits of a non-negative V of at most about 3500 bits.</summary>
    private static string BigLeafToRadixString(System.Numerics.BigInteger v, int radix)
    {
        if (radix == 10) return v.ToString();
        const string digits = "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ";
        if (v.IsZero) return "0";
        // Chunks of radix^m < 2^62, so each division yields a ulong that is printed alone.
        int m = 1; ulong chunk = (ulong)radix;
        while (chunk <= (1UL << 62) / (ulong)radix) { chunk *= (ulong)radix; m++; }
        var bigChunk = new System.Numerics.BigInteger(chunk);
        var parts = new List<ulong>();
        while (!v.IsZero) { v = System.Numerics.BigInteger.DivRem(v, bigChunk, out var rem); parts.Add((ulong)rem); }
        var sb = new System.Text.StringBuilder(parts.Count * m);
        for (int i = parts.Count - 1; i >= 0; i--)
        {
            ulong c = parts[i];
            var tmp = new char[m]; int n = 0;
            while (c > 0) { tmp[n++] = digits[(int)(c % (ulong)radix)]; c /= (ulong)radix; }
            if (i != parts.Count - 1) sb.Append('0', m - n);
            for (int j = n - 1; j >= 0; j--) sb.Append(tmp[j]);
        }
        return sb.ToString();
    }

    private static readonly string[] FormatScaleNames =
    {
        "", "thousand", "million", "billion", "trillion", "quadrillion",
        "quintillion", "sextillion", "septillion", "octillion", "nonillion",
        "decillion", "undecillion", "duodecillion", "tredecillion",
        "quattuordecillion", "quindecillion", "sexdecillion",
        "septendecillion", "octodecillion", "novemdecillion", "vigintillion"
    };

    private static string ToCardinal(long value) => ToCardinal(new System.Numerics.BigInteger(value));

    private static string ToCardinal(System.Numerics.BigInteger value)
    {
        if (value.IsZero) return "zero";
        if (value.Sign < 0) return "negative " + ToCardinal(-value);
        if (value < 1000) return ToCardinalSmall((int)value);

        var thousand = new System.Numerics.BigInteger(1000);
        int scale = 1;
        var divisor = thousand;
        while (scale + 1 < FormatScaleNames.Length && divisor * thousand <= value)
        {
            divisor *= thousand;
            scale++;
        }
        var quotient = value / divisor;
        var remainder = value % divisor;
        string s = ToCardinal(quotient) + " " + FormatScaleNames[scale];
        return remainder.IsZero ? s : s + " " + ToCardinal(remainder);
    }

    private static string ToCardinalSmall(int value)
    {
        string[] ones = { "", "one", "two", "three", "four", "five", "six", "seven",
                          "eight", "nine", "ten", "eleven", "twelve", "thirteen",
                          "fourteen", "fifteen", "sixteen", "seventeen", "eighteen", "nineteen" };
        if (value < 20) return ones[value];
        string[] tens = { "", "", "twenty", "thirty", "forty", "fifty", "sixty", "seventy", "eighty", "ninety" };
        if (value < 100)
        {
            string t = tens[value / 10];
            int o = value % 10;
            return o > 0 ? t + "-" + ones[o] : t;
        }
        string s = ones[value / 100] + " hundred";
        int rem = value % 100;
        return rem > 0 ? s + " " + ToCardinalSmall(rem) : s;
    }

    private static string ToOrdinal(long value) => ToOrdinal(new System.Numerics.BigInteger(value));

    private static string ToOrdinal(System.Numerics.BigInteger value)
    {
        if (value.IsZero) return "zeroth";
        if (value.Sign < 0) return "negative " + ToOrdinal(-value);

        string[] ordOnes = { "", "first", "second", "third", "fourth", "fifth", "sixth", "seventh",
                             "eighth", "ninth", "tenth", "eleventh", "twelfth", "thirteenth",
                             "fourteenth", "fifteenth", "sixteenth", "seventeenth", "eighteenth", "nineteenth" };
        if (value < 20) return ordOnes[(int)value];

        string[] ordTens = { "", "", "twentieth", "thirtieth", "fortieth", "fiftieth",
                             "sixtieth", "seventieth", "eightieth", "ninetieth" };
        if (value < 100)
        {
            int v = (int)value;
            if (v % 10 == 0) return ordTens[v / 10];
            string[] tens = { "", "", "twenty", "thirty", "forty", "fifty", "sixty", "seventy", "eighty", "ninety" };
            return tens[v / 10] + "-" + ordOnes[v % 10];
        }

        if (value < 1000)
        {
            var q = value / 100;
            var rem = value % 100;
            if (rem.IsZero) return ToCardinal(q) + " hundredth";
            return ToCardinal(q * 100) + " " + ToOrdinal(rem);
        }

        var thousand = new System.Numerics.BigInteger(1000);
        int scale = 1;
        var divisor = thousand;
        while (scale + 1 < FormatScaleNames.Length && divisor * thousand <= value)
        {
            divisor *= thousand;
            scale++;
        }
        var quotient = value / divisor;
        var remainder = value % divisor;
        if (remainder.IsZero)
            return ToCardinal(quotient) + " " + FormatScaleNames[scale] + "th";
        return ToCardinal(quotient * divisor) + " " + ToOrdinal(remainder);
    }

    private static string ToRoman(long value)
    {
        if (value <= 0 || value >= 4000) return value.ToString(); // out of range
        string[] thousands = { "", "M", "MM", "MMM" };
        string[] hundreds = { "", "C", "CC", "CCC", "CD", "D", "DC", "DCC", "DCCC", "CM" };
        string[] tens = { "", "X", "XX", "XXX", "XL", "L", "LX", "LXX", "LXXX", "XC" };
        string[] ones = { "", "I", "II", "III", "IV", "V", "VI", "VII", "VIII", "IX" };
        return thousands[value / 1000] + hundreds[(value % 1000) / 100] + tens[(value % 100) / 10] + ones[value % 10];
    }

    private static string ToOldRoman(long value)
    {
        if (value <= 0) return value.ToString(); // out of range
        // Old Roman: additive notation, no limit on M's
        var sb = new System.Text.StringBuilder();
        long ms = value / 1000;
        for (long i = 0; i < ms; i++) sb.Append('M');
        string[] hundreds = { "", "C", "CC", "CCC", "CCCC", "D", "DC", "DCC", "DCCC", "DCCCC" };
        string[] tens = { "", "X", "XX", "XXX", "XXXX", "L", "LX", "LXX", "LXXX", "LXXXX" };
        string[] ones = { "", "I", "II", "III", "IIII", "V", "VI", "VII", "VIII", "VIIII" };
        sb.Append(hundreds[(value % 1000) / 100]);
        sb.Append(tens[(value % 100) / 10]);
        sb.Append(ones[value % 10]);
        return sb.ToString();
    }

    /// <summary>Exception used as control flow for ~^ (up-and-out) in FORMAT.</summary>
    private class FormatUpAndOutException : Exception
    {
        public string PartialOutput { get; set; } = "";
        [ThreadStatic] private static FormatUpAndOutException? _instance;
        public static FormatUpAndOutException GetInstance(string partial)
        {
            _instance ??= new FormatUpAndOutException();
            _instance.PartialOutput = partial;
            return _instance;
        }
        private FormatUpAndOutException() : base() { }
    }

    /// <summary>Exception used as control flow for ~:^ (colon up-and-out) in FORMAT.
    /// Terminates the enclosing ~:{...~} or ~:@{...~} iteration.</summary>
    private class FormatColonUpAndOutException : Exception
    {
        public string PartialOutput { get; set; } = "";
        [ThreadStatic] private static FormatColonUpAndOutException? _instance;
        public static FormatColonUpAndOutException GetInstance(string partial)
        {
            _instance ??= new FormatColonUpAndOutException();
            _instance.PartialOutput = partial;
            return _instance;
        }
        private FormatColonUpAndOutException() : base() { }
    }

    /// <summary>Thread-static: true when the current sublist iteration is the last one.
    /// Used by ~:^ to decide whether to terminate the enclosing ~:{ or ~:@{ iteration.</summary>
    [ThreadStatic] private static bool _isLastSublist;
    [ThreadStatic] private static bool _inColonIteration;

    private static string? GetCharacterName(char c)
    {
        // Delegate to Runtime.CharName for consistency with (char-name c)
        return Runtime.CharName(c);
    }

    /// <summary>
    /// Format a floating-point number per CLHS 22.3.3.1 (~F directive).
    /// Parameters: w,d,k,overflowchar,padchar
    /// </summary>
    /// <param name="shortestDigits">See FormatExponentialFloat: round from the
    /// shortest round-trip decimal instead of the exact binary expansion. Set
    /// only by ~G, which derived d from that same representation.</param>
    private static string FormatFixedFloat(double value, int? w, int? d, int k, char? overflowChar, char padChar, bool atSign, bool isSingle, bool isDouble,
        bool shortestDigits = false, bool kOmitted = false)
        => FormatFixedFloatCore(value, w, d, k, overflowChar, padChar, atSign, isSingle, isDouble,
                                shortestDigits, out _, kOmitted);

    private static string FormatFixedFloatCore(double value, int? w, int? d, int k, char? overflowChar, char padChar, bool atSign, bool isSingle, bool isDouble,
        bool shortestDigits, out bool overflowed, bool kOmitted = false)
    {
        overflowed = false;
        double scaled = value * Math.Pow(10.0, k);
        bool negative = Compat.IsNegative(scaled);
        double absVal = Math.Abs(scaled);

        string result;

        if (d == null && w == null)
        {
            string raw = ScaledRoundTripText(value, k, isSingle);

            if (raw.Contains('E') || raw.Contains('e'))
                raw = ExpandScientificToFixed(raw);

            if (!raw.Contains('.'))
                raw += ".0";

            string sign = negative ? "-" : (atSign ? "+" : "");
            result = sign + raw;
        }
        else if (d == null)
        {
            // Choose d from the width, keeping the shortest fraction when it fits.
            string sign = negative ? "-" : (atSign ? "+" : "");
            int spaceleft = w!.Value - sign.Length;
            string raw = ScaledRoundTripText(value, k, isSingle);

            string intText = RoundShortestToFixed(raw, 0, Math.Abs(value), k);
            string str;
            if (spaceleft <= 1)
            {
                // SBCL: no room to choose, the shortest digits as they are.
                ExtractScientificDigits(raw, out var digits, out int exponent);
                // (with no scale factor given the suite expects (format nil "~1f" 0.01) to be ".0": a
                // value that rounds to no integer digit and has no column to spare)
                str = (absVal == 0 || (kOmitted && intText == "0" && absVal < 0.1)) ? ".0" : RenderFixedShortest(digits, exponent);
            }
            else
            {
                // SBCL's FLONUM-TO-STRING with a width: the digits of |x| rounded to W-1 places
                // counted from the units digit (so for |x| < 1, W-1 places after the point, not
                // significant digits), or, when that is longer, the integer digits of the scaled
                // value. The longer one wins; a tie goes to the width-limited one.
                int position = Math.Max(1, spaceleft - 1 + (k < 0 ? k : 0));
                SbclRelativeDigits(Math.Abs(value), isSingle, position, out var digitsW, out int exponentW);
                exponentW += k;
                string digitsI = intText.TrimEnd('0');
                if (digitsI.Length == 0) digitsI = "0";
                int exponentI = digitsI == "0" ? k - 1 : intText.Length - 1;
                str = absVal == 0
                    ? ".0"
                    : digitsW.Length >= digitsI.Length
                        ? RenderFixedShortest(digitsW, exponentW)
                        : RenderFixedShortest(digitsI, exponentI);
            }

            int space = spaceleft - str.Length;
            bool leadingPoint = str.Length > 0 && str[0] == '.';
            bool trailingPoint = str.Length > 0 && str[str.Length - 1] == '.';
            if (leadingPoint)
            {
                if (space > 0 || trailingPoint)
                    space--;
                else
                    leadingPoint = false;
            }
            if (trailingPoint)
            {
                // The zero after a final point is optional: it is dropped unless a column is
                // left for it (SBCL: (> spaceleft 0)), so (format nil "~3,,2F" 0.5d0) is "50.".
                // With no scale factor given and a single integer digit the suite's expectation
                // is kept instead: (format nil "~2f" 1.0) is "1.0", the zero stays when it takes
                // the last column (SBCL gives "1." for a double). With more integer digits the
                // zero is dropped as above: (format nil "~3f" 12.5) is "13.".
                if (space > 0 || (kOmitted && space >= 0 && str.Length <= 2))
                    space--;
                else
                    trailingPoint = false;
            }

            if (space < 0 && overflowChar.HasValue)
            {
                result = new string(overflowChar.Value, w.Value);
                overflowed = true;
            }
            else
            {
                result = new string(padChar, Math.Max(0, space)) + sign
                    + (leadingPoint ? "0" : "") + str + (trailingPoint ? "0" : "");
            }
        }
        else
        {
            // d is specified: exactly d digits after decimal point.
            string formatted = RoundShortestToFixed(ScaledRoundTripText(value, k, isSingle), d.Value, Math.Abs(value), k);
            if (d.Value == 0 && !formatted.Contains('.'))
                formatted += ".";

            string sign = negative ? "-" : (atSign ? "+" : "");
            result = sign + formatted;

            if (w.HasValue)
            {
                if (result.Length > w.Value)
                {
                    int dotPos = result.IndexOf('.');
                    if (dotPos >= 0)
                    {
                        string intPart = result.Substring(0, dotPos);
                        string fracPart = result.Substring(dotPos);
                        string signPart = "";
                        string digits3 = intPart;
                        if (intPart.StartsWith("-", System.StringComparison.Ordinal) || intPart.StartsWith("+", System.StringComparison.Ordinal))
                        {
                            signPart = intPart.Substring(0, 1);
                            digits3 = intPart.Substring(1);
                        }
                        if (digits3 == "0" && (fracPart.Length > 1 || !kOmitted))
                            result = signPart + fracPart;
                    }
                }

                if (result.Length > w.Value && overflowChar.HasValue)
                {
                    result = new string(overflowChar.Value, w.Value);
                    overflowed = true;
                }
                else if (result.Length < w.Value)
                {
                    result = new string(padChar, w.Value - result.Length) + result;
                }
            }
        }

        return result;
    }

    /// <summary>Whether the exact value of ABSVAL is at least 10^kInt - 10^(kInt-position)/2: rounding it half
    /// up to POSITION places counted from the units digit reaches the next power of ten.</summary>
    private static bool ExactAbsAtLeastCarryThreshold(double absVal, int kInt, int position)
    {
        long bits = BitConverter.DoubleToInt64Bits(absVal);
        int expBits = (int)((bits >> 52) & 0x7FF);
        long frac = bits & 0xFFFFFFFFFFFFFL;
        System.Numerics.BigInteger m = expBits == 0 ? frac : (frac | (1L << 52));
        int e = (expBits == 0 ? 1 : expBits) - 1075;
        // Scale by 10^S so that both sides are integers: S covers the binary fraction and the half unit.
        int s = Math.Max(Math.Max(-e, position - kInt + 1), 1);
        var ten = new System.Numerics.BigInteger(10);
        System.Numerics.BigInteger scaled = e >= 0
            ? m * System.Numerics.BigInteger.Pow(2, e) * System.Numerics.BigInteger.Pow(ten, s)
            : m * System.Numerics.BigInteger.Pow(5, -e) * System.Numerics.BigInteger.Pow(ten, s + e);
        // threshold = 10^(kInt+S) - 5 * 10^(kInt-position+S-1)
        var threshold = System.Numerics.BigInteger.Pow(ten, kInt + s)
                        - 5 * System.Numerics.BigInteger.Pow(ten, kInt - position + s - 1);
        return scaled >= threshold;
    }

    /// <summary>SBCL's (FLONUM-TO-DIGITS x POSITION T): the digits of |x| rounded POSITION places counted from
    /// the units digit. For |x| >= 1 that is POSITION significant digits; for |x| below 1 it is POSITION
    /// places after the point (0.05 at 1 is "1" times 10^-1, at 2 it is "5" times 10^-2). MsdExp is the
    /// power of ten of the first digit.</summary>
    private static void SbclRelativeDigits(double absVal, bool isSingle, int position,
                                           out string digits, out int msdExp)
    {
        string raw = RoundTripText(absVal, isSingle);
        ExtractScientificDigits(raw, out var all, out int e10);
        if (all == "0") { digits = "0"; msdExp = 0; return; }
        // K: the number of digits left of the point (0 below 1). SBCL rounds at 10^(K - POSITION),
        // except when rounding up there would carry |x| into the next power of ten: then it keeps one
        // more place, so that 99.9 at 2 is "99.9" and not "100".
        int kInt = e10 >= 0 ? e10 + 1 : 0;
        int fracDigits = Math.Max(0, all.Length - 1 - e10);
        int q = position - kInt;
        int f = Math.Max(Math.Max(fracDigits, q), 0) + 1;
        var big10 = new System.Numerics.BigInteger(10);
        var x = System.Numerics.BigInteger.Parse(all, System.Globalization.CultureInfo.InvariantCulture)
                * System.Numerics.BigInteger.Pow(big10, f - fracDigits);
        // Whether rounding |x| at 10^-q reaches 10^kInt is decided on the exact binary value, not on the
        // shortest digits: 9.95 reads back from "9.95" but is 9.949999..., so at one place it is 9.9.
        bool carry = ExactAbsAtLeastCarryThreshold(absVal, kInt, position);
        int p = kInt - position - (carry ? 1 : 0);   // the power of ten of the last digit kept
        if (kInt >= 1)
        {
            RoundShortestToSignificant(raw, kInt - p, absVal, 0, out digits, out msdExp);
            return;
        }
        string fixedText = RoundShortestToFixed(raw, -p, absVal, 0);
        int dot = fixedText.IndexOf('.');
        string flat = fixedText.Remove(dot, 1);
        int firstNonZero = 0;
        while (firstNonZero < flat.Length && flat[firstNonZero] == '0') firstNonZero++;
        if (firstNonZero == flat.Length) { digits = "0"; msdExp = -1; return; }
        digits = flat.Substring(firstNonZero).TrimEnd('0');
        msdExp = dot - firstNonZero - 1;
    }

    /// <summary>Render significant digits in fixed notation, always with a point.</summary>
    private static string RenderFixedShortest(string digits, int msdExp)
    {
        if (digits.Length == 0)
            return ".0";
        int point = msdExp + 1;
        if (point >= digits.Length)
            return digits + new string('0', point - digits.Length) + ".";
        if (point > 0)
            return digits.Substring(0, point) + "." + digits.Substring(point);
        return "." + new string('0', -point) + digits;
    }

    /// <summary>Round RAW's shortest digits to SIG significant digits.</summary>
    private static void RoundShortestToSignificant(string raw, int sig, double exactAbs, int k,
                                                   out string digits, out int msdExp)
    {
        ExtractScientificDigits(raw, out var all, out int exponent);
        if (all == "0" || sig <= 0)
        {
            digits = "0";
            msdExp = 0;
            return;
        }
        if (sig >= all.Length)
        {
            digits = all;
            msdExp = exponent;
            return;
        }

        var kept = all.Substring(0, sig).ToCharArray();
        bool roundUp;
        if (all[sig] == '5' && !HasNonZeroAfter(all, sig + 1))
            roundUp = CompareExactToDecimal(exactAbs,
                          System.Numerics.BigInteger.Parse(new string(kept) + "5",
                              System.Globalization.CultureInfo.InvariantCulture),
                          sig - exponent + k) >= 0;
        else
            roundUp = all[sig] >= '5';

        if (roundUp)
        {
            int i = kept.Length - 1;
            while (i >= 0 && kept[i] == '9') { kept[i] = '0'; i--; }
            if (i < 0)
            {
                digits = "1";
                msdExp = exponent + 1;
                return;
            }
            kept[i]++;
        }

        string trimmed = new string(kept).TrimEnd('0');
        if (trimmed.Length == 0)
        {
            digits = "0";
            msdExp = 0;
            return;
        }
        digits = trimmed;
        msdExp = exponent;
    }

    /// <summary>
    /// Trim trailing zeros from a fixed-format number string, keeping at least one digit after the decimal point.
    /// </summary>
    /// <summary>
    /// Expand a scientific-notation string ("1.5E+12", "1.234E-5") into plain
    /// fixed-point notation, moving the decimal point through the digit string
    /// rather than re-rounding the value. The digits it is given are already the
    /// shortest round-trip representation, and that is what must be printed.
    /// </summary>
    /// <summary>
    /// Render RAW (a shortest-round-trip "R" string, in either fixed or
    /// scientific notation) with exactly D digits after the decimal point,
    /// rounding half-up on the digit string. Going through the binary value
    /// instead would reintroduce the digits past the shortest representation,
    /// which is the whole thing being avoided.
    /// </summary>
    /// <summary>The shortest decimal that reads back as VALUE, as text: the "R"
    /// round trip of the float's own width.</summary>
    private static string RoundTripText(double absVal, bool isSingle)
        => isSingle
            ? FloatText.R(((float)absVal))
            : FloatText.R(absVal);

    /// <summary>The shortest round-trip digits of |VALUE| with the decimal point
    /// moved K places: the digits ~F prints for scale factor K. Moving the point in
    /// the digit string keeps them exact; multiplying the float by 10^K first
    /// rounds, and printed 1.2345678901234567d20 at k=1 as ...68e21 where the
    /// digits are ...67.</summary>
    private static string ScaledRoundTripText(double value, int k, bool isSingle)
    {
        string raw = RoundTripText(Math.Abs(value), isSingle);
        if (k == 0 || double.IsInfinity(value) || double.IsNaN(value)) return raw;
        ExtractScientificDigits(raw, out var digits, out int msdExp);
        if (digits == "0") return raw;
        return digits.Substring(0, 1) + "." + digits.Substring(1) + "E"
            + (msdExp + k).ToString(System.Globalization.CultureInfo.InvariantCulture);
    }

    /// <param name="exactAbs">The float being printed, before any scaling: the
    /// value whose exact binary expansion decides a rounding tie.</param>
    /// <param name="k">The ~F scale factor RAW has already been shifted by.</param>
    private static string RoundShortestToFixed(string raw, int d, double exactAbs, int k = 0)
    {
        // The usual case, plain digits "I.FFFF" with more fraction digits than D and no tie to settle on the binary
        // value: round the digit run once in a stack buffer instead of through the intermediate strings below.
        if (d > 0 && d <= 32)
        {
            int fdot = raw.IndexOf('.');
            if (fdot > 0 && fdot <= 40 && raw.Length - fdot - 1 > d && raw.AsSpan().IndexOfAny('E', 'e') < 0)
            {
                char fc = raw[fdot + 1 + d];
                if (!(fc == '5' && !HasNonZeroAfter(raw, fdot + d + 2)))
                {
                    int fn = fdot + d;
                    Span<char> fbuf = stackalloc char[fn + 1];
                    raw.AsSpan(0, fdot).CopyTo(fbuf.Slice(1));
                    raw.AsSpan(fdot + 1, d).CopyTo(fbuf.Slice(1 + fdot));
                    int fstart = 1;
                    if (fc >= '5')
                    {
                        int fi = fn;
                        while (fi >= 1)
                        {
                            if (fbuf[fi] == '9') { fbuf[fi] = '0'; fi--; }
                            else { fbuf[fi]++; break; }
                        }
                        if (fi < 1) { fbuf[0] = '1'; fstart = 0; }
                    }
                    int fIntLen = fdot + (1 - fstart);
                    Span<char> fres = stackalloc char[fn + 2];
                    fbuf.Slice(fstart, fIntLen).CopyTo(fres);
                    fres[fIntLen] = '.';
                    fbuf.Slice(fstart + fIntLen, d).CopyTo(fres.Slice(fIntLen + 1));
                    return fres.Slice(0, fIntLen + 1 + d).ToString();
                }
            }
        }
        var fixedStr = (raw.Contains('E') || raw.Contains('e'))
            ? ExpandScientificToFixed(raw)
            : (raw.Contains('.') ? raw : raw + ".0");
        int dot = fixedStr.IndexOf('.');
        string intPart = fixedStr.Substring(0, dot);
        string frac = fixedStr.Substring(dot + 1);
        if (frac.Length <= d)
            return intPart + (d == 0 ? "" : "." + frac.PadRight(d, '0'));

        // Round at position d, carrying through the digit string. The shortest
        // digits decide every case but one: when what is dropped is exactly "5",
        // the shortest decimal sits on the midpoint but the float itself usually
        // does not. 2.675d0 is really 2.67499999999999982..., so ~,2F must give
        // "2.67" (as SBCL does), not "2.68". Only then look at the exact binary
        // value; a true tie (0.125 to 2 places) rounds up, as SBCL does.
        var kept = (intPart + frac.Substring(0, d)).ToCharArray();
        bool roundUp;
        if (frac[d] == '5' && !HasNonZeroAfter(frac, d + 1))
            roundUp = CompareExactToDecimal(exactAbs,
                          System.Numerics.BigInteger.Parse(new string(kept) + "5",
                              System.Globalization.CultureInfo.InvariantCulture),
                          d + 1 + k) >= 0;
        else
            roundUp = frac[d] >= '5';
        if (roundUp)
        {
            int i = kept.Length - 1;
            while (i >= 0)
            {
                if (kept[i] == '9') { kept[i] = '0'; i--; }
                else { kept[i]++; break; }
            }
            if (i < 0) kept = ("1" + new string(kept)).ToCharArray();
        }
        var all = new string(kept);
        int intLen = all.Length - d;
        return d == 0 ? all : all.Substring(0, intLen) + "." + all.Substring(intLen);
    }

    /// <summary>Compare the exact binary value of the finite, non-negative double X
    /// with the decimal N x 10^-SCALE: negative, zero or positive as X is below, at
    /// or above it.</summary>
    private static int CompareExactToDecimal(double x, System.Numerics.BigInteger n, int scale)
    {
        long bits = BitConverter.DoubleToInt64Bits(x);
        int biased = (int)((bits >> 52) & 0x7FF);
        long mant = bits & 0xFFFFFFFFFFFFFL;
        int e;
        if (biased == 0) e = -1074;
        else { mant |= 1L << 52; e = biased - 1075; }
        // x = mant * 2^e; compare mant * 2^e * 10^scale with n.
        var lhs = new System.Numerics.BigInteger(mant);
        var rhs = n;
        if (scale >= 0) lhs *= System.Numerics.BigInteger.Pow(10, scale);
        else rhs *= System.Numerics.BigInteger.Pow(10, -scale);
        if (e >= 0) lhs <<= e; else rhs <<= -e;
        return lhs.CompareTo(rhs);
    }

    private static string ExpandScientificToFixed(string raw)
    {
        ExtractScientificDigits(raw, out var digits, out int msdExp);
        if (digits.Length == 0 || digits == "0") return "0.0";
        if (msdExp >= 0)
        {
            // Integer part is digits[0 .. msdExp]; pad with zeros if the digit
            // string runs out before the decimal point does.
            if (msdExp + 1 >= digits.Length)
                return digits + new string('0', msdExp + 1 - digits.Length) + ".0";
            return digits.Substring(0, msdExp + 1) + "." + digits.Substring(msdExp + 1);
        }
        // Value < 1: "0." then -msdExp-1 leading zeros, then the digits.
        return "0." + new string('0', -msdExp - 1) + digits;
    }

    private static string TrimTrailingZerosFixed(string s)
    {
        int dotPos = s.IndexOf('.');
        if (dotPos < 0) return s;
        int lastNonZero = s.Length - 1;
        while (lastNonZero > dotPos + 1 && s[lastNonZero] == '0')
            lastNonZero--;
        return s.Substring(0, lastNonZero + 1);
    }

    /// <summary>
    /// Format a floating-point number in exponential notation (~E directive).
    /// Parameters: w,d,e,k,overflowchar,padchar,exponentchar
    /// </summary>
    // Parse a .NET-formatted scientific/fixed string into raw digits + decimal exponent.
    // Result: allDigits contains significant digits (leading digit nonzero unless value==0),
    // msdExp = base-10 exponent of the most-significant digit,
    // so the value = digits * 10^(msdExp - allDigits.Length + 1).
    // E.g., "9.6342800939043076E-322" -> allDigits="96342800939043076", msdExp=-322.
    private static void ExtractScientificDigits(string s, out string allDigits, out int msdExp)
    {
        if (s.Length > 0 && (s[0] == '-' || s[0] == '+')) s = s.Substring(1);
        int eIdx = s.IndexOf('E');
        if (eIdx < 0) eIdx = s.IndexOf('e');
        int exp = 0;
        string mant = s;
        if (eIdx >= 0)
        {
            exp = int.Parse(s.Substring(eIdx + 1), System.Globalization.CultureInfo.InvariantCulture);
            mant = s.Substring(0, eIdx);
        }
        int dotIdx = mant.IndexOf('.');
        string digits;
        int msdPosFromFirst; // exponent offset of the first digit
        if (dotIdx < 0)
        {
            // "12345" with possible exponent
            digits = mant;
            msdPosFromFirst = digits.Length - 1; // first digit is at 10^(len-1)
        }
        else
        {
            string intPart = mant.Substring(0, dotIdx);
            string fracPart = mant.Substring(dotIdx + 1);
            if (intPart.Length == 0 || (intPart == "0"))
            {
                // "0.00012345" -> leading zeros in frac define exponent
                int lz = 0;
                while (lz < fracPart.Length && fracPart[lz] == '0') lz++;
                digits = fracPart.Substring(lz);
                msdPosFromFirst = -(lz + 1);
            }
            else
            {
                digits = intPart + fracPart;
                msdPosFromFirst = intPart.Length - 1;
            }
        }
        // Strip trailing zeros (they are not significant), but keep at least one digit
        int lastNZ = digits.Length - 1;
        while (lastNZ > 0 && digits[lastNZ] == '0') lastNZ--;
        digits = digits.Substring(0, lastNZ + 1);
        if (digits.Length == 0) digits = "0";
        allDigits = digits;
        msdExp = exp + msdPosFromFirst;
    }

    private static bool HasNonZeroAfter(string s, int start)
    {
        for (int i = start; i < s.Length; i++)
            if (s[i] != '0') return true;
        return false;
    }

    /// <summary>Significant decimal digits of ABSVAL from which rounding to N digits gives
    /// the same answer as rounding the value itself.
    ///
    /// Asking for N+3 digits is not the same as asking for the value: .NET rounds exactly
    /// at whatever precision is requested, so rounding that result again at N is a double
    /// rounding, and the two disagree when the discarded part sits right at the tie. (With
    /// G17, enough to round-trip a double, not enough to round it, ~E printed
    /// 1.051215004350025d24 to 15 digits as ...435002 where the exact value gives ...435003:
    /// G17's last digit 5 looks like an exact tie, while the real remainder is above it.)
    ///
    /// So: probe at N+3, which decides every case except digits[N] == '5' followed by
    /// zeros: precisely the shape a tie, a hair above it, and a hair below it all collapse
    /// to. Only then take the full expansion, which terminates for every double (at most
    /// 767 significant digits) and leaves the caller's tie rule to act on a real tie.</summary>
    private static void SignificantDigitsForRounding(double absVal, int n,
                                                     out string allDigits, out int msdExp,
                                                     bool isSingle = false, bool shortestDouble = false)
    {
        if (shortestDouble && !isSingle)
        {
            // ~G with d omitted took d from the shortest round-trip decimal: digits past it are
            // zeros, not the binary expansion ((format nil "~G" 1d-20) is 1.000...d-20).
            ExtractScientificDigits(FloatText.R(absVal), out allDigits, out msdExp);
            return;
        }
        if (isSingle)
        {
            // A single-float carries only the digits of its shortest round-trip
            // decimal; probing the WIDENED double with "G17" resurrects the exact
            // binary expansion, so (format nil "~G" 1.234e-5) came out
            // "1.23399996e-5" instead of "1.234e-5". Zeros past the shortest
            // representation are the correct digits to round from.
            ExtractScientificDigits(
                FloatText.R(((float)absVal)),
                out allDigits, out msdExp);
            return;
        }
        int probe = Math.Max(17, n + 3);
        ExtractScientificDigits(
            absVal.ToString("G" + probe, System.Globalization.CultureInfo.InvariantCulture),
            out allDigits, out msdExp);
        if (n >= 0 && n < allDigits.Length
            && allDigits[n] == '5' && !HasNonZeroAfter(allDigits, n + 1))
        {
            ExtractScientificDigits(
                absVal.ToString("G767", System.Globalization.CultureInfo.InvariantCulture),
                out allDigits, out msdExp);
        }
    }

    /// <summary>
    /// CLHS's q for ~G: "the number of digits needed to print arg with no loss of
    /// information". Counted over the FIXED-POINT free-format text, not over the
    /// round-trip significand -- 1.0d10 prints as "10000000000." and so needs 11
    /// digits, which is what puts a round number in ~F rather than ~E. (Length of
    /// that text less its decimal point, matching SBCL, whose output is the
    /// reference here; reading "without trailing zeros" strictly would send every
    /// large round number to ~E instead.)
    /// </summary>
    private static int GeneralDigitCount(double value, bool isSingle)
    {
        if (value == 0.0 || double.IsNaN(value) || double.IsInfinity(value)) return 0;
        var inv = System.Globalization.CultureInfo.InvariantCulture;
        string r = isSingle
            ? FloatText.R(Math.Abs((float)value))
            : FloatText.R(Math.Abs(value));
        ExtractScientificDigits(r, out var digits, out int msdExp);
        digits = digits.TrimEnd('0');
        if (digits.Length == 0) digits = "0";
        int len;
        if (msdExp >= 0)
        {
            // "1234.5": msdExp+1 integer digits, the point, whatever is left over
            int intDigits = msdExp + 1;
            int fracDigits = Math.Max(0, digits.Length - intDigits);
            len = intDigits + 1 + fracDigits;
        }
        else
        {
            // ".0001": the point, the zeros that follow it, then the digits
            len = 1 + (-msdExp - 1) + digits.Length;
        }
        return len == 1 ? 1 : len - 1;
    }

    /// <summary>
    /// The exponent marker ~E uses when none is given: "e" for a value whose type
    /// is already *READ-DEFAULT-FLOAT-FORMAT*, otherwise the marker naming the
    /// type it actually has, so the printed text reads back as the same float.
    /// </summary>
    private static char DefaultExponentChar(bool isSingle, bool isDouble)
    {
        var fmt = Runtime.GetReadDefaultFloatFormat();
        bool defaultIsSingle = fmt == "SINGLE-FLOAT" || fmt == "SHORT-FLOAT";
        bool defaultIsDouble = fmt == "DOUBLE-FLOAT" || fmt == "LONG-FLOAT";
        if (isSingle) return defaultIsSingle ? 'e' : 'f';
        if (isDouble) return defaultIsDouble ? 'e' : 'd';
        return 'e';
    }

    /// <summary>Shortest round-trip digits and their 1-based exponent.</summary>
    private static void ShortestWidthDigits(double absVal, bool isSingle,
                                            out string digits, out int numExpt)
    {
        var inv = System.Globalization.CultureInfo.InvariantCulture;
        string s = isSingle
            ? FloatText.R(((float)absVal))
            : FloatText.R(absVal);
        ExtractScientificDigits(s, out digits, out int msdExp);
        digits = digits.TrimEnd('0');
        if (digits.Length == 0) digits = "0";
        numExpt = msdExp + 1;
    }

    private static string RoundWidthDigits(string digits, int keep, ref int msdExp)
    {
        int firstDropped = digits[keep] - '0';
        string truncated = digits.Substring(0, keep);
        if (firstDropped >= 5)
        {
            var arr = truncated.ToCharArray();
            int i = arr.Length - 1;
            while (i >= 0)
            {
                if (arr[i] == '9') { arr[i] = '0'; i--; }
                else { arr[i]++; break; }
            }
            if (i < 0) { msdExp++; truncated = "1" + new string(arr); }
            else truncated = new string(arr);
        }
        return truncated;
    }

    private static void RoundWidthSignificant(double absVal, bool isSingle, int n,
                                              out string digits, out int eGen)
    {
        ShortestWidthDigits(absVal, isSingle, out string raw, out int numExpt);
        int msdExp = numExpt - 1;
        if (n < raw.Length)
        {
            int baseExp = msdExp;
            string first = RoundWidthDigits(raw, n, ref msdExp);
            // A carry at the width limit can leave room for one more digit.
            if (first.Length > n && n + 1 <= raw.Length)
            {
                int exp2 = baseExp;
                string second = n + 1 < raw.Length
                    ? RoundWidthDigits(raw, n + 1, ref exp2)
                    : raw;
                if (second.Length <= n + 1)
                {
                    first = second;
                    msdExp = exp2;
                }
            }
            raw = first;
        }
        digits = raw.TrimEnd('0');
        if (digits.Length == 0) digits = "0";
        eGen = msdExp + 1;
    }

    private static void RoundWidthPlace(double absVal, bool isSingle, int place,
                                        out string digits, out int eGen)
    {
        ShortestWidthDigits(absVal, isSingle, out string raw, out int numExpt);
        int msdExp = numExpt - 1;
        int keep = msdExp - place + 1;
        if (keep <= 0)
        {
            if (keep < 0 || raw[0] < '5')
            {
                digits = "0";
                eGen = 0;
                return;
            }
            digits = "1";
            eGen = place + 1;
            return;
        }
        if (keep < raw.Length) raw = RoundWidthDigits(raw, keep, ref msdExp);
        digits = raw.TrimEnd('0');
        if (digits.Length == 0) digits = "0";
        eGen = msdExp + 1;
    }

    /// <summary>~E with w and no d: print the digits the field allows, then pad.</summary>
    private static string FormatExponentialFitWidth(double absVal, bool negative, int w,
        int k, int? e, char? overflowChar, char padChar, char expChar, bool atSign, bool isSingle)
    {
        var inv = System.Globalization.CultureInfo.InvariantCulture;
        int numExpt;
        string shortest;
        if (absVal == 0.0)
        {
            shortest = "0";
            numExpt = 1;
        }
        else
        {
            ShortestWidthDigits(absVal, isSingle, out shortest, out numExpt);
        }

        int expt = numExpt - k;
        string estr = Math.Abs(expt).ToString(inv);
        int eVal = e ?? 0;
        int elen = e.HasValue ? Math.Max(estr.Length, eVal) : estr.Length;
        int signLen = (negative || atSign) ? 1 : 0;
        if (e.HasValue && estr.Length > eVal && overflowChar.HasValue)
            return new string(overflowChar.Value, w);
        int sl = w - 2 - elen - signLen;

        string digits;
        int eGen;
        if (absVal == 0.0)
        {
            digits = "0";
            eGen = 0;
        }
        else if (sl > 1)
        {
            int nW = Math.Max(1, sl - 1 + (k < 0 ? k : 0));
            string wDigits;
            int wGen;
            if (numExpt >= 0)
                RoundWidthSignificant(absVal, isSingle, nW, out wDigits, out wGen);
            else
                RoundWidthPlace(absVal, isSingle, -nW, out wDigits, out wGen);

            int fmin = k < 0 ? 1 : 0;
            RoundWidthPlace(absVal, isSingle, -(fmin + k), out string fDigits, out int fGen);
            if (wDigits.Length >= fDigits.Length)
            {
                digits = wDigits;
                eGen = wGen;
            }
            else
            {
                digits = fDigits;
                eGen = fGen;
            }
        }
        else
        {
            digits = shortest;
            eGen = numExpt;
        }

        int eFinal = absVal == 0.0 ? 0 : eGen - numExpt + k;
        string sig;
        bool leadingPoint = false;
        bool trailingPoint = false;
        if (eFinal > 0)
        {
            if (digits.Length <= eFinal)
            {
                sig = digits + new string('0', eFinal - digits.Length) + ".";
                trailingPoint = true;
            }
            else
            {
                sig = digits.Substring(0, eFinal) + "." + digits.Substring(eFinal);
            }
        }
        else
        {
            sig = "." + new string('0', -eFinal) + digits;
            leadingPoint = true;
        }

        int space = sl - sig.Length;
        bool addLeadingZero = false;
        bool addTrailingZero = false;
        if (leadingPoint && (space > 0 || trailingPoint))
        {
            addLeadingZero = true;
            space--;
        }
        if (trailingPoint)
        {
            if (space > 0)
            {
                addTrailingZero = true;
                space--;
            }
        }
        if (space < 0 && overflowChar.HasValue)
            return new string(overflowChar.Value, w);

        string expDigits = estr;
        if (e.HasValue && expDigits.Length < eVal)
            expDigits = expDigits.PadLeft(eVal, '0');
        string expSign = expt >= 0 ? "+" : "-";
        string sign = negative ? "-" : (atSign ? "+" : "");
        string prefix = space > 0 ? new string(padChar, space) : "";
        return prefix + sign + (addLeadingZero ? "0" : "") + sig
               + (addTrailingZero ? "0" : "") + expChar + expSign + expDigits;
    }

    /// <param name="shortestDigits">Round from the value's shortest round-trip
    /// decimal rather than its exact binary expansion. Set only by ~G when it
    /// derived d itself from that same shortest representation; a user-supplied
    /// d means "round the actual value to d digits" and must use the exact
    /// expansion (ansi-test FORMAT.E.26 checks that against the rational).</param>
    /// <summary>Digits of a fixed-notation float text ("1234567.9", "0.0012", "-3.5") as "d.ddde<exp>".</summary>
    private static string FixedToScientific(string fixedText)
    {
        bool neg = fixedText.StartsWith("-", System.StringComparison.Ordinal);
        string t = neg ? fixedText.Substring(1) : fixedText;
        int dot = t.IndexOf('.');
        string ip = dot < 0 ? t : t.Substring(0, dot);
        string fp = dot < 0 ? "" : t.Substring(dot + 1);
        string digits = (ip + fp).TrimStart('0');
        int leadingZerosRemoved = (ip + fp).Length - digits.Length;
        if (digits.Length == 0) return (neg ? "-" : "") + "0.0e0";
        int exp10 = ip.Length - leadingZerosRemoved - 1;
        digits = digits.TrimEnd('0');
        if (digits.Length == 0) digits = "0";
        string mant = digits.Substring(0, 1) + "." + (digits.Length > 1 ? digits.Substring(1) : "0");
        return (neg ? "-" : "") + mant + "e" + exp10.ToString(System.Globalization.CultureInfo.InvariantCulture);
    }

    private static string FormatExponentialFloat(double value, int? w, int? d, int? e, int k,
        char? overflowChar, char padChar, char? exponentChar, bool atSign, bool isSingle, bool isDouble,
        bool shortestDigits = false)
    {
        bool negative = Compat.IsNegative(value);
        double absVal = Math.Abs(value);

        // CLHS 22.3.3.2: with no exptchar parameter the marker is the one PRIN1
        // would use -- "e" when the value's type is *READ-DEFAULT-FLOAT-FORMAT*,
        // otherwise the marker for its own type. A bare uppercase E went out for
        // every float, which disagreed both with the standard and with this
        // implementation's own printer (which already writes 1.0d10 in lower case).
        char expChar = exponentChar ?? DefaultExponentChar(isSingle, isDouble);

        if (!d.HasValue && w.HasValue)
            return FormatExponentialFitWidth(absVal, negative, w.Value, k, e, overflowChar,
                                             padChar, expChar, atSign, isSingle);

        // Handle zero
        if (absVal == 0.0)
        {
            int eVal = e ?? 1;
            string zSign = negative ? "-" : (atSign ? "+" : "");
            string digits;
            if (!d.HasValue)
                digits = "0.0";
            else if (k <= 0)
                digits = "0." + new string('0', Math.Max(d.Value, 1));
            else
                digits = "0." + new string('0', Math.Max(1, d.Value - k + 1));
            int zeroExp = 1 - k;
            string expDigits = Math.Abs(zeroExp).ToString(System.Globalization.CultureInfo.InvariantCulture);
            if (e.HasValue && expDigits.Length < eVal)
                expDigits = expDigits.PadLeft(eVal, '0');
            if (e.HasValue && expDigits.Length > eVal && overflowChar.HasValue && w.HasValue)
                return new string(overflowChar.Value, w.Value);
            string tail = expChar + (zeroExp >= 0 ? "+" : "-") + expDigits;
            if (w.HasValue && zSign.Length + digits.Length + tail.Length > w.Value
                && digits.StartsWith("0.", StringComparison.Ordinal))
                digits = digits.Substring(1);
            string result = zSign + digits + tail;
            if (w.HasValue)
            {
                if (result.Length > w.Value && overflowChar.HasValue)
                    return new string(overflowChar.Value, w.Value);
                if (result.Length < w.Value)
                    result = new string(padChar, w.Value - result.Length) + result;
            }
            return result;
        }

        // Compute the exponent via high-precision string roundtrip.
        // Using Math.Log10 + Math.Pow causes rounding errors for values
        // outside normal range (subnormals, near-infinity); ToString("G17"+)
        // uses .NET's correctly-rounded algorithm that works for subnormals.
        int exponent;
        {
            // "G17" gives exact 17-digit round-trip for all doubles including
            // subnormals. For a single-float the WIDENED double is not the value
            // being printed: 1.0e-4 widens to 9.999999747378752e-5, whose
            // exponent is one lower. That used to be masked because rounding
            // those 9s carried back up; once the digits come from the shortest
            // representation there is no carry, so the exponent has to be read
            // off the same shortest representation.
            string gs = (isSingle && shortestDigits)
                ? FloatText.R(((float)absVal))
                : shortestDigits
                    ? FloatText.R(absVal)
                    : absVal.ToString("G17", System.Globalization.CultureInfo.InvariantCulture);
            int eIdxG = gs.IndexOf('E');
            if (eIdxG < 0) eIdxG = gs.IndexOf('e');
            if (eIdxG >= 0)
            {
                exponent = int.Parse(gs.Substring(eIdxG + 1), System.Globalization.CultureInfo.InvariantCulture) + 1;
            }
            else
            {
                // Fixed notation (no exponent in string): compute manually
                int dotIdxG = gs.IndexOf('.');
                string ipart = dotIdxG < 0 ? gs : gs.Substring(0, dotIdxG);
                if (ipart == "0")
                {
                    // "0.00012345" form: count leading zeros after dot
                    string frac = dotIdxG < 0 ? "" : gs.Substring(dotIdxG + 1);
                    int lz = 0;
                    while (lz < frac.Length && frac[lz] == '0') lz++;
                    exponent = lz < frac.Length ? -lz : 0;
                }
                else
                {
                    exponent = ipart.Length;
                }
            }
        }
        // Adjust for scale factor k: the number printed is absVal / 10^(exponent-k)
        // meaning k digits appear before the decimal point
        int adjustedExp = exponent - k;

        // Determine d (number of digits after the decimal point)
        int dActual;
        bool dOmitted = !d.HasValue;
        bool trimTrailingZeros = false;
        if (d.HasValue)
        {
            dActual = d.Value;
            // CLHS 22.3.3.2: a negative k has to be greater than -d; where it is not, a
            // larger d is used (one more digit than the zeros k asks for), as SBCL and CLISP do.
            if (k < 0 && dActual + k < 1) dActual = 1 - k;
        }
        else if (!w.HasValue)
        {
            // d omitted, no width constraint: use round-trip accurate representation (same as prin1).
            // Compute via NormalizePrinterFloat to avoid floating-point errors in significand.
            string rStr = isSingle
                ? FloatText.R(((float)value))
                : FloatText.R(value);
            rStr = NormalizePrinterFloat(rStr, absVal);
            // A value in the printer's fixed range ("3.1415927") is turned into the same digits
            // in scientific form, not rounded to a default number of decimals.
            if (rStr.IndexOf('e') < 0 && rStr.IndexOf('E') < 0) rStr = FixedToScientific(rStr);
            // rStr is now scientific like "1.23456789e7" or "-1.0e-4" (the printer
            // writes the marker in lower case; accept either).
            int rEIdx = rStr.IndexOf('e');
            if (rEIdx < 0) rEIdx = rStr.IndexOf('E');
            if (rEIdx >= 0)
            {
                string rSigFull = rStr.Substring(0, rEIdx).TrimStart('-'); // e.g. "1.23456789"
                string rExpStr = rStr.Substring(rEIdx + 1);                // e.g. "7" or "-4"
                bool rExpNeg = rExpStr.StartsWith("-", System.StringComparison.Ordinal);
                int rExp = (rExpNeg ? -1 : 1) * int.Parse(rExpStr.TrimStart('-'), System.Globalization.CultureInfo.InvariantCulture); // exponent in "1-digit-before-dot" form

                // Apply k shift: move decimal point (k-1) places right, adjust exponent
                // For default k=1: no shift needed, exponent stays at rExp
                int kShift = k - 1; // positive = move right
                int finalExp = rExp - kShift;

                // Shift the decimal in rSigFull by kShift positions
                int dotPos = rSigFull.IndexOf('.');
                string allDigitsR = dotPos < 0 ? rSigFull : rSigFull.Replace(".", "");
                // dotPos from left in allDigitsR: was dotPos (0-indexed after leading digit)
                // After k-shift: new dot position in allDigitsR = dotPos + kShift
                int newDotPos = (dotPos < 0 ? allDigitsR.Length : dotPos) + kShift;
                // Clamp and reconstruct sigStr
                string sigStr2;
                if (newDotPos <= 0)
                {
                    // All digits are after the decimal: "0.00..." prefix
                    string sigDigits = allDigitsR.TrimEnd('0');
                    if (sigDigits.Length == 0) sigDigits = "0";
                    sigStr2 = "0." + new string('0', -k) + sigDigits;
                    finalExp = rExp + 1 - k;
                }
                else if (newDotPos >= allDigitsR.Length)
                {
                    // All digits before decimal
                    sigStr2 = allDigitsR + new string('0', newDotPos - allDigitsR.Length) + ".0";
                }
                else
                {
                    sigStr2 = allDigitsR.Substring(0, newDotPos) + "." + allDigitsR.Substring(newDotPos);
                    // Trim trailing zeros but keep at least one
                    int dp = sigStr2.IndexOf('.');
                    if (dp >= 0) {
                        string frac = sigStr2.Substring(dp + 1).TrimEnd('0');
                        if (frac.Length == 0) frac = "0";
                        sigStr2 = sigStr2.Substring(0, dp + 1) + frac;
                    }
                }

                // Build the result
                string sign2 = negative ? "-" : (atSign ? "+" : "");
                string expSign2 = finalExp >= 0 ? "+" : "-";
                string expDigits2 = Math.Abs(finalExp).ToString();
                if (e.HasValue && expDigits2.Length < e.Value)
                    expDigits2 = expDigits2.PadLeft(e.Value, '0');
                return sign2 + sigStr2 + expChar + expSign2 + expDigits2;
            }
            else
            {
                // Fixed notation (value in normal printer range): fallback to regular path
                if (isSingle) dActual = 6;
                else dActual = 15;
                trimTrailingZeros = true; // d was defaulted, not width-derived
            }
        }
        else
        {
            // d omitted, width constraint given
            int eVal = e ?? 1;
            int signLen = (negative || atSign) ? 1 : 0;
            int expPartLen = 1 + 1 + eVal; // expChar + sign + eDigits
            dActual = w.Value - signLen - (k >= 1 ? k : 1) - 1 - expPartLen;
            if (dActual < 0) dActual = 0;
        }

        // Total significant digits = dActual + (k >= 1 ? k : 0) when k > 0
        // When k=1 (default): 1 digit before dot, dActual after
        // When k=0: 0 before dot, dActual after, but there's a leading "0."
        // When k=-1: 0 before dot, but we shift right so "0.0d1d2..."
        // General: totalSigDigits = dActual + k (when k >= 1), or dActual + k (adjusted)

        // The printed significand has totalDigits = d + (k > 0 ? k : 1) significant digits
        // But when k <= 0, there are |k| leading zeros in the fraction
        int totalSigDigits;
        if (k >= 1)
            totalSigDigits = dActual + k;
        else
            totalSigDigits = dActual + k; // k<=0: fewer sig digits because |k| zeros pad the front

        // Compute how many significant digits to emit and how to place them.
        // CLHS 22.3.3.2: For k>=1, k digits before dot and (d-k+1) after. For k<=0,
        // 0 before dot, d after dot including |k| leading zeros.
        int digitsBeforeDot, digitsAfterDot, leadingZeros, totalDigitsToEmit;
        if (k >= 1)
        {
            digitsBeforeDot = k;
            digitsAfterDot = Math.Max(0, dActual - k + 1);
            leadingZeros = 0;
            totalDigitsToEmit = digitsBeforeDot + digitsAfterDot;
        }
        else
        {
            digitsBeforeDot = 0;
            digitsAfterDot = dActual;
            leadingZeros = -k;
            totalDigitsToEmit = Math.Max(0, digitsAfterDot - leadingZeros);
        }
        if (totalDigitsToEmit < 1) totalDigitsToEmit = 1; // need at least one digit

        // Digits to round from: enough that rounding them equals rounding the value.
        SignificantDigitsForRounding(absVal, totalDigitsToEmit, out string allDigits, out int msdExp,
                                     isSingle && shortestDigits, !isSingle && shortestDigits);

        // Round allDigits to totalDigitsToEmit significant digits (round-half-up, then normalize).
        bool carry = false;
        if (totalDigitsToEmit < allDigits.Length)
        {
            int firstDropped = allDigits[totalDigitsToEmit] - '0';
            string truncated = allDigits.Substring(0, totalDigitsToEmit);
            // An exact tie rounds away from zero, the rule the fixed-point path
            // (RoundShortestToFixed) already uses and the one SBCL applies. The two
            // disagreeing showed up as ~G printing 1.234e+3 for (format nil "~,3g"
            // 1234.5) while its own ~F branch would have rounded up.
            bool roundUp = firstDropped >= 5;
            if (roundUp)
            {
                var arr = truncated.ToCharArray();
                int i = arr.Length - 1;
                while (i >= 0)
                {
                    if (arr[i] == '9') { arr[i] = '0'; i--; } else { arr[i]++; break; }
                }
                if (i < 0) { carry = true; truncated = "1" + new string(arr); }
                else truncated = new string(arr);
            }
            allDigits = truncated;
        }
        else if (totalDigitsToEmit > allDigits.Length)
        {
            allDigits = allDigits + new string('0', totalDigitsToEmit - allDigits.Length);
        }

        // Handle carry (e.g. 9.99 -> 10.00): exponent bumps up
        if (carry)
        {
            exponent++;
            adjustedExp++;
            // Drop the last digit since we added a leading "1"
            if (allDigits.Length > totalDigitsToEmit)
                allDigits = allDigits.Substring(0, totalDigitsToEmit);
        }

        // Assemble sigStr: digitsBeforeDot before dot, leadingZeros + digitsAfterDot-leadingZeros after
        string sigStr;
        if (digitsBeforeDot > 0)
        {
            // k digits before dot, (d-k+1) digits after
            if (allDigits.Length <= digitsBeforeDot)
            {
                sigStr = allDigits.PadRight(digitsBeforeDot, '0') + ".";
                if (digitsAfterDot > 0)
                    sigStr += new string('0', digitsAfterDot);
            }
            else
            {
                string before = allDigits.Substring(0, digitsBeforeDot);
                string after = allDigits.Substring(digitsBeforeDot);
                // Pad/truncate 'after' to exactly digitsAfterDot
                if (after.Length < digitsAfterDot) after = after.PadRight(digitsAfterDot, '0');
                else if (after.Length > digitsAfterDot) after = after.Substring(0, digitsAfterDot);
                sigStr = before + "." + after;
            }
        }
        else
        {
            // 0 before dot: "0." + leadingZeros + remaining sig digits
            string significantAfter = allDigits;
            int remainingAfter = digitsAfterDot - leadingZeros;
            if (remainingAfter <= 0)
            {
                sigStr = "0." + new string('0', digitsAfterDot);
            }
            else
            {
                if (significantAfter.Length < remainingAfter)
                    significantAfter = significantAfter.PadRight(remainingAfter, '0');
                else if (significantAfter.Length > remainingAfter)
                    significantAfter = significantAfter.Substring(0, remainingAfter);
                sigStr = "0." + new string('0', leadingZeros) + significantAfter;
            }
        }

        // Trim trailing zeros when dActual was a default (not width-derived)
        if (trimTrailingZeros)
        {
            int dotPos = sigStr.IndexOf('.');
            if (dotPos >= 0)
            {
                string fracPart = sigStr.Substring(dotPos + 1);
                string trimmed = fracPart.TrimEnd('0');
                if (trimmed.Length == 0) trimmed = "0"; // keep at least one zero per CL
                sigStr = sigStr.Substring(0, dotPos + 1) + trimmed;
            }
        }
        // Ensure there's a decimal point (defensive)
        if (!sigStr.Contains('.'))
            sigStr += ".";

        // Build exponent part
        int eVal2 = e ?? 1;
        string expSign = adjustedExp >= 0 ? "+" : "-";
        string expDigitsStr = Math.Abs(adjustedExp).ToString();
        if (e.HasValue && expDigitsStr.Length < eVal2)
            expDigitsStr = expDigitsStr.PadLeft(eVal2, '0');
        // If exponent doesn't fit in e digits and overflowChar specified, overflow
        if (e.HasValue && expDigitsStr.Length > eVal2)
        {
            if (overflowChar.HasValue && w.HasValue)
                return new string(overflowChar.Value, w.Value);
            // Otherwise just print the wider exponent
        }

        string sign = negative ? "-" : (atSign ? "+" : "");
        string full = sign + sigStr + expChar + expSign + expDigitsStr;

        // CLHS 22.3.3.2: the zero before the decimal point is printed "if the total field
        // width will permit it". When it makes the text longer than w, it is left out; with an
        // overflow character the text does not fit instead (SBCL and CLISP agree).
        // (A negative k leaves it out even then, as they do.)
        // A rounding carry (9.99 -> 10.0) is the exception: SBCL and CLISP print the
        // carried digits there, which do not fit, and so overflow.
        bool shortestCarry = false;
        if (carry && overflowChar.HasValue)
        {
            // The G17 digits of 1.0d-7 end in 99999..5 and carry; the number is 1.0e-7.
            ShortestWidthDigits(absVal, isSingle, out string shortestForCarry, out _);
            shortestCarry = shortestForCarry.Length > 0 && shortestForCarry[0] == '9';
        }
        if (w.HasValue && (!overflowChar.HasValue || k < 0 || !shortestCarry) && full.Length > w.Value
            && sigStr.Length > 2 && sigStr.StartsWith("0.", StringComparison.Ordinal))
            full = sign + sigStr.Substring(1) + expChar + expSign + expDigitsStr;

        if (w.HasValue)
        {
            if (full.Length > w.Value && overflowChar.HasValue)
                return new string(overflowChar.Value, w.Value);
            if (full.Length < w.Value)
                full = new string(padChar, w.Value - full.Length) + full;
        }

        return full;
    }


    /// <summary>The top of a FORMAT operation. A ~^ that reaches here had no
    /// ~{...~} or ~<...~> around it to terminate, and CLHS 22.3.9.2 says it then
    /// ends the whole operation with what has been produced so far. The exception
    /// is control flow, not an error: letting it out of FORMAT turned
    /// (format nil "~a~^b" 1) into a PROGRAM-ERROR where it should be "1".</summary>

    /// <summary>A directive needed an argument and none was left. CLHS 22.3 makes
    /// FORMAT an error when the arguments run out; dotcl printed nothing for the
    /// directive and carried on, so a control string with the wrong argument count
    /// produced quietly incomplete output -- worst where it is building the text of
    /// another error.
    ///
    /// This is NOT the case for ~^ or for the iteration directives: running out is
    /// how they decide to stop, and ~#[ counts what is left on purpose.</summary>
    private static void MissingFormatArg(char directive)
        => throw new LispErrorException(new LispProgramError(
            $"FORMAT: no argument left for directive ~{directive}"));

    private static LispErrorException FormatError(string message)
        => new LispErrorException(new LispError(message) { ConditionTypeName = "FORMAT-ERROR" });

    private static void BadFormatDirective(char directive, string problem)
        => throw FormatError($"FORMAT: {problem} with ~{directive}");

    private static void ValidateFormatModifiers(char directive, bool colon, bool at)
    {
        string? problem = null;
        switch (directive)
        {
            case 'F':
            case 'E':
            case 'G':
            case '?':
                if (colon) problem = "the colon modifier is not allowed";
                break;
            case 'I':
                if (at) problem = "the at-sign modifier is not allowed";
                break;
            case '%':
            case '&':
            case '|':
            case '~':
                problem = colon && at ? "the colon and at-sign modifiers are not allowed"
                        : colon ? "the colon modifier is not allowed"
                        : at ? "the at-sign modifier is not allowed" : null;
                break;
            case '*':
            case '[':
            case '\n':
                if (colon && at) problem = "the colon and at-sign modifiers cannot be combined";
                break;
            case '^':
                if (at) problem = "the at-sign modifier is not allowed";
                break;
        }
        if (problem != null) BadFormatDirective(directive, problem);
    }

    /// <summary>~@R prints 1 to 3999 and, with the colon (old Roman numerals), 1 to 4999.
    /// Outside that there is no Roman numeral to print: an error, as in SBCL and ECL,
    /// not the number in decimal.</summary>
    private static void CheckRomanRange(System.Numerics.BigInteger n, bool old)
    {
        if (n < 1 || n > (old ? 4999 : 3999))
            throw new LispErrorException(new LispError(
                $"FORMAT: ~{(old ? ":@" : "@")}R cannot print {n} as a Roman numeral (the range is 1 to {(old ? 4999 : 3999)})"));
    }

    /// <summary>The control argument of ~{~}, ~:{~}, ~@{~} and ~:@{~} is a format control: a string or a function.</summary>
    private static void RequireIterationControl(LispObject control)
    {
        if (control is LispString || control is LispFunction || (control is LispVector v && v.IsCharVector)) return;
        throw new LispErrorException(new LispTypeError(
            "FORMAT: the control argument of ~{~} must be a string or a function", control,
            List(Startup.Sym("OR"), Startup.Sym("STRING"), Startup.Sym("FUNCTION"))));
    }

    private static void RequireFormatInt(object?[] parameters, int index, char directive)
    {
        if (index < parameters.Length && parameters[index] is char)
            throw new LispErrorException(new LispTypeError(
                $"FORMAT: parameter {index + 1} of ~{directive} must be an integer"));
    }

    private static void RequireFormatChar(object?[] parameters, int index, char directive)
    {
        if (index < parameters.Length &&
            (parameters[index] is int || parameters[index] is System.Numerics.BigInteger))
            throw new LispErrorException(new LispTypeError(
                $"FORMAT: parameter {index + 1} of ~{directive} must be a character"));
    }

    private static void ValidateFormatParams(char directive, object?[] parameters)
    {
        int max;
        switch (directive)
        {
            case 'A':
            case 'S':
                max = 4;
                RequireFormatInt(parameters, 0, directive);
                RequireFormatInt(parameters, 1, directive);
                RequireFormatInt(parameters, 2, directive);
                RequireFormatChar(parameters, 3, directive);
                break;
            case 'D':
            case 'B':
            case 'O':
            case 'X':
                max = 4;
                RequireFormatInt(parameters, 0, directive);
                // The pad character only matters when the field is padded, which takes a
                // positive mincol: (format nil "~,8B" 5) never uses its 8 as a character.
                if (parameters.Length > 0 && parameters[0] is int mincolForPad && mincolForPad > 0)
                    RequireFormatChar(parameters, 1, directive);
                RequireFormatChar(parameters, 2, directive);
                RequireFormatInt(parameters, 3, directive);
                break;
            case 'R':
                max = 5;
                RequireFormatInt(parameters, 0, directive);
                // Without a radix the directive prints English or Roman numerals and
                // has no use for the other parameters, so they are not checked.
                if (parameters.Length > 0 && parameters[0] != null)
                {
                    RequireFormatInt(parameters, 1, directive);
                    if (parameters.Length > 1 && parameters[1] is int mincolForPadR && mincolForPadR > 0)
                        RequireFormatChar(parameters, 2, directive);
                    RequireFormatChar(parameters, 3, directive);
                    RequireFormatInt(parameters, 4, directive);
                }
                break;
            case '$':
                max = 4;
                RequireFormatInt(parameters, 0, directive);
                RequireFormatInt(parameters, 1, directive);
                RequireFormatInt(parameters, 2, directive);
                RequireFormatChar(parameters, 3, directive);
                break;
            case 'F':
                max = 5;
                RequireFormatInt(parameters, 0, directive);
                RequireFormatInt(parameters, 1, directive);
                RequireFormatInt(parameters, 2, directive);
                RequireFormatChar(parameters, 3, directive);
                RequireFormatChar(parameters, 4, directive);
                break;
            case 'E':
            case 'G':
                max = 7;
                RequireFormatInt(parameters, 0, directive);
                RequireFormatInt(parameters, 1, directive);
                RequireFormatInt(parameters, 2, directive);
                RequireFormatInt(parameters, 3, directive);
                RequireFormatChar(parameters, 4, directive);
                RequireFormatChar(parameters, 5, directive);
                RequireFormatChar(parameters, 6, directive);
                break;
            case '<':
                max = 4;
                RequireFormatInt(parameters, 0, directive);
                RequireFormatInt(parameters, 1, directive);
                RequireFormatInt(parameters, 2, directive);
                RequireFormatChar(parameters, 3, directive);
                break;
            case 'T':
                max = 2;
                RequireFormatInt(parameters, 0, directive);
                RequireFormatInt(parameters, 1, directive);
                break;
            case '^':
                max = 3;
                break;
            case '%':
            case '&':
            case '~':
            case '|':
            case '[':
            case '{':
            case '*':
            case 'I':
                max = 1;
                RequireFormatInt(parameters, 0, directive);
                break;
            case 'C':
            case 'P':
            case '?':
            case '(':
            case '_':
            case 'W':
            case '\n':
                max = 0;
                break;
            default:
                return;
        }
        if (parameters.Length > max)
            throw FormatError($"FORMAT: too many parameters for ~{directive}");
    }
    private static bool PprintIntegrateFormat(System.Text.StringBuilder sb)
    {
        if (!_pprintActive || !_pprintBuffering || _pprintStream is not System.IO.StringWriter) return false;
        PprintFlushStagedOuter();
        if (sb.Length > 0)
        {
            var flushed = sb.ToString();
            _pprintStream.Write(flushed);
            PprintTrackWrite(flushed);
            sb.Clear();
        }
        return true;
    }

    private static string FormatStringTop(string template, LispObject[] args,
                                          bool streamAtLineStart = true, int initialColumn = 0)
    {
        try
        {
            return FormatString(template, args, streamAtLineStart, initialColumn);
        }
        catch (FormatUpAndOutException ex)
        {
            return ex.PartialOutput;
        }
    }
    private static string FormatString(string template, LispObject[] args, bool? streamAtLineStart = null,
                                       int initialColumn = 0)
    {
        // CLHS 22.3.6.1: ~I, ~_, ~W, ~:T cannot coexist with ~<...~:;...~> in same format string
        ValidateJustifyPrettyPrintConflict(template);
        int argIdx = 0;
        return FormatString(template, args, ref argIdx, streamAtLineStart, initialColumn);
    }

    /// <summary>
    /// Column the destination stream is currently at, for ~T tabulation.
    /// 0 when it cannot be determined (CLHS 22.3.6.1 allows assuming column 0).
    /// </summary>
    private static int StreamInitialColumn(LispObject resolved) => StreamColumn(resolved) ?? 0;

    /// <summary>
    /// The column STREAM is at: the number of characters written since the
    /// last newline, or null when it is not known. A composite stream asks the
    /// stream it writes to; a broadcast stream answers for its first component
    /// that knows (as SBCL). A gray output stream answers via STREAM-LINE-COLUMN
    /// (NIL / no method / non-integer all mean unknown).
    /// </summary>
    internal static int? StreamColumn(LispObject stream)
    {
        for (int depth = 0; depth < 64; depth++)
        {
            switch (stream)
            {
                // A string output stream holds its line: the column is the length
                // of its text after the last newline.
                case LispStringOutputStream sos:
                {
                    var text = ((System.IO.StringWriter)sos.Writer).GetStringBuilder();
                    int col = 0;
                    int k = text.Length - 1;
                    for (; k >= 0 && text[k] != '\n'; k--) col++;
                    return k < 0 ? sos.StartColumn + col : col;
                }
                case LispOutputStream os: return WriterColumn(os.Writer);
                case LispFileStream fs: return fs.OutputWriter is IColumnWriter fcw ? fcw.Column : null;
                case LispBidirectionalStream bidi: return WriterColumn(bidi.Writer);
                case LispTwoWayStream tws: stream = tws.OutputStream; continue;
                case LispEchoStream es: stream = es.OutputStream; continue;
                case LispSynonymStream syn: stream = DynamicBindings.Get(syn.Symbol); continue;
                case LispBroadcastStream bc:
                    if (bc.Streams.Length == 0) return 0;
                    foreach (var c in bc.Streams)
                        if (StreamColumn(c) is int bcol) return bcol;
                    return null;
                case LispInstance gi when IsGrayStream(gi):
                    return GrayLineColumn(gi);
                default: return null;
            }
        }
        return null;
    }

    /// <summary>The column a writer is at, when it knows (see StreamColumn).</summary>
    internal static int? WriterColumn(System.IO.TextWriter? w)
    {
        switch (w)
        {
            case IColumnWriter cw: return cw.Column;
            case System.IO.StringWriter sw:
            {
                var sb = sw.GetStringBuilder();
                int k = sb.Length - 1;
                while (k >= 0 && sb[k] != '\n') k--;
                return sb.Length - k - 1;
            }
            case BroadcastTextWriter bw: return bw.Column;
            case GrayStreamTextWriter gw: return GrayLineColumn(gw.Stream);
            default: return null;
        }
    }

    private static int? GrayLineColumn(LispInstance gi)
    {
        try
        {
            var fn = GrayStreamLookup.GrayOrCl("STREAM-LINE-COLUMN");
            if (fn != null && CallForPrimary(fn, gi) is Fixnum col && col.Value >= 0)
                return (int)col.Value;
        }
        catch (LispErrorException)
        {
            // no applicable method: column unknown
        }
        return null;
    }

    /// <summary>
    /// Format to a stream and return the number of args consumed.
    /// Used by FORMATTER to return the unconsumed arg tail.
    /// </summary>
    public static int FormatToStreamReturningArgCount(string template, LispObject[] args, LispObject dest)
    {
        dest = FormatDestination(dest);
        // Resolve stream and get AtLineStart
        LispObject resolvedStream = dest;
        if (dest is T)
            resolvedStream = DynamicBindings.Get(Startup.Sym("*STANDARD-OUTPUT*"));
        LispObject resolved = resolvedStream;
        resolved = ResolveOutputWrappers(resolved);
        // A Gray stream answers for itself (STREAM-START-LINE-P), so ~& at the
        // start of the control string is a fresh line on it as on any stream.
        // Only asked when the control string can contain ~&.
        bool atLineStart = resolved is LispStream ls2 ? ls2.AtLineStart
            : resolved is LispInstance gsl && IsGrayStream(gsl) ? GrayFormatAtLineStart(gsl, template)
            : true;

        int argIdx = 0;
        string result;
        bool savedToPretty = _fmtToPretty;
        _fmtToPretty = IsStagedPrettyDest(resolved);
        try
        {
            result = FormatString(template, args, ref argIdx, atLineStart,
                                  PendingFormatColumn(resolved));
        }
        catch (FormatUpAndOutException ex)
        {
            // Same as FORMATSTRINGTOP: a ~^ with nothing around it to terminate
            // ends the operation here rather than escaping as an error.
            result = ex.PartialOutput;
        }
        finally { _fmtToPretty = savedToPretty; }

        if (dest is T)
        {
            if (resolvedStream is LispOutputStream os)
            {
                os.Writer.Write(result);
                if (_pprintActive) PprintTrackWrite(result);
            }
            // Gray output stream / other LispStream bound to *standard-output*: route
            // through GetTextWriter like the explicit-stream path so
            // (format t ...) reaches it instead of the console.
            else if (resolvedStream is LispStream
                     || (resolvedStream is LispInstance gi && IsGrayStream(gi)))
            {
                GetTextWriter(resolvedStream).Write(result);
                if (_pprintActive) PprintTrackWrite(result);
            }
            else
                Console.Write(result);
        }
        else if (dest is LispBroadcastStream bs2)
        {
            if (bs2.IsClosed) throw new LispErrorException(MakeStreamError(dest, "WRITE"));
            foreach (var s in bs2.Streams)
                GetTextWriter(s).Write(result);
            if (_pprintActive) PprintTrackWrite(result);
        }
        // A built-in stream, OR a Gray output stream (a CLOS instance, not a
        // LispStream): GetTextWriter trampolines the latter through
        // GrayStreamTextWriter so (format gray-stream ...) works.
        else if (dest is LispStream || (dest is LispInstance gdi && IsGrayStream(gdi)))
        {
            GetTextWriter(dest).Write(result);
            if (_pprintActive) PprintTrackWrite(result);
        }
        else
            throw new LispErrorException(new LispTypeError("FORMAT: invalid destination", dest, FormatDestinationType()));

        // Update AtLineStart
        if (resolved is LispStream ls3 && result.Length > 0)
            ls3.AtLineStart = result[result.Length - 1] == '\n';

        return argIdx;
    }

    /// During a pretty logical block, FORMAT stages output in a per-recursion
    /// StringBuilder and flushes it to _pprintStream at ~_ / ~I / block boundaries.
    /// A nested structural directive (~[ clause, ~{ body, indirect ~{~}) recursively
    /// formats into its OWN StringBuilder, and an inner ~_ there flushes straight to
    /// _pprintStream: jumping ahead of the parent's still-staged content (e.g.
    /// "While parsing X. " staged in the parent, while the clause's "Expected:~@:_"
    /// flushes first -> reordered output). Flushing the parent's staged content right
    /// before recursing preserves source order. No-op outside a
    /// pretty logical block (_pprintActive false), so non-pretty FORMAT is unaffected.
    private static void AppendNewlineInBlock(System.Text.StringBuilder sb)
    {
        // A newline inside a pretty logical block starts the next line with the
        // per-line prefixes of the enclosing blocks, as TERPRI there does
        // (PprintAfterNewline). Indentation is not added: that belongs to
        // conditional newlines (~_), not to a literal one, and SBCL agrees.
        sb.Append('\n');
        if (_pprintActive && _pprintPerLinePrefix != null)
            sb.Append(_pprintPerLinePrefix);
    }

    // Builders of FORMAT calls that are waiting on user code (~/fn/, or the
    // print-object / condition report behind ~A ~S ~W) while they hold staged
    // output of a pretty logical block. When that code's own FORMAT flushes to the
    // pretty stream at ~_, the waiting output was printed before it and has to
    // reach the stream first. Flushed only then, so nothing changes for user code
    // that never writes to the pretty stream (e.g. inside ~<...~> justification).
    [ThreadStatic] private static List<(System.Text.StringBuilder sb, TextWriter stream)>? _pprintStaged;

    private static void PprintPushStaged(System.Text.StringBuilder sb)
    {
        if (!_pprintActive || _pprintStream == null) return;
        (_pprintStaged ??= new()).Add((sb, _pprintStream));
    }

    /// <summary>True when output to STREAM goes into the logical block being
    /// printed: the block's own stream, or the stream a PRINT-OBJECT method or
    /// a report called from inside it was handed.</summary>
    public static bool IsPrettyStream(LispObject stream)
    {
        if (!_pprintActive || _pprintStream == null) return false;
        TextWriter w;
        try { w = GetOutputWriter(stream); }
        catch (LispErrorException) { return false; }
        if (ReferenceEquals(w, _pprintStream)) return true;
        if (w is System.IO.StringWriter sw && _pprintStaged != null)
        {
            var sb = sw.GetStringBuilder();
            foreach (var (staged, _) in _pprintStaged)
                if (ReferenceEquals(staged, sb)) return true;
        }
        return false;
    }

    private static void PprintPopStaged(System.Text.StringBuilder sb)
    {
        var st = _pprintStaged;
        if (st != null && st.Count > 0 && ReferenceEquals(st[st.Count - 1].sb, sb))
            st.RemoveAt(st.Count - 1);
    }

    /// <summary>True when SB is the text of a logical block that is still open: the current one, or
    /// one of the enclosing blocks saved on the stack.</summary>
    private static bool IsOpenBlockBuffer(System.Text.StringBuilder sb)
    {
        if (_pprintStream is System.IO.StringWriter own && ReferenceEquals(own.GetStringBuilder(), sb)) return true;
        if (_pprintStack != null)
            foreach (var e in _pprintStack)
                if (e.stream is System.IO.StringWriter sw && ReferenceEquals(sw.GetStringBuilder(), sb)) return true;
        return false;
    }

    private static void PprintFlushStagedOuter()
    {
        var st = _pprintStaged;
        if (st == null) return;
        for (int k = 0; k < st.Count; k++)
        {
            var (osb, ostream) = st[k];
            if (osb.Length == 0) continue;
            // A buffer that is the text of the block being laid out now is that block's own
            // output, not text waiting for an outer stream.
            if (IsOpenBlockBuffer(osb)) continue;
            var text = osb.ToString();
            ostream.Write(text);
            if (ReferenceEquals(ostream, _pprintStream)) PprintTrackWrite(text);
            osb.Clear();
        }
    }

    /// <summary>True in the outermost body of a FORMAT call and in the body of an iteration it runs,
    /// where the column an object starts at is known.</summary>
    private static bool FmtStartColumnKnownDepth()
        => _fmtCoreDepth == 1 || (_fmtCoreDepth == 2 && _fmtIterOuterSb != null);

    private static string FormatAestheticStaged(LispObject obj, System.Text.StringBuilder sb, bool padded = false)
    {
        // Inside a FORMAT logical block the object is one level deeper per enclosing
        // block, for *PRINT-LEVEL* (as FormatTopStaged does for ~S).
        int logicalDepth = PprintLogicalBlockDepth();
        if (logicalDepth == 0) return FormatAestheticStagedCore(obj, sb, padded);
        int savedConsDepth = _formatConsDepth;
        _formatConsDepth += logicalDepth;
        try { return FormatAestheticStagedCore(obj, sb, padded); }
        finally { _formatConsDepth = savedConsDepth; }
    }

    private static string FormatAestheticStagedCore(LispObject obj, System.Text.StringBuilder sb, bool padded = false)
    {
        if (!_pprintActive || _pprintStream == null)
        {
            // A padded field (~mincolA) is built in a string of its own, which starts at column 0.
            if (!FmtStartColumnKnownDepth() || _pprintActive || padded) return FormatAesthetic(obj);
            int saved = _printStartColumn;
            var savedDest = _printStartDest;
            var savedSb = _printStartFormatSb;
            _printStartColumn = PrintStartColumnPending;
            _printStartDest = null;
            _printStartFormatSb = sb;
            try { return FormatAesthetic(obj); }
            finally { _printStartColumn = saved; _printStartDest = savedDest; _printStartFormatSb = savedSb; }
        }
        PprintPushStaged(sb);
        try { return FormatAesthetic(obj); }
        finally { PprintPopStaged(sb); }
    }

    private static string FormatTopStaged(LispObject obj, bool escape, System.Text.StringBuilder sb, bool padded = false)
    {
        // Inside a FORMAT logical block the object is one level deeper per enclosing
        // block, for *PRINT-LEVEL*.
        int logicalDepth = PprintLogicalBlockDepth();
        if (logicalDepth == 0) return FormatTopStagedCore(obj, escape, sb, padded);
        int savedConsDepth = _formatConsDepth;
        _formatConsDepth += logicalDepth;
        try { return FormatTopStagedCore(obj, escape, sb, padded); }
        finally { _formatConsDepth = savedConsDepth; }
    }

    private static string FormatTopStagedCore(LispObject obj, bool escape, System.Text.StringBuilder sb, bool padded = false)
    {
        if (!_pprintActive || _pprintStream == null)
        {
            if (!FmtStartColumnKnownDepth() || _pprintActive || padded) return FormatTop(obj, escape);
            int saved = _printStartColumn;
            var savedDest = _printStartDest;
            var savedSb = _printStartFormatSb;
            _printStartColumn = PrintStartColumnPending;
            _printStartDest = null;
            _printStartFormatSb = sb;
            try { return FormatTop(obj, escape); }
            finally { _printStartColumn = saved; _printStartDest = savedDest; _printStartFormatSb = savedSb; }
        }
        PprintPushStaged(sb);
        try { return FormatTop(obj, escape); }
        finally { PprintPopStaged(sb); }
    }

    // True while the FORMAT being run writes (possibly through staged buffers)
    // into the stream of the innermost FORMAT logical block: its body, the
    // directives nested in it, and user code FORMAT to a stream whose buffer is
    // staged for that block. ~T then counts the column from what that block has
    // printed, not from this FORMAT's own buffer alone.
    [ThreadStatic] private static bool _fmtToPretty;
    // The stream object the running FORMAT writes to (null for T and NIL): ~_ and ~I do nothing on a
    // two-way, echo or broadcast stream that is not itself a pretty stream.
    [ThreadStatic] private static LispObject? _fmtDestObj;
    // Column at which the content of a FORMAT logical block's writer starts.
    [ThreadStatic] private static Dictionary<TextWriter, int>? _fmtBlockStartCol;

    /// <summary>Is DEST a stream whose buffer is staged for the current pretty stream
    /// (the stream handed to ~/fn/ or to a print-object method inside a block)?</summary>
    private static bool IsStagedPrettyDest(LispObject dest)
    {
        if (!_pprintActive || _pprintStream == null) return false;
        var st = _pprintStaged;
        if (st == null || st.Count == 0) return false;
        if (dest is not LispOutputStream los || los.Writer is not System.IO.StringWriter sw) return false;
        var b = sw.GetStringBuilder();
        for (int k = 0; k < st.Count; k++)
            if (ReferenceEquals(st[k].sb, b) && ReferenceEquals(st[k].stream, _pprintStream)) return true;
        return false;
    }

    /// <summary>Count the characters after the last newline of B into COUNT;
    /// true when B has a newline (COUNT is then the column).</summary>
    private static bool TailAfterNewline(System.Text.StringBuilder b, ref int count)
    {
        for (int k = b.Length - 1; k >= 0; k--)
        {
            if (b[k] == '\n') return true;
            count++;
        }
        return false;
    }

    /// <summary>The column after the text in SB, inside a FORMAT logical
    /// block: what the block's writer holds, then the staged buffers bound for it,
    /// then SB. False when not inside such a block.</summary>
    private static bool TryPrettyColumn(System.Text.StringBuilder sb, out int col)
    {
        col = 0;
        if (!_fmtToPretty || !_pprintActive || _pprintStream is not System.IO.StringWriter bw) return false;
        if (_fmtBlockStartCol == null || !_fmtBlockStartCol.TryGetValue(bw, out int baseCol)) return false;
        int count = 0;
        if (TailAfterNewline(sb, ref count)) { col = count; return true; }
        var st = _pprintStaged;
        if (st != null)
        {
            for (int k = st.Count - 1; k >= 0; k--)
            {
                if (!ReferenceEquals(st[k].stream, bw)) continue;
                if (TailAfterNewline(st[k].sb, ref count)) { col = count; return true; }
            }
        }
        if (TailAfterNewline(bw.GetStringBuilder(), ref count)) { col = count; return true; }
        col = baseCol + count;
        return true;
    }

    [ThreadStatic] private static System.Collections.Generic.List<object?>? t_formatParams;
    /// <summary>The list one directive's prefix parameters are collected in. They are copied into
    /// the resolved-parameter array before the directive does anything that could format again, so
    /// one list per thread serves every directive (a fresh list and its array were 88 bytes each).</summary>
    private static System.Collections.Generic.List<object?> FormatParamList()
    {
        var l = t_formatParams ??= new System.Collections.Generic.List<object?>(8);
        l.Clear();
        return l;
    }

    private static readonly object[] s_formatIntBoxes = MakeFormatIntBoxes();
    private static object[] MakeFormatIntBoxes()
    {
        var boxes = new object[256];
        for (int k = 0; k < boxes.Length; k++) boxes[k] = k;
        return boxes;
    }
    /// <summary>A prefix parameter as the boxed int the directives read it as; small values (every
    /// width and count a real format string has) share one box instead of allocating one each.</summary>
    private static object BoxFormatInt(int v) => (uint)v < 256u ? s_formatIntBoxes[v] : v;

    /// <summary>Pretty printer state set aside while a ~mincol<...~> segment is
    /// formatted. The segment is built as a string of its own (as in SBCL, a plain
    /// string stream), so a ~_ reached from it must not write to the enclosing
    /// logical block, nor flush the block's staged output.</summary>
    private sealed class PprintSuspendedState
    {
        public int Column, BlockColumn, Indent, ColAtFillCheck, BufferNestLevel, BufferStart;
        public bool Active, PendingFill, Buffering, ToPretty;
        public TextWriter? Stream;
        public string? PerLinePrefix;
        public List<(int pos, string kind, int blockCol, int indent, string? plp, int suffixLen)>? Deferred;
        public List<(System.Text.StringBuilder sb, TextWriter stream)>? Staged;
    }

    private static PprintSuspendedState? PprintSuspend()
    {
        if (!_pprintActive) return null;
        var s = new PprintSuspendedState
        {
            Column = _pprintColumn, BlockColumn = _pprintBlockColumn, Indent = _pprintIndent,
            ColAtFillCheck = _pprintColumnAtLastFillCheck, BufferNestLevel = _pprintBufferNestLevel,
            BufferStart = _pprintBufferStart, Active = _pprintActive, PendingFill = _pprintPendingFillBreak,
            Buffering = _pprintBuffering, ToPretty = _fmtToPretty, Stream = _pprintStream,
            PerLinePrefix = _pprintPerLinePrefix, Deferred = _pprintDeferredNewlines, Staged = _pprintStaged,
        };
        _pprintColumn = 0; _pprintBlockColumn = 0; _pprintIndent = 0; _pprintColumnAtLastFillCheck = 0;
        _pprintBufferNestLevel = 0; _pprintBufferStart = 0; _pprintActive = false; _pprintPendingFillBreak = false;
        _pprintBuffering = false; _fmtToPretty = false; _pprintStream = null; _pprintPerLinePrefix = null;
        _pprintDeferredNewlines = null; _pprintStaged = null;
        return s;
    }

    private static void PprintResume(PprintSuspendedState? s)
    {
        if (s == null) return;
        _pprintColumn = s.Column; _pprintBlockColumn = s.BlockColumn; _pprintIndent = s.Indent;
        _pprintColumnAtLastFillCheck = s.ColAtFillCheck; _pprintBufferNestLevel = s.BufferNestLevel;
        _pprintBufferStart = s.BufferStart; _pprintActive = s.Active; _pprintPendingFillBreak = s.PendingFill;
        _pprintBuffering = s.Buffering; _fmtToPretty = s.ToPretty; _pprintStream = s.Stream;
        _pprintPerLinePrefix = s.PerLinePrefix; _pprintDeferredNewlines = s.Deferred; _pprintStaged = s.Staged;
    }

    private static void PprintStageFlush(System.Text.StringBuilder sb)
    {
        if (_pprintActive && _pprintStream != null) PprintFlushStagedOuter();
        if (_pprintActive && _pprintStream != null && sb.Length > 0)
        {
            var flushed = sb.ToString();
            _pprintStream.Write(flushed);
            PprintTrackWrite(flushed);
            sb.Clear();
        }
    }

    // One StringBuilder per thread, reused. FORMAT allocated a fresh builder (and
    // its first chunk) on every call -- about half of what (format nil "...")
    // cost -- while the builder is dead the moment ToString() runs. Re-entrancy
    // is real here (a directive can call back into Lisp, ~{...~} recurses), so
    // the pooled one is handed out at most once per thread at a time and any
    // nested use allocates as before.
    [ThreadStatic] private static System.Text.StringBuilder? _fmtBuilder;
    // The largest width, column or repeat count FORMAT builds output for. Only the parameters that size
    // output are checked: ~2,,,,1000000000000000000R (a comma interval) and ~10000000000000000[..~] (a
    // selector) are ordinary uses of an enormous number.
    private const int MaxFormatParameter = 1 << 26;

    private static void CheckFormatSizeParams(char directive, object?[] p)
    {
        int first, last;
        switch (directive)
        {
            case 'A': case 'a': case 'S': case 's': case '<': first = 0; last = 2; break;
            case 'D': case 'd': case 'B': case 'b': case 'O': case 'o': case 'X': case 'x': first = 0; last = 0; break;
            case 'R': case 'r': first = 1; last = 1; break;
            case 'F': case 'f': case 'E': case 'e': case 'G': case 'g': case '$': first = 0; last = 3; break;
            case 'T': case 't': first = 0; last = 1; break;
            case '%': case '&': case '|': case '~': first = 0; last = 0; break;
            default: return;
        }
        for (int i = first; i <= last && i < p.Length; i++)
            if (p[i] is int v && v > MaxFormatParameter)
                throw new LispErrorException(new LispStorageCondition("FORMAT: a directive parameter is too large for the output it asks for"));
    }

    [ThreadStatic] private static bool _fmtBuilderInUse;

    private static string FormatString(string template, LispObject[] args, ref int argIdx, bool? streamAtLineStart = null,
                                       int initialColumn = 0)
    {
        System.Text.StringBuilder sb;
        bool pooled = false;
        if (!_fmtBuilderInUse)
        {
            sb = _fmtBuilder ??= new System.Text.StringBuilder(128);
            sb.Clear();
            _fmtBuilderInUse = true;
            pooled = true;
        }
        else
        {
            sb = new System.Text.StringBuilder();
        }
        try
        {
            return FormatStringCore(template, args, ref argIdx, sb, streamAtLineStart, initialColumn);
        }
        catch (Exception ex) when (ex is OverflowException or OutOfMemoryException)
        {
            // A width, column count or repeat count so large that the text it asks for cannot be sized
            // or built (the CLR reports that as an overflow or as out of memory, depending on the platform).
            throw new LispErrorException(new LispStorageCondition("FORMAT: a directive parameter is too large for the output it asks for"));
        }
        finally
        {
            if (pooled) _fmtBuilderInUse = false;
        }
    }

    // How deep FormatStringCore is nested within the current FORMAT call, and the
    // column the outermost one's text starts at: what a ~S / ~A of an object with
    // a PRINT-OBJECT method is told as its start column. A nested body (~{, ~?,
    // a logical block) builds text of its own, so only the outermost one answers.
    [ThreadStatic] private static int _fmtCoreDepth;
    [ThreadStatic] private static int _fmtCoreInitialColumn;
    // The stream whose column a pending (-2) initial column is.
    [ThreadStatic] private static LispObject? _fmtCoreColumnDest;
    [ThreadStatic] private static LispObject? _fmtPendingColumnDest;

    private static int PendingFormatColumn(LispObject resolved)
    {
        _fmtPendingColumnDest = resolved;
        return PrintStartColumnPending;
    }

    private static int FmtCoreInitialColumn()
    {
        if (_fmtCoreInitialColumn == PrintStartColumnPending)
            _fmtCoreInitialColumn = _fmtCoreColumnDest == null ? 0 : StreamInitialColumn(_fmtCoreColumnDest);
        return _fmtCoreInitialColumn;
    }

    // The text built so far by the FORMAT body being run, and whether the stream was at the
    // start of a line before it: what ~& in a nested body (~{, ~[, ~(, ~?) takes as its own start.
    [ThreadStatic] private static System.Text.StringBuilder? _fmtOuterSb;
    [ThreadStatic] private static bool _fmtOuterStreamAtStart;

    private static string FormatStringCore(string template, LispObject[] args, ref int argIdx,
                                           System.Text.StringBuilder sb, bool? streamAtLineStartArg = null,
                                           int initialColumn = 0)
    {
        var savedOuterSb = _fmtOuterSb;
        bool savedOuterStart = _fmtOuterStreamAtStart;
        bool streamAtLineStart = streamAtLineStartArg
            ?? (savedOuterSb == null || (savedOuterSb.Length > 0
                    ? savedOuterSb[savedOuterSb.Length - 1] == '\n'
                    : savedOuterStart));
        _fmtOuterSb = sb;
        _fmtOuterStreamAtStart = streamAtLineStart;
        int savedDepth = _fmtCoreDepth, savedInitCol = _fmtCoreInitialColumn;
        var savedColumnDest = _fmtCoreColumnDest;
        int savedBodyBase = _fmtBodyBase;
        _fmtBodyBase = initialColumn != 0 ? initialColumn : _fmtNextBodyBase;
        _fmtNextBodyBase = 0;
        _fmtCoreDepth = savedDepth + 1;
        _fmtCoreInitialColumn = initialColumn;
        _fmtCoreColumnDest = initialColumn == PrintStartColumnPending ? _fmtPendingColumnDest : null;
        _fmtPendingColumnDest = null;
        try { return FormatStringCoreBody(template, args, ref argIdx, sb, streamAtLineStart); }
        finally { _fmtCoreDepth = savedDepth; _fmtCoreInitialColumn = savedInitCol; _fmtCoreColumnDest = savedColumnDest; _fmtBodyBase = savedBodyBase; _fmtOuterSb = savedOuterSb; _fmtOuterStreamAtStart = savedOuterStart; }
    }

    // The column at which the text being built in a FORMAT body starts. An iteration
    // (~{ ~}) builds the text of each pass in a buffer of its own, so without this a
    // ~<...~:;...~> in the body would take the start of the pass for column 0.
    [ThreadStatic] private static int _fmtBodyBase;
    // Set by the caller of FormatString for the one body it is about to format.
    [ThreadStatic] private static int _fmtNextBodyBase;

    /// <summary>How many times FORMAT has looked for the column its output so far ends at. A
    /// counter for the tests: an iteration body that never reads the column must not ask.</summary>
    public static long FormatColumnScans;

    /// <summary>The column the end of SB is at: the characters since its last newline,
    /// or, when it has none, its length after the column its text started at.</summary>
    private static int ColumnAfter(System.Text.StringBuilder sb)
    {
        FormatColumnScans++;
        for (int ci = sb.Length - 1; ci >= 0; ci--)
            if (sb[ci] == '\n') return sb.Length - 1 - ci;
        int b = _fmtBodyBase;
        if (b == PrintStartColumnPending) b = FmtCoreInitialColumn();
        return sb.Length + b;
    }

    /// <summary>How many times an iteration copied the arguments left for one pass. A counter for the
    /// tests: a body with no ~* runs on the whole array and never copies.</summary>
    public static long FormatIterationCopies;

    private static LispObject[] CopyRestForPass(LispObject[] args, int from)
    {
        FormatIterationCopies++;
        return args.SubArray(from);
    }

    /// <summary>One pass of an iteration body, told the column the text so far in SB is at.</summary>
    // ~^ directly in the body of a ~{ ~} / ~@{ ~} iteration ends the pass by returning
    // from the body's own formatting frame rather than by throwing: a .NET exception costs
    // several microseconds, and (format nil "~{~a~^, ~}" list) escapes once per call.
    // _fmtEscapeReturnDepth is the FormatStringCore depth of the frame that may return;
    // a ~^ in anything nested deeper (a ~[ clause, a ~( ) still throws.
    [ThreadStatic] private static int _fmtEscapeReturnDepth;
    [ThreadStatic] private static bool _fmtEscapeFired;

    private static string FormatIterationBodyRet(System.Text.StringBuilder sb, string body, LispObject[] args,
                                                 ref int argIdx, out bool escaped)
    {
        int savedReturnDepth = _fmtEscapeReturnDepth;
        _fmtEscapeReturnDepth = _fmtCoreDepth + 1;
        _fmtEscapeFired = false;
        try
        {
            var text = FormatIterationBody(sb, body, args, ref argIdx);
            escaped = _fmtEscapeFired;
            return text;
        }
        finally
        {
            _fmtEscapeReturnDepth = savedReturnDepth;
            _fmtEscapeFired = false;
        }
    }

    private static string FormatIterationBody(System.Text.StringBuilder sb, string body, LispObject[] args, ref int argIdx)
    {
        // The column is only read by a ~<...~:;...~> in the body (or in a format string the body
        // runs: ~? and ~/ /). Finding it scans SB back to its last newline, so doing it for every
        // pass of every iteration made a long ~{ ~} quadratic in the length of its output.
        _fmtNextBodyBase = body.IndexOf('<') >= 0 || body.IndexOf('?') >= 0 || body.IndexOf('/') >= 0
            ? ColumnAfter(sb)
            : 0;
        // An object a pass prints with ~A / ~S starts at the column the iteration's text has reached;
        // that is worked out when an object is printed, not for every pass.
        var savedSb = _fmtIterOuterSb;
        int savedBase = _fmtIterOuterBase, savedInit = _fmtIterOuterInit;
        var savedDest = _fmtIterOuterDest;
        _fmtIterOuterSb = sb;
        _fmtIterOuterBase = _fmtBodyBase;
        _fmtIterOuterInit = _fmtCoreInitialColumn;
        _fmtIterOuterDest = _fmtCoreColumnDest;
        try { return FormatString(body, args, ref argIdx); }
        finally { _fmtIterOuterSb = savedSb; _fmtIterOuterBase = savedBase; _fmtIterOuterInit = savedInit; _fmtIterOuterDest = savedDest; }
    }

    [ThreadStatic] private static System.Text.StringBuilder? _fmtIterOuterSb;
    [ThreadStatic] private static int _fmtIterOuterBase, _fmtIterOuterInit;
    [ThreadStatic] private static LispObject? _fmtIterOuterDest;

    /// <summary>The column the text of the FORMAT body that runs an iteration has reached.</summary>
    private static int IterationOuterColumn()
    {
        var sb = _fmtIterOuterSb!;
        for (int ci = sb.Length - 1; ci >= 0; ci--)
            if (sb[ci] == '\n') return sb.Length - 1 - ci;
        int b = _fmtIterOuterBase;
        if (b == PrintStartColumnPending)
        {
            int init = _fmtIterOuterInit;
            if (init == PrintStartColumnPending) init = _fmtIterOuterDest == null ? 0 : StreamInitialColumn(_fmtIterOuterDest);
            b = init;
        }
        return sb.Length + b;
    }

    /// <summary>The start column to tell a top-level object printed next into SB,
    /// or -1 when unknown.</summary>
    private static int FormatObjectStartColumn(System.Text.StringBuilder sb)
    {
        if (_pprintActive) return -1;
        int count = 0;
        if (_fmtCoreDepth == 1)
        {
            if (TailAfterNewline(sb, ref count)) return count;
            return FmtCoreInitialColumn() + count;
        }
        // The body of an iteration (~{ ~}) run from the outermost body: its text goes after what the
        // outer body has written.
        if (_fmtCoreDepth == 2 && _fmtIterOuterSb != null)
        {
            if (TailAfterNewline(sb, ref count)) return count;
            return IterationOuterColumn() + count;
        }
        return -1;
    }

    private static string FormatStringCoreBody(string template, LispObject[] args, ref int argIdx,
                                           System.Text.StringBuilder sb, bool streamAtLineStart)
    {
        int i = 0;
        while (i < template.Length)
        {
            if (template[i] == '~' && i + 1 >= template.Length)
                throw new LispErrorException(new LispProgramError(
                    "FORMAT: string ended before directive was found"));
            if (template[i] == '~' && i + 1 < template.Length)
            {
                i++;
                // Parse prefix parameters: comma-separated list of number, 'char, v/V, or #
                // Most directives carry no prefix parameters at all (~A, ~S, ~D, ~%),
                // so the list is not built until one turns up: an empty List plus the
                // resolved-parameter array below were 56 bytes per directive.
                System.Collections.Generic.List<object?>? prefixParams = null; // int, char, "V", or null
                bool colonMod = false;
                bool atMod = false;

                // Parse prefix parameters
                bool firstParam = true;
                while (i < template.Length)
                {
                    if (!firstParam && template[i] == ',')
                    {
                        i++; // skip comma
                    }
                    else if (!firstParam)
                    {
                        break; // no comma, end of params
                    }
                    firstParam = false;

                    if (i < template.Length && (template[i] == 'v' || template[i] == 'V'))
                    {
                        (prefixParams ??= FormatParamList()).Add("V"); // marker: use next format arg
                        i++;
                    }
                    else if (i < template.Length && template[i] == '#')
                    {
                        (prefixParams ??= FormatParamList()).Add("#"); // marker: remaining arg count (resolved after V params)
                        i++;
                    }
                    else if (i < template.Length && template[i] == '\'' && i + 1 < template.Length)
                    {
                        (prefixParams ??= FormatParamList()).Add(template[i + 1]); // character param
                        i += 2;
                    }
                    else if (i < template.Length && (char.IsDigit(template[i]) || ((template[i] == '-' || template[i] == '+') && i + 1 < template.Length && char.IsDigit(template[i + 1]))))
                    {
                        int numStart = i;
                        if (template[i] == '-' || template[i] == '+') i++;
                        // ASCII digits are accumulated in place (a prefix parameter is almost always
                        // 1-3 of them, and a substring for each was an allocation per directive);
                        // anything longer than a long or non-ASCII goes the way it always went.
                        long acc = 0; bool simple = true; int nd = 0;
                        while (i < template.Length && char.IsDigit(template[i]))
                        {
                            char dc = template[i];
                            if (dc < '0' || dc > '9' || ++nd > 17) simple = false;
                            else acc = acc * 10 + (dc - '0');
                            i++;
                        }
                        if (simple)
                            (prefixParams ??= FormatParamList()).Add(
                                BoxFormatInt((int)Compat.Clamp(template[numStart] == '-' ? -acc : acc, int.MinValue, int.MaxValue)));
                        else if (long.TryParse(template[numStart..i], System.Globalization.NumberStyles.Integer, System.Globalization.CultureInfo.InvariantCulture, out long lv))
                            (prefixParams ??= FormatParamList()).Add((int)Compat.Clamp(lv, int.MinValue, int.MaxValue));
                        else
                            (prefixParams ??= FormatParamList()).Add(template[numStart] == '-' ? int.MinValue : int.MaxValue);
                    }
                    else if (i < template.Length && template[i] == ',')
                    {
                        // empty parameter (just comma): add null placeholder
                        (prefixParams ??= FormatParamList()).Add(null);
                    }
                    else
                    {
                        // No parameter found: if this was the first position, no params at all
                        if (prefixParams == null || prefixParams.Count == 0)
                            break;
                        // Otherwise this was after a comma with no value: empty param
                        (prefixParams ??= FormatParamList()).Add(null);
                        break;
                    }
                }

                // Resolve prefix params: V consumes an arg, # is remaining-arg-count (after V resolution)
                int pcount = prefixParams?.Count ?? 0;
                var resolvedParams = pcount == 0
                    ? System.Array.Empty<object?>()
                    : new object?[pcount];
                // The argument a V parameter took, as is: ~/function/ hands every
                // parameter to its function, whatever its type.
                // (allocated at the first V parameter: most parameters are plain numbers)
                var rawVParams = System.Array.Empty<LispObject?>();
                LispObject? badVArg = null; // a V argument that is neither an integer, a character nor NIL
                // First pass: resolve V params (which consume args)
                for (int pi = 0; pi < pcount; pi++)
                {
                    var p = prefixParams![pi];
                    if (p is string s && s == "V")
                    {
                        if (argIdx < args.Length)
                        {
                            var a = args[argIdx++];
                            if (rawVParams.Length == 0) rawVParams = new LispObject?[pcount];
                            rawVParams[pi] = a;
                            if (a is Fixnum fv) resolvedParams[pi] = (int)Compat.Clamp(fv.Value, int.MinValue, int.MaxValue);
                            else if (a is Bignum) resolvedParams[pi] = a; // keep Bignum for ~^ comparison
                            else if (a is LispChar cv) resolvedParams[pi] = cv.Value;
                            else if (a is Nil) resolvedParams[pi] = null;
                            else if (a is Number) resolvedParams[pi] = null; // a float or ratio: SBCL takes it too (it is not used)
                            else { resolvedParams[pi] = null; badVArg ??= a; }
                        }
                    }
                    else if (p is string sh && sh == "#")
                    {
                        resolvedParams[pi] = args.Length - argIdx; // remaining args after V resolution
                    }
                    else
                    {
                        resolvedParams[pi] = p;
                    }
                }

                int? GetIntParam(int idx, int? defaultVal = null)
                {
                    if (idx >= resolvedParams.Length) return defaultVal;
                    if (resolvedParams[idx] is int iv) return iv;
                    return defaultVal;
                }
                char GetCharParam(int idx, char defaultVal)
                {
                    if (idx >= resolvedParams.Length) return defaultVal;
                    if (resolvedParams[idx] is char cv) return cv;
                    return defaultVal;
                }

                int? prefixParam = GetIntParam(0);

                // Parse modifiers : and @
                bool repeatedMod = false;
                while (i < template.Length && (template[i] == ':' || template[i] == '@'))
                {
                    if (template[i] == ':') { repeatedMod |= colonMod; colonMod = true; }
                    if (template[i] == '@') { repeatedMod |= atMod; atMod = true; }
                    i++;
                }

                if (i >= template.Length)
                    throw new LispErrorException(new LispProgramError(
                        "FORMAT: string ended before directive was found"));
                char directive = CharCase.AsciiUpper(template[i]);
                i++;
                if (repeatedMod) BadFormatDirective(directive, "a modifier is repeated");
                ValidateFormatModifiers(directive, colonMod, atMod);
                // A non-integer argument to a radix directive is printed as ~A before any parameter is used.
                bool radixArgNonInteger = (directive == 'D' || directive == 'B' || directive == 'O' || directive == 'X')
                    && argIdx < args.Length && args[argIdx] is not Fixnum && args[argIdx] is not Bignum;
                // ~/function/ hands its parameters to the function as they are; for every other directive
                // a V parameter is an integer or a character (or NIL for the default).
                if (badVArg != null && directive != '/' && !radixArgNonInteger)
                    throw new LispErrorException(new LispTypeError(
                        $"FORMAT: the argument of a V parameter of ~{directive} must be an integer or a character",
                        badVArg, List(Startup.Sym("OR"), Startup.Sym("INTEGER"), Startup.Sym("CHARACTER"))));
                ValidateFormatParams(directive, resolvedParams);
                CheckFormatSizeParams(directive, resolvedParams);

                switch (directive)
                {
                    case 'A': // aesthetic (princ-like)
                        if (argIdx >= args.Length) MissingFormatArg(directive);
                        else if (!colonMod && !atMod && resolvedParams.Length == 0
                                 && TryAppendPlainPrintText(args[argIdx], false, sb))
                        {
                            argIdx++;
                        }
                        else if (!colonMod && !atMod && resolvedParams.Length == 0
                                 && TryPlainPrincText(args[argIdx], out var plainA))
                        {
                            sb.Append(plainA);
                            argIdx++;
                        }
                        else
                        {
                            // FormatTop, not FormatObject: ~A and ~S print an arbitrary
                            // object, so they are exactly where *print-circle* has to be
                            // established. Going straight to FormatObject skipped the scan
                            // pass, so a shared or circular argument printed untangled;
                            // for a graph that loops, forever. FormatTop costs nothing when
                            // *print-circle* is nil or a scan is already in progress.
                            bool integrateA = resolvedParams.Length == 0 && PprintIntegrateFormat(sb);
                            bool savedIntA = _pprintIntegrate;
                            if (integrateA) _pprintIntegrate = true;
                            string s;
                            try
                            {
                                s = (colonMod && args[argIdx] is Nil)
                                    ? "()"
                                    : FormatAestheticStaged(args[argIdx], sb, resolvedParams.Length != 0);
                            }
                            finally { _pprintIntegrate = savedIntA; }
                            // ~mincol,colinc,minpad,padcharA
                            int aMincol = GetIntParam(0, 0)!.Value;
                            int aColinc = GetIntParam(1, 1)!.Value;
                            int aMinpad = GetIntParam(2, 0)!.Value;
                            char aPadchar = GetCharParam(3, ' ');
                            if (aColinc < 1) aColinc = 1;
                            // Add minpad padding first
                            int padNeeded = aMinpad;
                            // Then pad to mincol in increments of colinc
                            int totalLen = s.Length + padNeeded;
                            if (totalLen < aMincol)
                            {
                                int extra = aMincol - totalLen;
                                int colRound = (extra + aColinc - 1) / aColinc * aColinc;
                                padNeeded += colRound;
                            }
                            // @ means pad on left, the default pads on right; appended in place, with no
                            // padding string and no concatenation of the two
                            if (padNeeded > 0 && atMod) sb.Append(aPadchar, padNeeded);
                            sb.Append(s);
                            if (padNeeded > 0 && !atMod) sb.Append(aPadchar, padNeeded);
                            argIdx++;
                        }
                        break;
                    case 'S': // standard (prin1-like)
                        if (argIdx >= args.Length) MissingFormatArg(directive);
                        else
                        {
                            bool integrateS = resolvedParams.Length == 0 && PprintIntegrateFormat(sb);
                            bool savedIntS = _pprintIntegrate;
                            if (integrateS) _pprintIntegrate = true;
                            string s;
                            try
                            {
                                s = (colonMod && args[argIdx] is Nil)
                                    ? "()"
                                    : FormatTopStaged(args[argIdx], true, sb, resolvedParams.Length != 0);
                            }
                            finally { _pprintIntegrate = savedIntS; }
                            // ~mincol,colinc,minpad,padcharS
                            int sMincol = GetIntParam(0, 0)!.Value;
                            int sColinc = GetIntParam(1, 1)!.Value;
                            int sMinpad = GetIntParam(2, 0)!.Value;
                            char sPadchar = GetCharParam(3, ' ');
                            if (sColinc < 1) sColinc = 1;
                            int sPadNeeded = sMinpad;
                            int sTotalLen = s.Length + sPadNeeded;
                            if (sTotalLen < sMincol)
                            {
                                int extra = sMincol - sTotalLen;
                                int colRound = (extra + sColinc - 1) / sColinc * sColinc;
                                sPadNeeded += colRound;
                            }
                            if (sPadNeeded > 0 && atMod) sb.Append(sPadchar, sPadNeeded);
                            sb.Append(s);
                            if (sPadNeeded > 0 && !atMod) sb.Append(sPadchar, sPadNeeded);
                            argIdx++;
                        }
                        break;
                    case 'D': // decimal
                    case 'B': // binary
                    case 'O': // octal
                    case 'X': // hex
                        if (argIdx >= args.Length) MissingFormatArg(directive);
                        else
                        {
                            var arg = args[argIdx];
                            // Per CLHS 22.3.2.2: if arg is not an integer, print as ~A
                            // with *print-base* bound to the appropriate radix
                            if (arg is not Fixnum && arg is not Bignum)
                            {
                                int nonIntRadix = directive == 'D' ? 10 : directive == 'B' ? 2 : directive == 'O' ? 8 : 16;
                                var baseSym = PrintSyms.Base;
                                DynamicBindings.Push(baseSym, Fixnum.Make(nonIntRadix));
                                // A non-integer is printed as ~A in this base without the radix prefix.
                                var radixSym = PrintSyms.Radix;
                                DynamicBindings.Push(radixSym, Nil.Instance);
                                try
                                {
                                    // As ~A does: FormatTop establishes *print-circle* for the argument,
                                    // and the staged form keeps the column for pretty printing.
                                    sb.Append(FormatAestheticStaged(arg, sb));
                                }
                                finally
                                {
                                    DynamicBindings.Pop(radixSym);
                                    DynamicBindings.Pop(baseSym);
                                }
                                argIdx++;
                                break;
                            }
                            if (directive == 'D' && !colonMod && !atMod && resolvedParams.Length == 0
                                && arg is Fixnum plainD)
                            {
                                sb.Append(plainD.Value);
                                argIdx++;
                                break;
                            }

                            // ~mincol,padchar,commachar,comma-intervalD
                            int radixMincol = GetIntParam(0, 0)!.Value;
                            char radixPadchar = GetCharParam(1, ' ');
                            char radixCommachar = GetCharParam(2, ',');
                            int radixCommaInterval = GetIntParam(3, 3)!.Value;
                            if (radixCommaInterval < 1) radixCommaInterval = 3;

                            long numVal = 0;
                            bool isNum = false;
                            if (arg is Fixnum fn) { numVal = fn.Value; isNum = true; }
                            else if (arg is Bignum bi) { /* ToString handles it */ }

                            string numStr;
                            if (directive == 'D')
                            {
                                numStr = arg.ToString();
                                // For BigInteger, ToString already gives decimal
                                isNum = true; // all number types give valid ToString
                            }
                            else
                            {
                                int radix = directive == 'B' ? 2 : directive == 'O' ? 8 : 16;
                                if (arg is Fixnum fnx)
                                {
                                    long val = fnx.Value;
                                    if (val < 0)
                                        numStr = "-" + Convert.ToString(-val, radix);
                                    else
                                        numStr = Convert.ToString(val, radix);
                                    if (directive == 'X') numStr = numStr.ToUpperInvariant();
                                    isNum = true;
                                }
                                else if (arg is Bignum bix)
                                {
                                    // BigInteger radix conversion
                                    var bv = bix.Value;
                                    bool neg = bv < 0;
                                    if (neg) bv = -bv;
                                    if (bv == 0)
                                    {
                                        numStr = "0";
                                    }
                                    else
                                    {
                                        var digits = new System.Collections.Generic.List<char>();
                                        var bigRadix = new System.Numerics.BigInteger(radix);
                                        while (bv > 0)
                                        {
                                            var rem = (int)(bv % bigRadix);
                                            digits.Add("0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ"[rem]);
                                            bv /= bigRadix;
                                        }
                                        digits.Reverse();
                                        numStr = new string(digits.ToArray());
                                    }
                                    if (neg) numStr = "-" + numStr;
                                    isNum = true;
                                }
                                else
                                {
                                    // Should not reach here: non-integers handled above
                                    numStr = FormatObject(arg, false);
                                    isNum = false;
                                }
                            }

                            // : modifier: insert commachar between groups of comma-interval digits
                            if (colonMod && isNum)
                            {
                                bool neg = numStr.StartsWith("-", System.StringComparison.Ordinal);
                                string digits = neg ? numStr.Substring(1) : numStr;
                                if (digits.Length > radixCommaInterval)
                                {
                                    var commaResult = new System.Text.StringBuilder();
                                    int pos = 0;
                                    int firstGroup = digits.Length % radixCommaInterval;
                                    if (firstGroup == 0) firstGroup = radixCommaInterval;
                                    commaResult.Append(digits, 0, firstGroup);
                                    pos = firstGroup;
                                    while (pos < digits.Length)
                                    {
                                        commaResult.Append(radixCommachar);
                                        commaResult.Append(digits, pos, radixCommaInterval);
                                        pos += radixCommaInterval;
                                    }
                                    numStr = (neg ? "-" : "") + commaResult.ToString();
                                }
                            }

                            // @ modifier: prepend + for non-negative
                            if (atMod && isNum && !numStr.StartsWith("-", System.StringComparison.Ordinal))
                            {
                                numStr = "+" + numStr;
                            }

                            // mincol: pad with padchar on the left
                            if (radixMincol > numStr.Length)
                                sb.Append(radixPadchar, radixMincol - numStr.Length);

                            sb.Append(numStr);
                            argIdx++;
                        }
                        break;
                    case 'R': // radix
                        if (argIdx >= args.Length) MissingFormatArg(directive);
                        else
                        {
                            var rArg = args[argIdx];
                            // Per CLHS: if arg is not an integer, print as ~A
                            if (rArg is Ratio rRatio && prefixParam.HasValue)
                            {
                                // ~nR prints a ratio in radix n (SBCL: (format nil "~2R" 1/3) is "1/11").
                                int rrRadix = prefixParam.Value;
                                string rrStr = BigIntToRadixString(rRatio.Numerator, rrRadix) + "/"
                                             + BigIntToRadixString(rRatio.Denominator, rrRadix);
                                int rrMincol = GetIntParam(1, 0)!.Value;
                                char rrPad = GetCharParam(2, ' ');
                                if (rrMincol > rrStr.Length)
                                    rrStr = new string(rrPad, rrMincol - rrStr.Length) + rrStr;
                                sb.Append(rrStr);
                                argIdx++;
                                break;
                            }
                            if (rArg is not Fixnum && rArg is not Bignum)
                            {
                                sb.Append(FormatAesthetic(rArg, topLevel: false));
                                argIdx++;
                                break;
                            }
                            if (prefixParam.HasValue)
                            {
                                // ~radix,mincol,padchar,commachar,comma-intervalR
                                int rRadix = prefixParam.Value;
                                int rMincol = GetIntParam(1, 0)!.Value;
                                char rPadchar = GetCharParam(2, ' ');
                                char rCommachar = GetCharParam(3, ',');
                                int rCommaInterval = GetIntParam(4, 3)!.Value;
                                if (rCommaInterval < 1) rCommaInterval = 3;

                                string rNumStr;
                                bool rIsNum = false;
                                if (rArg is Fixnum rfn)
                                {
                                    rNumStr = ToRadixString(rfn.Value, rRadix);
                                    rIsNum = true;
                                }
                                else if (rArg is Bignum rbi)
                                {
                                    rNumStr = BigIntToRadixString(rbi.Value, rRadix);
                                    rIsNum = true;
                                }
                                else
                                {
                                    // Should not reach here: non-integers handled above
                                    rNumStr = FormatObject(rArg, false);
                                    rIsNum = false;
                                }

                                // : modifier: insert commachar between groups
                                if (colonMod && rIsNum)
                                {
                                    bool neg = rNumStr.StartsWith("-", System.StringComparison.Ordinal);
                                    string digs = neg ? rNumStr.Substring(1) : rNumStr;
                                    if (digs.Length > rCommaInterval)
                                    {
                                        var crb = new System.Text.StringBuilder();
                                        int firstGrp = digs.Length % rCommaInterval;
                                        if (firstGrp == 0) firstGrp = rCommaInterval;
                                        crb.Append(digs, 0, firstGrp);
                                        int cpos = firstGrp;
                                        while (cpos < digs.Length)
                                        {
                                            crb.Append(rCommachar);
                                            crb.Append(digs, cpos, rCommaInterval);
                                            cpos += rCommaInterval;
                                        }
                                        rNumStr = (neg ? "-" : "") + crb.ToString();
                                    }
                                }

                                // @ modifier: prepend + for non-negative
                                if (atMod && rIsNum && !rNumStr.StartsWith("-", System.StringComparison.Ordinal))
                                    rNumStr = "+" + rNumStr;

                                // mincol: pad with padchar on the left
                                if (rMincol > rNumStr.Length)
                                    rNumStr = new string(rPadchar, rMincol - rNumStr.Length) + rNumStr;

                                sb.Append(rNumStr);
                            }
                            else if (rArg is Bignum rbig)
                            {
                                if (atMod) CheckRomanRange(rbig.Value, colonMod);
                                if (atMod && colonMod)
                                    sb.Append(ToOldRoman((long)rbig.Value)); // ~:@R old Roman
                                else if (atMod)
                                    sb.Append(ToRoman((long)rbig.Value));    // ~@R Roman
                                else if (colonMod)
                                    sb.Append(ToOrdinal(rbig.Value));       // ~:R ordinal
                                else
                                    sb.Append(ToCardinal(rbig.Value));      // ~R cardinal
                            }
                            else if (rArg is Fixnum rfix)
                            {
                                if (atMod) CheckRomanRange(rfix.Value, colonMod);
                                if (atMod && colonMod)
                                    sb.Append(ToOldRoman(rfix.Value));    // ~:@R old Roman
                                else if (atMod)
                                    sb.Append(ToRoman(rfix.Value));       // ~@R Roman
                                else if (colonMod)
                                    sb.Append(ToOrdinal(rfix.Value));     // ~:R ordinal
                                else
                                    sb.Append(ToCardinal(rfix.Value));    // ~R cardinal
                            }
                            else
                            {
                                // Should not reach here: non-integers handled above
                                sb.Append(FormatObject(rArg, false));
                            }
                            argIdx++;
                        }
                        break;
                    case '$': // monetary floating point ~d,n,w,padchar$
                        if (argIdx >= args.Length) MissingFormatArg(directive);
                        else
                        {
                            var dArg = args[argIdx];
                            int dDecimalDigits = Math.Max(0, GetIntParam(0) ?? 2);
                            int dMinInt = GetIntParam(1) ?? 1;
                            int dWidth = GetIntParam(2) ?? 0;
                            char dPadChar = GetCharParam(3, ' ');

                            if (!IsRealNumber(dArg))
                            {
                                // CLHS 22.3.3.4: non-numbers print as ~wD.
                                sb.Append(PadFormatField(FormatAestheticStaged(dArg, sb),
                                                         dWidth, ' ', leftPad: true));
                            }
                            else if (NonFiniteFloatText(dArg) is string dNonFinite)
                            {
                                sb.Append(FitNonFiniteField(dNonFinite, dWidth, dPadChar, null));
                            }
                            else
                            {
                                double dDv = dArg switch
                                {
                                    SingleFloat sfD => (double)sfD.Value,
                                    DoubleFloat dfD => dfD.Value,
                                    Fixnum or Bignum or Ratio => (double)Arithmetic.ToSingleChecked((Number)dArg, "FLOAT"),
                                    _ => 0.0
                                };
                                bool negative = Compat.IsNegative(dDv);
                                bool dIsSingle = dArg is SingleFloat or Fixnum or Bignum or Ratio;
                                double absVal = Math.Abs(dDv);
                                // Format fractional part
                                // Same digits and rounding as ~F with d: .NET's "F"
                                // format printed the exact binary value of a single
                                // (1.5e12 as 1500000026624.00) and rounded an exact tie
                                // to even (0.125 as 0.12), where SBCL gives 0.13.
                                string fracStr = double.IsInfinity(absVal) || double.IsNaN(absVal)
                                    ? absVal.ToString("F" + dDecimalDigits, System.Globalization.CultureInfo.InvariantCulture)
                                    : RoundShortestToFixed(
                                        RoundTripText(absVal, dIsSingle), dDecimalDigits, absVal);
                                // Split integer and fractional
                                int dotIdx = fracStr.IndexOf('.');
                                string intPart = dotIdx >= 0 ? fracStr[..dotIdx] : fracStr;
                                string fracPart = dotIdx >= 0 ? fracStr[(dotIdx + 1)..] : new string('0', dDecimalDigits);
                                // Pad integer part to dMinInt; n = 0 prints no digit.
                                if (intPart.Length < dMinInt)
                                    intPart = intPart.PadLeft(dMinInt, '0');
                                else if (dMinInt == 0 && intPart == "0")
                                    intPart = "";
                                string numStr = intPart + "." + fracPart;
                                // Sign
                                string sign = negative ? "-" : (atMod ? "+" : "");
                                int totalLen = sign.Length + numStr.Length;
                                int padLen = Math.Max(0, dWidth - totalLen);
                                string padding = new string(dPadChar, padLen);
                                if (colonMod)
                                    sb.Append(sign).Append(padding).Append(numStr);
                                else
                                    sb.Append(padding).Append(sign).Append(numStr);
                            }
                            argIdx++;
                        }
                        break;
                    case 'F': // fixed-format floating point ~w,d,k,overflowchar,padcharF
                        if (argIdx >= args.Length) MissingFormatArg(directive);
                        else
                        {
                            var fArg = args[argIdx];
                            int? fW = GetIntParam(0);
                            int? fD = GetIntParam(1);
                            int fK = GetIntParam(2) ?? 0;
                            char? fOverflowChar = null;
                            if (3 < resolvedParams.Length && resolvedParams[3] is char oc) fOverflowChar = oc;
                            char fPadChar = GetCharParam(4, ' ');

                            if (!IsRealNumber(fArg))
                            {
                                // SBCL right-pads non-numbers and left-pads complex ones.
                                bool left = fArg is LispComplex;
                                sb.Append(PadFormatField(FormatAestheticStaged(fArg, sb), fW,
                                                         left ? ' ' : fPadChar, left));
                            }
                            else if (NonFiniteFloatText(fArg) is string fNonFinite)
                            {
                                sb.Append(FitNonFiniteField(fNonFinite, fW, fPadChar, fOverflowChar));
                            }
                            else
                            {
                                // CLHS 22.3.3.1: a rational argument is coerced to a single float.
                                bool fIsSingle = fArg is SingleFloat or Fixnum or Bignum or Ratio;
                                bool fIsDouble = fArg is DoubleFloat;
                                double dv = fArg switch
                                {
                                    SingleFloat sf2 => sf2.Value,
                                    DoubleFloat df2 => df2.Value,
                                    Fixnum or Bignum or Ratio => (double)Arithmetic.ToSingleChecked((Number)fArg, "FLOAT"),
                                    _ => 0.0
                                };
                                sb.Append(FormatFixedFloat(dv, fW, fD, fK, fOverflowChar, fPadChar, atMod, fIsSingle, fIsDouble, kOmitted: GetIntParam(2) == null));
                            }
                            argIdx++;
                        }
                        break;
                    case 'E': // exponential floating point ~w,d,e,k,overflowchar,padchar,exponentcharE
                        if (argIdx >= args.Length) MissingFormatArg(directive);
                        else
                        {
                            var eArg = args[argIdx];
                            int? eW = GetIntParam(0);
                            int? eD = GetIntParam(1);
                            int? eE = GetIntParam(2);
                            int eK = GetIntParam(3) ?? 1;
                            char? eOverflowChar = null;
                            if (4 < resolvedParams.Length && resolvedParams[4] is char eoc) eOverflowChar = eoc;
                            char ePadChar = GetCharParam(5, ' ');
                            char? eExpChar = null;
                            if (6 < resolvedParams.Length && resolvedParams[6] is char exc) eExpChar = exc;

                            if (!IsRealNumber(eArg))
                            {
                                // CLHS 22.3.3.2: non-numbers print as ~wD.
                                sb.Append(PadFormatField(FormatAestheticStaged(eArg, sb), eW,
                                                         ePadChar, leftPad: false));
                            }
                            else if (NonFiniteFloatText(eArg) is string eNonFinite)
                            {
                                sb.Append(FitNonFiniteField(eNonFinite, eW, ePadChar, eOverflowChar));
                            }
                            else
                            {
                                bool eIsSingle = eArg is SingleFloat or Fixnum or Bignum or Ratio;
                                bool eIsDouble = eArg is DoubleFloat;
                                double edv = eArg switch
                                {
                                    SingleFloat sf3 => sf3.Value,
                                    DoubleFloat df3 => df3.Value,
                                    Fixnum or Bignum or Ratio => (double)Arithmetic.ToSingleChecked((Number)eArg, "FLOAT"),
                                    _ => 0.0
                                };
                                sb.Append(FormatExponentialFloat(edv, eW, eD, eE, eK, eOverflowChar, ePadChar, eExpChar, atMod, eIsSingle, eIsDouble));
                            }
                            argIdx++;
                        }
                        break;
                    case 'G': // general floating point: ~w,d,e,k,overflowchar,padchar,exponentcharG
                        if (argIdx >= args.Length) MissingFormatArg(directive);
                        else
                        {
                            var gArg = args[argIdx];
                            bool gIsSingle = gArg is SingleFloat or Fixnum or Bignum or Ratio;
                            bool gIsDouble = gArg is DoubleFloat;
                            double gdv = gArg switch
                            {
                                SingleFloat sf4 => (double)sf4.Value,
                                DoubleFloat df4 => df4.Value,
                                Fixnum or Bignum or Ratio => (double)Arithmetic.ToSingleChecked((Number)gArg, "FLOAT"),
                                _ => 0.0
                            };
                            int? gW = GetIntParam(0);
                            int? gD = GetIntParam(1);
                            int? gE = GetIntParam(2);
                            int gK = GetIntParam(3) ?? 1;
                            char? gOverflowChar = null;
                            if (4 < resolvedParams.Length && resolvedParams[4] is char goc) gOverflowChar = goc;
                            char gPadChar = GetCharParam(5, ' ');
                            char? gExpChar = null;
                            if (6 < resolvedParams.Length && resolvedParams[6] is char gxc) gExpChar = gxc;

                            if (!IsRealNumber(gArg))
                            {
                                // SBCL right-pads non-numbers and left-pads complex ones.
                                bool left = gArg is LispComplex;
                                sb.Append(PadFormatField(FormatAestheticStaged(gArg, sb), gW,
                                                         left ? ' ' : gPadChar, left));
                                argIdx++;
                                break;
                            }
                            if (NonFiniteFloatText(gArg) is string gNonFinite)
                            {
                                sb.Append(FitNonFiniteField(gNonFinite, gW, gPadChar, gOverflowChar));
                                argIdx++;
                                break;
                            }

                            // CLHS 22.3.3.3 ~G algorithm:
                            // ee = e+2 (or 4 if e omitted)
                            int gEE = gE.HasValue ? gE.Value + 2 : 4;
                            // ww = w - ee (or nil)
                            int? gWW = gW.HasValue ? Math.Max(0, gW.Value - gEE) : (int?)null;
                            // n from the rounded decimal, not log10 of the binary value.
                            int gN = 0;
                            double gAbs = Math.Abs(gdv);
                            if (!double.IsInfinity(gAbs) && !double.IsNaN(gAbs))
                                ShortestWidthDigits(gAbs, gIsSingle, out _, out gN);
                            // CLHS: "If d is omitted, first let q be the number of
                            // digits needed to print arg with no loss of information
                            // and without leading or trailing zeros; then let d be
                            // max(q, min(n, 7))." Using the float type's full
                            // precision instead (7 / 15) padded every value with
                            // zeros it never had: (format nil "~g" 1234.5) came out
                            // "1234.500" where the round-trip needs 5 digits.
                            int gDeff = gD ?? Math.Max(GeneralDigitCount(gdv, gIsSingle),
                                                       Math.Min(gN, 7));
                            int gDD = gDeff - gN;
                            // If 0 <= dd <= d, use ~F; otherwise use ~E
                            if (!double.IsNaN(gdv) && !double.IsInfinity(gdv) && gDD >= 0 && gDD <= gDeff)
                            {
                                string fixedText = FormatFixedFloatCore(gdv, gWW, gDD, 0, gOverflowChar, gPadChar,
                                                                        atMod, gIsSingle, gIsDouble,
                                                                        shortestDigits: !gD.HasValue,
                                                                        out bool overflowed);
                                sb.Append(fixedText);
                                sb.Append(new string(overflowed && gOverflowChar.HasValue ? gOverflowChar.Value : ' ', gEE));
                            }
                            else
                            {
                                // The E branch gets the d computed above, not the omitted
                                // one: ~G decides the digit count once, and ~E must
                                // print that many (0.0001 -> "1.0000e-4", not "1.0e-4").
                                sb.Append(FormatExponentialFloat(gdv, gW, gDeff, gE, gK, gOverflowChar, gPadChar, gExpChar, atMod, gIsSingle, gIsDouble,
                                                                 shortestDigits: !gD.HasValue));
                            }
                            argIdx++;
                        }
                        break;
                    case 'C': // character
                        if (argIdx >= args.Length) MissingFormatArg(directive);
                        else
                        {
                            if (args[argIdx] is LispChar lc)
                            {
                                bool isGraphic = Runtime.IsGraphicChar(lc.Value);
                                if (atMod && colonMod)
                                {
                                    // ~@:C - like ~:C but may include info about how to type
                                    string? cname = GetCharacterName(lc.Value);
                                    if ((!isGraphic || lc.Value == ' ') && cname != null)
                                        sb.Append(cname);
                                    else
                                        sb.Append(lc.Value);
                                }
                                else if (atMod)
                                {
                                    // ~@C - readable output, which is what PRIN1 already
                                    // produces: #\a for a graphic character, the name for
                                    // one that needs it. Preferring the UCD name whenever
                                    // one exists printed #\LATIN_SMALL_LETTER_A for #\a --
                                    // readable, but disagreeing with this implementation's
                                    // own printer and with every other one.
                                    sb.Append(FormatTop(lc, true));
                                }
                                else if (colonMod)
                                {
                                    // ~:C - output character name for non-graphic chars and Space
                                    // CLHS 22.3.1.2: "spells out names of characters that are not textual"
                                    // FORMAT.C.4A: must equal (char-name c), so use full UCD name.
                                    string? cname = GetCharacterName(lc.Value);
                                    if ((!isGraphic || lc.Value == ' ') && cname != null)
                                        sb.Append(cname);
                                    else
                                        sb.Append(lc.Value);
                                }
                                else
                                {
                                    sb.Append(lc.Value);
                                }
                            }
                            else
                                throw new LispErrorException(new LispTypeError(
                                    $"FORMAT: ~C requires a character, not {FormatObject(args[argIdx], true)}",
                                    args[argIdx], Startup.Sym("CHARACTER")));
                            argIdx++;
                        }
                        break;
                    case '%': // newline
                    {
                        int count = prefixParam ?? 1;
                        for (int j = 0; j < count; j++)
                            AppendNewlineInBlock(sb);
                        break;
                    }
                    case '&': // fresh-line
                    {
                        int count = prefixParam ?? 1;
                        if (count > 0)
                        {
                            // Check if at beginning of line: use sb content if available,
                            // otherwise fall back to the stream's AtLineStart state
                            // Inside a FORMAT logical block, output written straight to
                            // the block's writer (~/fn/, a nested block, an object
                            // printed there) is not in SB, so ask the block's column.
                            bool atLineStart = TryPrettyColumn(sb, out int freshCol)
                                ? freshCol == 0
                                : sb.Length > 0
                                    ? sb[sb.Length - 1] == '\n'
                                    : streamAtLineStart;
                            if (!atLineStart)
                                AppendNewlineInBlock(sb);
                            // Then output (count-1) additional newlines
                            for (int j = 1; j < count; j++)
                                AppendNewlineInBlock(sb);
                        }
                        break;
                    }
                    case '~': // literal tilde
                    {
                        int count = prefixParam ?? 1;
                        for (int j = 0; j < count; j++)
                            sb.Append('~');
                        break;
                    }
                    case '[': // conditional
                    {
                        // Find matching ~] and ~; separators
                        var (clauses, hasDefault) = ParseConditionalClauses(template, ref i);
                        if (atMod && clauses.Count > 1)
                            BadFormatDirective('[', "the at-sign form takes a single clause");
                        if (colonMod && !atMod && clauses.Count != 2)
                            BadFormatDirective('[', "the colon form takes exactly two clauses (false and true)");
                        if (atMod)
                        {
                            // ~@[...~]: if arg is non-nil, process body without consuming arg
                            if (argIdx >= args.Length) MissingFormatArg(directive);
                            if (argIdx < args.Length && args[argIdx] is not Nil)
                            {
                                // Arg is non-nil: don't consume it, process body with remaining args
                                int condSubIdx = argIdx;
                                PprintStageFlush(sb);
                                sb.Append(FormatString(clauses[0], args, ref condSubIdx));
                                argIdx = condSubIdx;
                            }
                            else
                            {
                                // Arg is nil: consume it, skip the body
                                argIdx++;
                            }
                        }
                        else if (colonMod)
                        {
                            // ~:[false~;true~]: boolean. Consume the test arg, then process
                            // the clause in place on the shared arg pointer (same reasons as
                            // the numeric ~[ below: ~:* backup + arg-consumption propagation).
                            if (argIdx >= args.Length) MissingFormatArg(directive);
                            if (argIdx < args.Length)
                            {
                                int ci = args[argIdx] is Nil ? 0 : 1;
                                argIdx++;
                                if (ci < clauses.Count)
                                {
                                    int condSubIdx = argIdx;
                                    PprintStageFlush(sb);
                                    sb.Append(FormatString(clauses[ci], args, ref condSubIdx));
                                    argIdx = condSubIdx;
                                }
                            }
                        }
                        else
                        {
                            // ~[c0~;c1~;...~] or ~n[c0~;c1~;...~]: numeric selection.
                            // ~n[ and ~#[ take their index from the prefix parameter and
                            // consume nothing; the bare form needs an argument.
                            int ci;
                            bool consumed = false;
                            if (!prefixParam.HasValue && argIdx >= args.Length)
                                MissingFormatArg(directive);
                            if (prefixParam.HasValue)
                            {
                                // ~n[...~]: prefix parameter provides the index
                                ci = prefixParam.Value;
                            }
                            else if (argIdx < args.Length && args[argIdx] is Fixnum fi2)
                            {
                                ci = (int)fi2.Value;
                                consumed = true;
                            }
                            else if (argIdx < args.Length && args[argIdx] is Bignum)
                            {
                                // Bignum or other integer type: out of range, but still consume the arg
                                ci = -1;
                                consumed = true;
                            }
                            else if (argIdx < args.Length)
                            {
                                // The selector has to be an integer (CLHS 22.3.7.2).
                                throw new LispErrorException(new LispTypeError(
                                    "FORMAT: ~[ needs an integer argument", args[argIdx], Startup.Sym("INTEGER")));
                            }
                            else
                            {
                                ci = -1; // no valid index
                            }

                            // Consume the selector FIRST, then process the chosen clause
                            // IN PLACE on the same args array with a shared arg pointer.
                            // A SubArray copy starting past the selector would (a) prevent a
                            // ~:* in the clause from backing up to/before the selector and
                            // (b) drop the args the clause consumes, so an enclosing ~{...~}
                            // would over-iterate on the leftovers.
                            if (consumed)
                                argIdx++;
                            int chosen = -1;
                            if (ci >= 0 && ci < clauses.Count) chosen = ci;
                            else if (hasDefault && clauses.Count > 0) chosen = clauses.Count - 1;
                            if (chosen >= 0)
                            {
                                int condSubIdx = argIdx;
                                PprintStageFlush(sb);
                                sb.Append(FormatString(clauses[chosen], args, ref condSubIdx));
                                argIdx = condSubIdx;
                            }
                        }
                        break;
                    }
                    case '{': // iteration
                    {
                        var body = ParseIterationBody(template, ref i, out bool colonClose);
                        bool noStar = body.IndexOf('*') < 0;
                        int maxIter = prefixParam ?? -1; // ~n{ limits iterations
                        int iterCount = 0;
                        bool forceOnce = colonClose; // ~:} forces at least one iteration

                        // Handle empty body: next arg is format string
                        if (body.Length == 0 && argIdx < args.Length && !atMod)
                        {
                            // ~{~} or ~:{~}: first arg = format string/function, second arg = data list (or list of sublists)
                            var fmtArg = args[argIdx++];
                            RequireIterationControl(fmtArg);
                            if (argIdx < args.Length)
                            {
                                var listArg = args[argIdx++];
                                if (colonMod)
                                {
                                    // ~:{~}: listArg is list of sublists
                                    if (!(listArg is Cons || listArg is Nil))
                                        throw new LispErrorException(new LispTypeError("FORMAT ~:{: argument is not a list", listArg, Startup.Sym("LIST")));
                                    var sublists = new List<LispObject>();
                                    while (listArg is Cons lc2) { sublists.Add(lc2.Car); listArg = lc2.Cdr; }
                                    try
                                    {
                                        FormatIterateOverSublists(fmtArg, sublists, maxIter, forceOnce, sb, ref iterCount);
                                    }
                                    catch (FormatColonUpAndOutException ex) { sb.Append(ex.PartialOutput); }
                                }
                                else
                                {
                                    // ~{~}: listArg is flat list of elements
                                    var elems = new List<LispObject>();
                                    while (listArg is Cons lc) { elems.Add(lc.Car); listArg = lc.Cdr; }
                                    var elemArr = elems.ToArray();
                                    int elemIdx = 0;

                                    FormatIterateFlat(fmtArg, elemArr, ref elemIdx, maxIter, forceOnce, sb, ref iterCount);
                                }
                            }
                        }
                        else if (body.Length == 0 && argIdx < args.Length && atMod && !colonMod)
                        {
                            // ~@{~}: first arg = format string/function, remaining args used directly
                            var fmtArg = args[argIdx++];
                            RequireIterationControl(fmtArg);
                            var remainArr = args.SubArray(argIdx);
                            int elemIdx = 0;
                            FormatIterateFlat(fmtArg, remainArr, ref elemIdx, maxIter, forceOnce, sb, ref iterCount);
                            argIdx += elemIdx;
                        }
                        else if (body.Length == 0 && argIdx < args.Length && atMod && colonMod)
                        {
                            // ~:@{~}: first arg = format string/function, remaining args are sublists
                            var fmtArg = args[argIdx++];
                            RequireIterationControl(fmtArg);
                            var sublists = new List<LispObject>();
                            while (argIdx < args.Length) sublists.Add(args[argIdx++]);
                            try
                            {
                                FormatIterateOverSublists(fmtArg, sublists, maxIter, forceOnce, sb, ref iterCount);
                            }
                            catch (FormatColonUpAndOutException ex) { sb.Append(ex.PartialOutput); }
                        }
                        else if (colonMod && atMod)
                        {
                            // ~:@{body~}: each remaining arg is a sublist
                            try
                            {
                                while ((argIdx < args.Length || (forceOnce && iterCount == 0)) && (maxIter < 0 || iterCount < maxIter))
                                {
                                    LispObject[] subArr;
                                    if (argIdx < args.Length)
                                    {
                                        var subList = args[argIdx++];
                                        if (!(subList is Cons || subList is Nil))
                                            throw new LispErrorException(new LispTypeError("FORMAT ~:@{: argument is not a list", subList, Startup.Sym("LIST")));
                                        var subElems = new List<LispObject>();
                                        while (subList is Cons sc) { subElems.Add(sc.Car); subList = sc.Cdr; }
                                        if (!(subList is Nil))
                                            throw new LispErrorException(new LispTypeError("FORMAT ~:@{: argument is not a proper list", subList, Startup.Sym("LIST")));
                                        subArr = subElems.ToArray();
                                    }
                                    else subArr = Array.Empty<LispObject>();
                                    int subIdx = 0;
                                    var savedLastSublist = _isLastSublist;
                                    var savedColonIteration = _inColonIteration;
                                    _isLastSublist = argIdx >= args.Length;
                                    _inColonIteration = true;
                                    try
                                    {
                                        PprintStageFlush(sb); sb.Append(FormatIterationBody(sb, body, subArr, ref subIdx));
                                    }
                                    catch (FormatUpAndOutException ex) { sb.Append(ex.PartialOutput); }
                                    finally { _isLastSublist = savedLastSublist; _inColonIteration = savedColonIteration; }
                                    iterCount++;
                                }
                            }
                            catch (FormatColonUpAndOutException ex) { sb.Append(ex.PartialOutput); }
                        }
                        else if (atMod)
                        {
                            // ~@{body~}: use remaining args directly, consuming multiple per iteration
                            int atStartArg = argIdx;
                            while ((argIdx < args.Length || (forceOnce && iterCount == 0)) && (maxIter < 0 || iterCount < maxIter))
                            {
                                // Inside a logical block the arguments are the block's list, so
                                // *print-length* cuts the iteration like PPRINT-POP does.
                                if (maxIter < 0 && argIdx < args.Length && PprintLogicalBlockDepth() > 0
                                    && GetPrintLength() is int blockLength && argIdx >= blockLength)
                                {
                                    sb.Append("...");
                                    break;
                                }
                                // A body with no ~* never looks at an argument before where it
                                // started, so it can run on the whole array from there; copying the
                                // rest for every pass made a long ~@{ ~} quadratic.
                                var iterArgs = noStar ? args : CopyRestForPass(args, argIdx);
                                int subIdx = noStar ? argIdx : 0;
                                int subStart = subIdx;
                                bool atEscaped;
                                try
                                {
                                    PprintStageFlush(sb); sb.Append(FormatIterationBodyRet(sb, body, iterArgs, ref subIdx, out atEscaped));
                                }
                                catch (FormatUpAndOutException ex)
                                {
                                    sb.Append(ex.PartialOutput);
                                    argIdx += subIdx - subStart;
                                    break;
                                }
                                if (atEscaped)
                                {
                                    argIdx += subIdx - subStart;
                                    break;
                                }
                                argIdx += subIdx - subStart;
                                iterCount++;
                                // A body that consumes nothing would loop forever
                                // without a count; with one (~3{...~}) it repeats
                                // that many times, as the count says.
                                if (subIdx == subStart && maxIter < 0) break;
                            }
                        }
                        else if (colonMod)
                        {
                            // ~:{body~}: take one list arg; each element is a sublist
                            if (argIdx >= args.Length) MissingFormatArg(directive);
                            if (argIdx < args.Length)
                            {
                                var listArg = args[argIdx++];
                                if (!(listArg is Cons || listArg is Nil))
                                    throw new LispErrorException(new LispTypeError("FORMAT ~:{: argument is not a list", listArg, Startup.Sym("LIST")));
                                var sublists = new List<LispObject>();
                                while (listArg is Cons lc2) { sublists.Add(lc2.Car); listArg = lc2.Cdr; }
                                if (!(listArg is Nil))
                                    throw new LispErrorException(new LispTypeError("FORMAT ~:{: argument is not a proper list", listArg, Startup.Sym("LIST")));
                                try
                                {
                                    int slIdx = 0;
                                    while ((slIdx < sublists.Count || (forceOnce && iterCount == 0)) && (maxIter < 0 || iterCount < maxIter))
                                    {
                                        LispObject[] subArr;
                                        if (slIdx < sublists.Count)
                                        {
                                            var subList = sublists[slIdx++];
                                            if (!(subList is Cons || subList is Nil))
                                                throw new LispErrorException(new LispTypeError("FORMAT ~:{: sublist is not a list", subList, Startup.Sym("LIST")));
                                            var subElems = new List<LispObject>();
                                            while (subList is Cons sc2) { subElems.Add(sc2.Car); subList = sc2.Cdr; }
                                            subArr = subElems.ToArray();
                                        }
                                        else { subArr = Array.Empty<LispObject>(); slIdx++; }
                                        int subIdx = 0;
                                        var savedLastSublist = _isLastSublist;
                                        var savedColonIteration = _inColonIteration;
                                        _isLastSublist = slIdx >= sublists.Count;
                                        _inColonIteration = true;
                                        try
                                        {
                                            PprintStageFlush(sb); sb.Append(FormatIterationBody(sb, body, subArr, ref subIdx));
                                        }
                                        catch (FormatUpAndOutException ex) { sb.Append(ex.PartialOutput); }
                                        finally { _isLastSublist = savedLastSublist; _inColonIteration = savedColonIteration; }
                                        iterCount++;
                                    }
                                }
                                catch (FormatColonUpAndOutException ex) { sb.Append(ex.PartialOutput); }
                            }
                        }
                        else
                        {
                            // ~{body~}: take one list arg, iterate over its elements
                            if (argIdx >= args.Length) MissingFormatArg(directive);
                            if (argIdx < args.Length)
                            {
                                var listArg = args[argIdx++];
                                if (!(listArg is Cons || listArg is Nil))
                                {
                                    if (!prefixParam.HasValue)
                                        throw new LispErrorException(new LispTypeError("FORMAT ~{: argument is not a list", listArg, Startup.Sym("LIST")));
                                    // A counted non-nil non-list repeats without reading elements.
                                    int limit = Math.Max(0, prefixParam.Value);
                                    while (iterCount < limit)
                                    {
                                        int bareIdx = 0;
                                        try
                                        {
                                            PprintStageFlush(sb); sb.Append(FormatIterationBody(sb, body, System.Array.Empty<LispObject>(), ref bareIdx));
                                        }
                                        catch (FormatUpAndOutException ex) { sb.Append(ex.PartialOutput); break; }
                                        iterCount++;
                                    }
                                    break;
                                }
                                var elems = new List<LispObject>();
                                while (listArg is Cons lc) { elems.Add(lc.Car); listArg = lc.Cdr; }
                                if (!(listArg is Nil))
                                    throw new LispErrorException(new LispTypeError("FORMAT ~{: argument is not a proper list", listArg, Startup.Sym("LIST")));
                                var elemArr = elems.ToArray();
                                int elemIdx = 0;
                                while ((elemIdx < elemArr.Length || (forceOnce && iterCount == 0)) && (maxIter < 0 || iterCount < maxIter))
                                {
                                    var iterArgs = noStar ? elemArr : CopyRestForPass(elemArr, elemIdx);
                                    int subIdx = noStar ? elemIdx : 0;
                                    int subStart = subIdx;
                                    bool plainEscaped;
                                    try
                                    {
                                        PprintStageFlush(sb); sb.Append(FormatIterationBodyRet(sb, body, iterArgs, ref subIdx, out plainEscaped));
                                    }
                                    catch (FormatUpAndOutException ex)
                                    {
                                        sb.Append(ex.PartialOutput);
                                        elemIdx += subIdx - subStart;
                                        break;
                                    }
                                    if (plainEscaped)
                                    {
                                        elemIdx += subIdx - subStart;
                                        break;
                                    }
                                    elemIdx += subIdx - subStart;
                                    iterCount++;
                                    // As for ~@{ above: stop on no progress only
                                    // when there is no count to stop at.
                                    if (subIdx == subStart && maxIter < 0) break;
                                }
                            }
                        }
                        break;
                    }
                    case '*': // skip/goto args
                        // The resulting position has to stay inside the argument list.
                        // Walking off either end used to be silent, so (format nil "~*")
                        // with no arguments, or ~2@* past the end, printed the rest of the
                        // control string against arguments that were not there.
                        if (atMod)
                        {
                            int target = prefixParam ?? 0;
                            if (target < 0 || target > args.Length) MissingFormatArg(directive);
                            argIdx = target;
                        }
                        else if (colonMod)
                        {
                            int back = prefixParam ?? 1;
                            if (argIdx - back < 0) MissingFormatArg(directive);
                            argIdx -= back;
                        }
                        else
                        {
                            int fwd = prefixParam ?? 1;
                            if (argIdx + fwd > args.Length) MissingFormatArg(directive);
                            argIdx += fwd;
                        }
                        break;
                    case '?': // recursive processing
                        // ~? needs the control string; ~? also needs the argument list
                        // after it. Neither was checked, so (format nil "~?") printed nothing.
                        if (argIdx >= args.Length) MissingFormatArg(directive);
                        // The control string may be any string, including one
                        // with a fill pointer (as a reader builds), not only a
                        // simple string.
                        string? subControl = argIdx < args.Length
                            ? args[argIdx] switch
                            {
                                LispString s => s.Value,
                                LispVector v when v.IsCharVector => v.ToCharString(),
                                _ => null
                            }
                            : null;
                        if (subControl != null)
                        {
                            argIdx++;
                            if (atMod)
                            {
                                // ~@? - use remaining args, advance argIdx by consumed count
                                // ~^ inside ~@? terminates the recursive processing only
                                try
                                {
                                    PprintStageFlush(sb); sb.Append(FormatString(subControl, args, ref argIdx));
                                }
                                catch (FormatUpAndOutException ex) { sb.Append(ex.PartialOutput); }
                            }
                            else
                            {
                                // ~? - next arg is a list of sub-args
                                // ~^ inside ~? terminates the recursive processing only
                                var subArgs = new List<LispObject>();
                                if (argIdx >= args.Length) MissingFormatArg(directive);
                                if (argIdx < args.Length)
                                {
                                    var cur = args[argIdx];
                                    while (cur is Cons c) { subArgs.Add(c.Car); cur = c.Cdr; }
                                    argIdx++;
                                }
                                try
                                {
                                    PprintStageFlush(sb); sb.Append(FormatString(subControl, subArgs.ToArray()));
                                }
                                catch (FormatUpAndOutException ex) { sb.Append(ex.PartialOutput); }
                            }
                        }
                        else if (argIdx < args.Length && args[argIdx] is LispFunction fmtFn)
                        {
                            // Format control is a function (e.g. from formatter macro)
                            argIdx++;
                            if (atMod)
                            {
                                // ~@? with function: call function with string-stream + remaining args
                                var remaining = new LispObject[args.Length - argIdx];
                                Array.Copy(args, argIdx, remaining, 0, remaining.Length);
                                var strStream = new LispStringOutputStream(new System.IO.StringWriter());
                                var fnArgs = new LispObject[1 + remaining.Length];
                                fnArgs[0] = strStream;
                                Array.Copy(remaining, 0, fnArgs, 1, remaining.Length);
                                var result = fmtFn.Invoke(fnArgs);
                                sb.Append(strStream.GetString());
                                // Determine how many args were consumed: result is the unconsumed tail
                                int consumed = remaining.Length;
                                if (result is Cons)
                                {
                                    int tailLen = 0;
                                    var cur = result;
                                    while (cur is Cons cc) { tailLen++; cur = cc.Cdr; }
                                    consumed = remaining.Length - tailLen;
                                }
                                else if (result is Nil)
                                {
                                    consumed = remaining.Length;
                                }
                                argIdx += consumed;
                            }
                            else
                            {
                                // ~? with function: next arg is a list of sub-args
                                var subArgs = new List<LispObject>();
                                if (argIdx < args.Length)
                                {
                                    var cur = args[argIdx];
                                    while (cur is Cons c) { subArgs.Add(c.Car); cur = c.Cdr; }
                                    argIdx++;
                                }
                                var strStream2 = new LispStringOutputStream(new System.IO.StringWriter());
                                var fnArgs2 = new LispObject[1 + subArgs.Count];
                                fnArgs2[0] = strStream2;
                                for (int fi = 0; fi < subArgs.Count; fi++)
                                    fnArgs2[1 + fi] = subArgs[fi];
                                fmtFn.Invoke(fnArgs2);
                                sb.Append(strStream2.GetString());
                            }
                        }
                        else
                        {
                            throw new LispErrorException(new LispTypeError(
                                "FORMAT ~?: control must be a string or function", args[argIdx]));
                        }
                        break;
                    case 'T': // tabulate
                    {
                        int colnum = prefixParam ?? 1;
                        int colinc = GetIntParam(1) ?? 1;
                        if (colonMod)
                        {
                            // ~:T = pprint-tab :section, ~:@T = pprint-tab :section-relative
                            // Only effective inside logical blocks with pretty printing
                            var ppValT = DynamicBindings.TryGet(PrintSyms.Pretty, out var ppvT) ? ppvT : PrintSyms.Pretty.Value;
                            if (ppValT is not Nil && _pprintActive && _pprintStream != null)
                            {
                                PprintFlushStagedOuter();
                                if (sb.Length > 0)
                                {
                                    var flushed = sb.ToString();
                                    _pprintStream.Write(flushed);
                                    PprintTrackWrite(flushed);
                                    sb.Clear();
                                }
                                string tabKind = atMod ? "SECTION-RELATIVE" : "SECTION";
                                PprintTab(_pprintStream, tabKind, colnum, colinc);
                            }
                            break;
                        }
                        // Inside a logical block a tab is a queued token, so it
                        // sees the column after the block's output is laid out.
                        var ppValTab = DynamicBindings.TryGet(PrintSyms.Pretty, out var ppvTab) ? ppvTab : PrintSyms.Pretty.Value;
                        if (ppValTab is not Nil && _pprintActive && _pprintStream != null)
                        {
                            PprintFlushStagedOuter();
                            if (sb.Length > 0)
                            {
                                var flushed = sb.ToString();
                                _pprintStream.Write(flushed);
                                PprintTrackWrite(flushed);
                                sb.Clear();
                            }
                            PprintTab(_pprintStream, atMod ? "LINE-RELATIVE" : "LINE", colnum, colinc);
                            break;
                        }
                        // Find current column (approximate: count from last newline;
                        // before any newline in this format run, everything is offset
                        // by the column the destination stream was already at)
                        int col;
                        if (!TryPrettyColumn(sb, out col))
                        {
                            int lastNl = sb.ToString().LastIndexOf('\n');
                            col = lastNl < 0 ? FmtCoreInitialColumn() + sb.Length : sb.Length - lastNl - 1;
                        }
                        if (atMod)
                        {
                            // ~colnum,colinc@T: relative tabulation
                            // Output colnum spaces, then enough to reach next multiple of colinc
                            int spaces = colnum;
                            if (colinc > 0)
                            {
                                int newcol = col + spaces;
                                int remainder = newcol % colinc;
                                if (remainder != 0) spaces += colinc - remainder;
                            }
                            if (spaces > 0) sb.Append(' ', spaces);
                        }
                        else
                        {
                            // ~colnum,colincT: absolute tabulation
                            if (col < colnum)
                            {
                                sb.Append(' ', colnum - col);
                            }
                            else if (colinc > 0)
                            {
                                // Move to next position >= col that is colnum + k*colinc
                                int target = colnum;
                                while (target <= col) target += colinc;
                                sb.Append(' ', target - col);
                            }
                            // If colinc == 0 and col >= colnum, output nothing
                        }
                        break;
                    }
                    case 'P': // plural
                    {
                        if (colonMod)
                        {
                            // Backing up past the first argument is an error, as for ~:*.
                            if (argIdx < 1) MissingFormatArg(directive);
                            argIdx--;
                        }
                        if (argIdx >= args.Length) MissingFormatArg(directive);
                        else
                        {
                            bool isOne = args[argIdx] is Fixnum fp && fp.Value == 1;
                            if (atMod)
                                sb.Append(isOne ? "y" : "ies");
                            else
                                sb.Append(isOne ? "" : "s");
                            argIdx++;
                        }
                        break;
                    }
                    case '(': // case conversion ~(...~)
                    {
                        var body2 = ParseCaseBody(template, ref i);
                        bool upAndOut = false;
                        string inner;
                        // The body shares the argument list with the directives around it, as ~[ does.
                        int caseSubIdx = argIdx;
                        try
                        {
                            // Run as the body of an iteration is: its text goes after what SB holds, so an
                            // object printed in it, and a stream handed to ~/fn/, start at that column.
                            inner = FormatIterationBody(sb, body2, args, ref caseSubIdx);
                        }
                        catch (FormatUpAndOutException ex)
                        {
                            inner = ex.PartialOutput;
                            upAndOut = true;
                        }
                        argIdx = caseSubIdx;
                        string converted = ApplyCaseConversion(inner, colonMod, atMod);
                        sb.Append(converted);
                        if (upAndOut)
                            throw FormatUpAndOutException.GetInstance(sb.ToString());
                        break;
                    }
                    case '<': // justification ~<...~;...~>
                    {
                        var sections = ParseJustificationSections(template, ref i,
                            out bool firstSepColon, out string? firstSepParams, out bool closedColon, out bool closedAt,
                            out bool firstSepAt);

                        // ~<...~:> is logical block (pretty printing)
                        // ~; separates prefix, body, suffix: ~<prefix~;body~;suffix~:>
                        // With only one ~;: ~<prefix~;body~:> (suffix defaults to "")
                        // With no ~;: ~<body~:> (prefix and suffix default to "")
                        if (closedColon)
                        {
                            if (sections.Count > 0)
                            {
                                string prefix, body, suffix;
                                if (sections.Count >= 3)
                                {
                                    prefix = sections[0];
                                    // Rejoin middle sections in case there are extra ~; in body
                                    var mid = new System.Text.StringBuilder();
                                    for (int si = 1; si < sections.Count - 1; si++) mid.Append(sections[si]);
                                    body = mid.ToString();
                                    suffix = sections[^1];
                                }
                                else if (sections.Count == 2)
                                {
                                    prefix = sections[0];
                                    body = sections[1];
                                    suffix = "";
                                }
                                else
                                {
                                    prefix = "";
                                    body = sections[0];
                                    suffix = "";
                                }
                                // CLHS: prefix and suffix must not contain format directives
                                if (ContainsFormatDirective(prefix) || ContainsFormatDirective(suffix))
                                    throw new LispErrorException(new LispError("FORMAT ~<...~:>: prefix and suffix must not contain format directives"));
                                // CLHS 22.3.6.2: ~:< means prefix defaults to "(" and suffix to ")"
                                // Only apply defaults for parts not explicitly specified via ~;
                                if (colonMod)
                                {
                                    if (sections.Count == 1)
                                    {
                                        // No ~; at all: both prefix and suffix default
                                        prefix = "(";
                                        suffix = ")";
                                    }
                                    else if (sections.Count == 2)
                                    {
                                        // One ~;: prefix is explicit, suffix defaults
                                        if (suffix == "") suffix = ")";
                                    }
                                    // sections.Count >= 3: both explicitly given, no defaults
                                }
                                bool circleSetup = false;
                                bool levelPushed = false;
                                try
                                {
                                    LispObject[] bodyArgs;
                                    LispObject? rawArg = null; // non-list arg for direct output
                                    string? rawLabel = null;   // circle back-reference text, printed as is
                                    LispObject? dottedTail = null;
                                    if (atMod)
                                    {
                                        // ~@<...~:>: use remaining format args directly
                                        bodyArgs = args.SubArray(argIdx);
                                        argIdx = args.Length;
                                        // The remaining arguments are the block's list: *print-circle*
                                        // finds structure the arguments share, as ~<...~:> does for its list.
                                        if (bodyArgs.Length > 0 && Runtime.PprintCircleScan(Runtime.List(bodyArgs)))
                                            circleSetup = true;
                                    }
                                    else
                                    {
                                        // ~<...~:>: consume one list arg, use its elements as body args
                                        if (argIdx >= args.Length) MissingFormatArg('<');
                                        var listArg = args[argIdx++];
                                        if (listArg is not Cons && listArg is not Nil)
                                        {
                                            // CLHS pprint-logical-block: non-list arg is output via write
                                            rawArg = listArg;
                                            bodyArgs = Array.Empty<LispObject>();
                                        }
                                        else
                                        {
                                            // Set up *print-circle* detection for the list
                                            if (Runtime.PprintCircleScan(listArg))
                                                circleSetup = true;
                                            // Check if the top-level list has a circle label
                                            string? circlePrefix = null;
                                            if ((circleSetup || _circleTable != null) && listArg is Cons)
                                            {
                                                var labelStr = Runtime.PprintCircleCheckList(listArg);
                                                if (labelStr != null && labelStr.EndsWith("#", System.StringComparison.Ordinal))
                                                {
                                                    // Entire list is a back-reference
                                                    rawArg = new LispString(labelStr);
                                                    rawLabel = labelStr;
                                                    bodyArgs = Array.Empty<LispObject>();
                                                }
                                                else
                                                {
                                                    circlePrefix = labelStr; // e.g. "#1="
                                                    bodyArgs = Array.Empty<LispObject>(); // will be set below
                                                }
                                            }
                                            else
                                            {
                                                bodyArgs = Array.Empty<LispObject>(); // will be set below
                                            }
                                            if (rawArg == null)
                                            {
                                                var elems = new List<LispObject>();
                                                var cur = listArg;
                                                var visited = new HashSet<object>(ReferenceEqualityComparer.Instance);
                                                while (cur is Cons c)
                                                {
                                                    if (visited.Contains(c))
                                                    {
                                                        dottedTail = cur;
                                                        break;
                                                    }
                                                    visited.Add(c);
                                                    elems.Add(c.Car);
                                                    cur = c.Cdr;
                                                    if (circleSetup && cur is Cons && Runtime.IsCircleShared(cur))
                                                    {
                                                        dottedTail = cur;
                                                        break;
                                                    }
                                                }
                                                if (dottedTail == null && cur is not Nil)
                                                    dottedTail = cur;
                                                bodyArgs = elems.ToArray();
                                                if (circlePrefix != null)
                                                    sb.Append(circlePrefix);
                                            }
                                        }
                                    }
                                    // CLHS pprint-logical-block: non-list arg bypasses body, output via write
                                    if (rawArg != null)
                                    {
                                        sb.Append(rawLabel ?? FormatObject(rawArg, GetPrintEscapePublic()));
                                    }
                                    else if (GetPrintLevel() is int blockLevel && PprintLogicalBlockDepth() >= blockLevel)
                                    {
                                        // *PRINT-LEVEL* is exceeded: the whole block prints as one #.
                                        sb.Append('#');
                                    }
                                    else if (bodyArgs.Length > 0 && GetPrintLength() == 0)
                                    {
                                        // *PRINT-LENGTH* 0: the first element is already past the limit.
                                        sb.Append(FormatString(prefix, Array.Empty<LispObject>()));
                                        sb.Append("...");
                                        sb.Append(FormatString(suffix, Array.Empty<LispObject>()));
                                    }
                                    else
                                    {
                                    // Nested blocks count one level deeper, for *PRINT-LEVEL*.
                                    var levelSym = Startup.Sym("*%PPRINT-LEVEL*");
                                    DynamicBindings.Push(levelSym, Fixnum.Make(PprintLogicalBlockDepth() + 1));
                                    levelPushed = true;
                                    // Format prefix literally, body with args, suffix literally
                                    var prefixStr = FormatString(prefix, Array.Empty<LispObject>());
                                    var suffixStr = FormatString(suffix, Array.Empty<LispObject>());
                                    // Set up pprint state for logical block
                                    var prettyVal = DynamicBindings.TryGet(PrintSyms.Pretty, out var ppv) ? ppv : PrintSyms.Pretty.Value;
                                    bool isPretty = prettyVal is not Nil;
                                    if (isPretty)
                                    {
                                        // Determine per-line-prefix from ~:; or ~@; first separator
                                        string? perLinePrefix = null;
                                        if ((firstSepColon || firstSepAt) && sections.Count >= 2)
                                        {
                                            // ~:; or ~@; means first section is per-line-prefix
                                            perLinePrefix = prefixStr;
                                        }
                                        // Nested in a block that is buffering its conditional
                                        // newlines: they are recorded as positions in that block's
                                        // writer, so this block writes there too (after the text
                                        // staged so far), rather than into a writer of its own whose
                                        // positions would not match the buffer they are applied to.
                                        bool sharedWriter = _pprintActive && _pprintBuffering
                                            && _pprintStream is System.IO.StringWriter;
                                        if (sharedWriter)
                                            PprintStageFlush(sb);
                                        // Nested in another block: the column tracking has not seen
                                        // the text this body has staged in SB yet, nor this prefix.
                                        // Count both, so the block starts after its prefix and its
                                        // per-line prefix sits where it was printed. A staged
                                        // newline settles the column outright.
                                        if (_pprintActive)
                                        {
                                            int staged = sb.Length;
                                            int nl = staged - 1;
                                            while (nl >= 0 && sb[nl] != '\n') nl--;
                                            if (nl >= 0) _pprintColumn = staged - nl - 1;
                                            else _pprintColumn += staged;
                                            PprintTrackWrite(prefixStr);
                                        }
                                        // Use a real StringWriter so XP buffering works
                                        var blockWriter = sharedWriter
                                            ? (System.IO.StringWriter)_pprintStream!
                                            : new System.IO.StringWriter();
                                        blockWriter.Write(prefixStr);
                                        // Compute column offset from outer sb context
                                        int outerCol = 0;
                                        bool outerNewline = false;
                                        for (int k = sb.Length - 1; k >= 0; k--)
                                        {
                                            if (sb[k] == '\n') { outerNewline = true; break; }
                                            outerCol++;
                                        }
                                        // Outside any logical block, the line may have begun on
                                        // the destination before this FORMAT: the block starts
                                        // after that text, and its continuation lines line up
                                        // there.
                                        if (!outerNewline && !_pprintActive) outerCol += FmtCoreInitialColumn();
                                        // Where the block's writer content starts, for ~T in its body.
                                        // Inside an enclosing FORMAT block, count what that one has
                                        // printed and staged too.
                                        bool haveStartCol = TryPrettyColumn(sb, out int blockStartCol);
                                        Runtime.PprintStartBlock(blockWriter, prefixStr.Length, perLinePrefix, outerCol);
                                        if (suffixStr.Length > 0)
                                            Runtime.PprintSetBlockSuffix(suffixStr.Length);
                                        if (!sharedWriter)
                                            (_fmtBlockStartCol ??= new())[blockWriter] =
                                                haveStartCol ? blockStartCol : _pprintBlockColumn - prefixStr.Length;
                                        bool savedToPretty = _fmtToPretty;
                                        try
                                        {
                                            int bodyArgIdx = 0;
                                            string effectiveBody = (closedAt && closedColon)
                                                ? InsertFillNewlinesInBody(body) : body;
                                            string formatted;
                                            _fmtToPretty = true;
                                            bool blockEscaped = false;
                                            try { formatted = FormatString(effectiveBody, bodyArgs, ref bodyArgIdx); }
                                            // ~^ inside the block ends the block, which still prints its suffix.
                                            catch (FormatUpAndOutException ex) { formatted = ex.PartialOutput; blockEscaped = true; }
                                            finally { _fmtToPretty = savedToPretty; }
                                            blockWriter.Write(formatted);
                                            PprintTrackWrite(formatted);
                                            if (dottedTail != null && !blockEscaped)
                                            {
                                                string dt = " . " + FormatObject(dottedTail, false);
                                                blockWriter.Write(dt);
                                                PprintTrackWrite(dt);
                                            }
                                        }
                                        finally
                                        {
                                            if (!sharedWriter) _fmtBlockStartCol?.Remove(blockWriter);
                                            Runtime.PprintEndBlock();
                                        }
                                        if (sharedWriter)
                                        {
                                            blockWriter.Write(suffixStr);
                                            PprintTrackWrite(suffixStr);
                                        }
                                        else
                                        {
                                            sb.Append(blockWriter.ToString());
                                            sb.Append(suffixStr);
                                        }
                                    }
                                    else
                                    {
                                        sb.Append(prefixStr);
                                        int bodyArgIdx = 0;
                                        string formatted;
                                        bool blockEscaped = false;
                                        // ~^ inside the block ends the block, which still prints its suffix.
                                        try { formatted = FormatString(body, bodyArgs, ref bodyArgIdx); }
                                        catch (FormatUpAndOutException ex) { formatted = ex.PartialOutput; blockEscaped = true; }
                                        sb.Append(formatted);
                                        if (dottedTail != null && !blockEscaped)
                                            sb.Append(" . " + FormatObject(dottedTail, false));
                                        sb.Append(suffixStr);
                                    }
                                    }
                                }
                                catch (FormatUpAndOutException ex)
                                {
                                    sb.Append(ex.PartialOutput);
                                }
                                finally
                                {
                                    if (levelPushed)
                                        DynamicBindings.Pop(Startup.Sym("*%PPRINT-LEVEL*"));
                                    if (circleSetup)
                                        Runtime.PprintCircleEnd();
                                }
                            }
                            break;
                        }

                        // CLHS 22.3.6.1: ~I, ~_, ~W, ~:T inside justify body is an error
                        foreach (var sec in sections)
                        {
                            if (ContainsPrettyPrintDirective(sec))
                                throw new LispErrorException(new LispError(
                                    "FORMAT: ~I, ~_, ~W, and ~:T are not allowed inside ~<...~> justification"));
                        }

                        // Justification directive ~mincol,colinc,minpad,padchar<...~>
                        int jMincol = GetIntParam(0) ?? 0;
                        int jColinc = GetIntParam(1) ?? 1;
                        if (jColinc <= 0) jColinc = 1;
                        int jMinpad = GetIntParam(2) ?? 0;
                        char jPadchar = GetCharParam(3, ' ');

                        // Determine if first section is an overflow prefix (first ~; was ~:;)
                        bool hasOverflowPrefix = firstSepColon && sections.Count > 1;
                        string? overflowPrefix = null;
                        int overflowSpare = 0;      // spare chars parameter (default 0)
                        int overflowLineWidth = 72;  // line width parameter (default 72)
                        List<string> contentSections;

                        if (hasOverflowPrefix)
                        {
                            overflowPrefix = sections[0];
                            contentSections = sections.GetRange(1, sections.Count - 1);
                            // Parse ~spare,linewidth:; parameters
                            if (firstSepParams != null)
                            {
                                var parts = firstSepParams.Split(',');
                                if (parts.Length > 0 && parts[0].Length > 0 && int.TryParse(parts[0], System.Globalization.NumberStyles.Integer, System.Globalization.CultureInfo.InvariantCulture, out int sp))
                                    overflowSpare = sp;
                                if (parts.Length > 1 && parts[1].Length > 0 && int.TryParse(parts[1], System.Globalization.NumberStyles.Integer, System.Globalization.CultureInfo.InvariantCulture, out int lw))
                                    overflowLineWidth = lw;
                            }
                        }
                        else
                        {
                            contentSections = new List<string>(sections);
                        }

                        // Format each section, handling ~^ (up-and-out)
                        var formattedSections = new List<string>();
                        int localArgIdx = argIdx;
                        string? overflowPrefixFormatted = null;
                        var segSuspended = PprintSuspend();
                        try
                        {
                        if (hasOverflowPrefix && overflowPrefix != null)
                        {
                            int prefixArgIdx = 0;
                            try
                            {
                                overflowPrefixFormatted = FormatString(
                                    overflowPrefix, args.SubArray(localArgIdx), ref prefixArgIdx, true);
                            }
                            catch (FormatUpAndOutException) { overflowPrefixFormatted = ""; }
                            localArgIdx += prefixArgIdx;
                        }
                        foreach (var sec in contentSections)
                        {
                            try
                            {
                                int secArgIdx = 0;
                                string formatted = FormatString(sec, args.SubArray(localArgIdx), ref secArgIdx, true);
                                formattedSections.Add(formatted);
                                localArgIdx += secArgIdx;
                            }
                            catch (FormatUpAndOutException)
                            {
                                // ~^ causes up-and-out: discard this section and stop processing further sections
                                break;
                            }
                        }
                        }
                        finally { PprintResume(segSuspended); }
                        argIdx = localArgIdx;

                        // Calculate justification
                        int numSeg = formattedSections.Count;
                        int contentLen = 0;
                        foreach (var fs in formattedSections) contentLen += fs.Length;

                        // Number of padding slots where minpad applies
                        // minpad only applies to inter-segment gaps (and colon/at-sign extra slots)
                        int numSlots;
                        int minpadSlots; // slots where minpad applies
                        if (numSeg == 0)
                        {
                            numSlots = 1;
                            minpadSlots = 0;
                        }
                        else if (numSeg == 1 && !colonMod && !atMod)
                        {
                            // Single segment, no modifiers: pad on the left, no minpad
                            numSlots = 1;
                            minpadSlots = 0;
                        }
                        else
                        {
                            numSlots = numSeg - 1;
                            if (colonMod) numSlots++;
                            if (atMod) numSlots++;
                            if (numSlots == 0) numSlots = 1;
                            minpadSlots = numSlots;
                        }

                        // Total minimum padding from minpad
                        int totalMinPad = jMinpad * minpadSlots;

                        // Calculate total width: mincol + k*colinc such that width >= contentLen + totalMinPad
                        int totalWidth = jMincol;
                        int needed = contentLen + totalMinPad;
                        while (totalWidth < needed) totalWidth += jColinc;

                        int totalPadding = totalWidth - contentLen;

                        // Distribute padding across slots
                        int padPerSlot = numSlots > 0 ? totalPadding / numSlots : 0;
                        int extraPad = numSlots > 0 ? totalPadding % numSlots : 0;

                        // Build per-slot padding array. Extra goes to rightmost slots.
                        int[] pads = new int[numSlots];
                        for (int si = 0; si < numSlots; si++)
                            pads[si] = padPerSlot;
                        // Distribute extra from the right
                        for (int si = numSlots - 1; si >= 0 && extraPad > 0; si--)
                        {
                            pads[si]++;
                            extraPad--;
                        }

                        // Build the justified string
                        var justSb = new System.Text.StringBuilder();

                        if (numSeg == 0)
                        {
                            // No content segments, just padding
                            justSb.Append(jPadchar, totalPadding);
                        }
                        else if (numSeg == 1 && !colonMod && !atMod)
                        {
                            // Single segment, no modifiers: left-pad then content
                            justSb.Append(jPadchar, pads[0]);
                            justSb.Append(formattedSections[0]);
                        }
                        else
                        {
                            int slotIdx = 0;
                            if (colonMod)
                            {
                                justSb.Append(jPadchar, pads[slotIdx++]);
                            }
                            for (int si = 0; si < numSeg; si++)
                            {
                                justSb.Append(formattedSections[si]);
                                if (si < numSeg - 1 && slotIdx < numSlots)
                                {
                                    justSb.Append(jPadchar, pads[slotIdx++]);
                                }
                            }
                            if (atMod && slotIdx < numSlots)
                            {
                                justSb.Append(jPadchar, pads[slotIdx++]);
                            }
                        }

                        // Handle overflow prefix: if first ~; was ~:;, check whether
                        // the justified text fits on the current line
                        if (hasOverflowPrefix && overflowPrefixFormatted != null)
                        {
                            // Compute current column position: count chars since last newline in sb
                            int curCol = ColumnAfter(sb);
                            int resultWidth = justSb.Length;
                            // Overflow if: curCol + resultWidth + spare > lineWidth
                            if (curCol + resultWidth + overflowSpare > overflowLineWidth)
                                sb.Append(overflowPrefixFormatted);
                        }

                        sb.Append(justSb);
                        break;
                    }
                    case '^': // up-and-out
                    {
                        if (atMod)
                            throw new LispErrorException(new LispProgramError(
                                "FORMAT: the @ modifier is not allowed with ~^"));
                        if (colonMod && !_inColonIteration)
                            throw new LispErrorException(new LispProgramError(
                                "FORMAT: ~:^ may only be used inside ~:{ or ~:@{"));
                        // Resolve parameters for ~^ condition check
                        // Parameters were already resolved above into resolvedParams
                        // When V consumes nil, the parameter is null and should be
                        // treated as omitted, reducing the effective parameter count.
                        bool shouldEscape = false;

                        // Positional, as SBCL: an omitted parameter (or a V that took NIL) keeps its
                        // place, so ~,0^ is two parameters whose first is missing, not one.
                        object?[] pos = new object?[3];
                        for (int pi = 0; pi < resolvedParams.Length && pi < 3; pi++)
                        {
                            if (resolvedParams[pi] is int iv2) pos[pi] = iv2;
                            else if (resolvedParams[pi] is char cv2) pos[pi] = (int)cv2;
                            else if (resolvedParams[pi] is Bignum bv2) pos[pi] = bv2;
                            else if (resolvedParams[pi] != null) pos[pi] = 0;
                        }

                        if (pos[2] != null)
                        {
                            // 3 params: escape if p1 <= p2 && p2 <= p3
                            shouldEscape = pos[0] != null && pos[1] != null
                                        && EscapeParamLessOrEqual(pos[0]!, pos[1]!)
                                        && EscapeParamLessOrEqual(pos[1]!, pos[2]!);
                        }
                        else if (pos[1] != null)
                        {
                            // 2 params: escape if n == m
                            shouldEscape = pos[0] != null && EscapeParamsEqual(pos[0]!, pos[1]!);
                        }
                        else if (pos[0] != null)
                        {
                            // 1 param: escape if n == 0
                            shouldEscape = EscapeParamIsZero(pos[0]!);
                        }
                        else
                        {
                            // No params: ~^ escapes if no more args; ~:^ escapes if last sublist
                            shouldEscape = colonMod ? _isLastSublist : (argIdx >= args.Length);
                        }

                        if (shouldEscape)
                        {
                            if (colonMod)
                                throw FormatColonUpAndOutException.GetInstance(sb.ToString());
                            if (_fmtEscapeReturnDepth == _fmtCoreDepth)
                            {
                                // The iteration that runs this frame takes the text so far.
                                _fmtEscapeFired = true;
                                return sb.ToString();
                            }
                            throw FormatUpAndOutException.GetInstance(sb.ToString());
                        }
                        break;
                    }
                    case '/': // call function ~/name/
                    {
                        // Parse function name: everything up to the next '/'
                        int slashStart = i;
                        while (i < template.Length && template[i] != '/') i++;
                        string funcName = template[slashStart..i];
                        if (i >= template.Length)
                            throw new LispErrorException(new LispProgramError(
                                "FORMAT: ~/ has no closing slash"));
                        i++; // skip closing '/'

                        // Get the argument: running out is an error, as for ~A
                        if (argIdx >= args.Length) MissingFormatArg('/');
                        var slashArg = args[argIdx++];

                        // Look up the function - handle package prefix
                        Symbol? slashSym = null;
                        string upperName = CharCase.SimpleUpper(funcName);
                        int colonPos = upperName.IndexOf(':');
                        if (colonPos >= 0)
                        {
                            string pkgName = upperName[..colonPos];
                            string symName = upperName[(colonPos + 1)..].TrimStart(':');
                            var pkg = Package.FindPackage(pkgName);
                            if (pkg != null)
                                slashSym = pkg.FindSymbol(symName).symbol;
                        }
                        else
                        {
                            // Try CL package first, then CL-USER
                            slashSym = Startup.CL.FindSymbol(upperName).symbol;
                            if (slashSym == null)
                            {
                                var clUser = Package.FindPackage("CL-USER") ?? Package.FindPackage("COMMON-LISP-USER");
                                if (clUser != null)
                                    slashSym = clUser.FindSymbol(upperName).symbol;
                            }
                        }

                        var slashFunc = slashSym?.Function as LispFunction;
                        // A name that is no function is an error, not a directive that prints
                        // nothing: it would hide a misspelt name.
                        if (slashFunc == null)
                        {
                            Symbol named;
                            if (slashSym != null) named = slashSym;
                            else
                            {
                                var namePkg = colonPos >= 0 ? Package.FindPackage(upperName[..colonPos]) : null;
                                named = (namePkg ?? Package.FindPackage("CL-USER") ?? Startup.CL)
                                    .Intern(colonPos >= 0 && namePkg != null
                                        ? upperName[(colonPos + 1)..].TrimStart(':') : upperName).symbol;
                            }
                            throw new LispErrorException(new LispUndefinedFunction(named));
                        }
                        if (slashFunc != null)
                        {
                            // Keep a buffering block's section positions in its XP buffer.
                            bool sharedSlashWriter = _pprintActive && _pprintBuffering
                                && _pprintStream is System.IO.StringWriter;
                            System.IO.StringWriter? sw = null;
                            LispOutputStream stream;
                            if (sharedSlashWriter)
                            {
                                PprintStageFlush(sb);
                                stream = new LispOutputStream(_pprintStream!);
                            }
                            else
                            {
                                sw = new System.IO.StringWriter();
                                // The function's stream begins at the column FORMAT has reached, so
                                // a logical block it opens (and ~T in it) count the text before it.
                                stream = new LispStringOutputStream(sw) { StartColumn = ColumnAfter(sb) };
                            }

                            // Build args: (stream arg colonp atp &rest params)
                            var callArgs = new List<LispObject>();
                            callArgs.Add(stream);
                            callArgs.Add(slashArg);
                            callArgs.Add(colonMod ? (LispObject)T.Instance : Nil.Instance);
                            callArgs.Add(atMod ? (LispObject)T.Instance : Nil.Instance);
                            for (int pi = 0; pi < resolvedParams.Length; pi++)
                            {
                                var p = resolvedParams[pi];
                                if (pi < rawVParams.Length && rawVParams[pi] is { } rawV) callArgs.Add(rawV);
                                else if (p is int iv) callArgs.Add(Fixnum.Make(iv));
                                else if (p is char cv) callArgs.Add(LispChar.Make(cv));
                                else callArgs.Add(Nil.Instance);
                            }

                            PprintPushStaged(sb);
                            if (sw != null) PprintPushStaged(sw.GetStringBuilder());
                            try { slashFunc.Invoke(callArgs.ToArray()); }
                            finally
                            {
                                if (sw != null) PprintPopStaged(sw.GetStringBuilder());
                                PprintPopStaged(sb);
                            }
                            if (sw != null) sb.Append(sw.ToString());
                        }
                        break;
                    }
                    case '|': // page (form-feed)
                    {
                        int count = prefixParam ?? 1;
                        for (int j = 0; j < count; j++)
                            sb.Append('\f');
                        break;
                    }
                    case '\n': // ~<newline>: CLHS 22.3.9.2
                    {
                        if (atMod)
                        {
                            // ~@<newline>: output newline, skip following whitespace
                            sb.Append('\n');
                            while (i < template.Length && (template[i] == ' ' || template[i] == '\t'))
                                i++;
                        }
                        else if (colonMod)
                        {
                            // ~:<newline>: skip newline only, keep following whitespace
                        }
                        else
                        {
                            // ~<newline>: skip newline and following whitespace
                            while (i < template.Length && (template[i] == ' ' || template[i] == '\t'))
                                i++;
                        }
                        break;
                    }
                    case '_': // pprint-newline
                    {
                        var ppVal = DynamicBindings.TryGet(PrintSyms.Pretty, out var ppv3) ? ppv3 : PrintSyms.Pretty.Value;
                        if (ppVal is not Nil && _pprintActive && !Runtime.PprintDestIsForeignWrapper(_fmtDestObj))
                        {
                            // Flush sb to the pprint stream so _pprintColumn is accurate
                            if (_pprintStream != null) PprintFlushStagedOuter();
                            if (_pprintStream != null && sb.Length > 0)
                            {
                                var flushed = sb.ToString();
                                _pprintStream.Write(flushed);
                                PprintTrackWrite(flushed);
                                sb.Clear();
                            }

                            if (colonMod && atMod)
                            {
                                // ~:@_ = mandatory newline
                                if (_pprintStream != null)
                                    PprintMandatoryNewline(_pprintStream);
                                else
                                {
                                    sb.Append('\n');
                                    if (_pprintIndent > 0)
                                        sb.Append(' ', _pprintIndent);
                                    _pprintColumn = _pprintIndent;
                                }
                            }
                            else if (atMod)
                            {
                                // ~@_ = miser newline
                                if (_pprintStream != null)
                                    PprintConditionalNewline(_pprintStream, "MISER");
                            }
                            else
                            {
                                // ~:_ = fill, ~_ = linear
                                if (_pprintStream != null)
                                {
                                    string kind = colonMod ? "FILL" : "LINEAR";
                                    PprintConditionalNewline(_pprintStream, kind);
                                }
                            }
                        }
                        break;
                    }
                    case 'I': // pprint-indent
                    {
                        var ppVal2 = DynamicBindings.TryGet(PrintSyms.Pretty, out var ppv4) ? ppv4 : PrintSyms.Pretty.Value;
                        if (ppVal2 is not Nil && !Runtime.PprintDestIsForeignWrapper(_fmtDestObj))
                        {
                            // Flush sb to the pprint stream so _pprintColumn is accurate
                            if (_pprintActive && _pprintStream != null) PprintFlushStagedOuter();
                            if (_pprintActive && _pprintStream != null && sb.Length > 0)
                            {
                                var flushed = sb.ToString();
                                _pprintStream.Write(flushed);
                                PprintTrackWrite(flushed);
                                sb.Clear();
                            }
                            else if (_pprintActive && _pprintStream == null)
                            {
                                // Format-only logical block: sync column from sb content
                                int lastNl = -1;
                                for (int j = sb.Length - 1; j >= 0; j--)
                                    if (sb[j] == '\n') { lastNl = j; break; }
                                int curCol = sb.Length - lastNl - 1;
                                _pprintColumn = curCol;
                            }

                            int indN = GetIntParam(0) ?? 0;
                            if (colonMod)
                            {
                                // ~n:I = (pprint-indent :current n)
                                Runtime.PprintSetIndent("CURRENT", indN);
                            }
                            else
                            {
                                // ~nI = (pprint-indent :block n)
                                Runtime.PprintSetIndent("BLOCK", indN);
                            }
                        }
                        break;
                    }
                    case 'W': // write: print arg using current print settings
                    {
                        if (argIdx >= args.Length)
                            MissingFormatArg(directive);
                        var obj = args[argIdx++];
                        bool integrateW = resolvedParams.Length == 0 && PprintIntegrateFormat(sb);
                        bool savedIntW = _pprintIntegrate;
                        if (integrateW) _pprintIntegrate = true;
                        // ~:W binds *print-pretty* to true; ~@W binds *print-level* and
                        // *print-length* to NIL (CLHS 22.3.7.1).
                                                if (colonMod) { DynamicBindings.Push(PrintSyms.Pretty, T.Instance); }
                        if (atMod)
                        {
                            DynamicBindings.Push(PrintSyms.Level, Nil.Instance);
                            DynamicBindings.Push(PrintSyms.Length, Nil.Instance);
                        }
                        try { sb.Append(FormatTopStaged(obj, GetPrintEscapePublic(), sb)); }
                        finally
                        {
                            _pprintIntegrate = savedIntW;
                            if (atMod)
                            {
                                DynamicBindings.Pop(PrintSyms.Length);
                                DynamicBindings.Pop(PrintSyms.Level);
                            }
                            if (colonMod) DynamicBindings.Pop(PrintSyms.Pretty);
                        }
                        break;
                    }
                    default:
                        // CLHS 22.3: an unrecognised directive is an error. Echoing it
                        // back let a typo pass for output.
                        throw new LispErrorException(new LispProgramError(
                            $"FORMAT: unknown directive ~{directive}"));
                }
            }
            else
            {
                // A literal newline in the control string is a newline of the block, as ~% is.
                if (template[i] == '\n') AppendNewlineInBlock(sb);
                else sb.Append(template[i]);
                i++;
            }
        }
        return sb.ToString();
    }

    private static List<string> ParseJustificationSections(string template, ref int pos)
    {
        return ParseJustificationSections(template, ref pos, out _, out _, out _, out _, out _);
    }

    /// <summary>
    /// Insert ~:_ (FILL conditional newline) after each group of literal blanks
    /// in a format body string. Used by ~:@> to implement paragraph filling.
    /// Blanks inside ~...~ directives are not affected.
    /// </summary>
    private static string InsertFillNewlinesInBody(string body)
    {
        var result = new System.Text.StringBuilder(body.Length + 20);
        int i = 0;
        while (i < body.Length)
        {
            if (body[i] == '~')
            {
                // Copy the entire format directive (skip blanks inside directives)
                result.Append('~');
                i++;
                // Handle ~<newline>: skip newline and following whitespace
                if (i < body.Length && body[i] == '\n')
                {
                    result.Append(body[i++]);
                    // Skip following whitespace (part of the ~<newline> directive)
                    while (i < body.Length && (body[i] == ' ' || body[i] == '\t'))
                    {
                        result.Append(body[i++]);
                    }
                    continue;
                }
                // Skip params, colon, at
                while (i < body.Length)
                {
                    char dc = body[i];
                    if (dc == ',' || dc == '#' || dc == 'v' || dc == 'V' || dc == '\'' ||
                        (dc >= '0' && dc <= '9') || dc == '+' || dc == '-')
                    {
                        result.Append(dc);
                        i++;
                        if (dc == '\'' && i < body.Length)
                        {
                            result.Append(body[i++]);
                        }
                    }
                    else if (dc == ':' || dc == '@')
                    {
                        result.Append(dc);
                        i++;
                    }
                    else
                    {
                        // This is the directive character
                        result.Append(dc);
                        i++;
                        break;
                    }
                }
            }
            else if (body[i] == ' ' || body[i] == '\t')
            {
                // Literal blank group: copy blanks, then insert ~:_
                while (i < body.Length && (body[i] == ' ' || body[i] == '\t'))
                {
                    result.Append(body[i++]);
                }
                result.Append("~:_");
            }
            else
            {
                result.Append(body[i++]);
            }
        }
        return result.ToString();
    }

    /// <summary>
    /// Parse sections within ~&lt;...~&gt;. Sections are separated by ~; or ~:;.
    /// Returns section strings, plus metadata about the first separator and closing directive.
    /// </summary>
    private static List<string> ParseJustificationSections(string template, ref int pos,
        out bool firstSepIsColon, out string? firstSepParams, out bool closedWithColon, out bool closedWithAt,
        out bool firstSepIsAt)
    {
        var sections = new List<string>();
        var current = new System.Text.StringBuilder();
        firstSepIsColon = false;
        firstSepParams = null;
        closedWithColon = false;
        closedWithAt = false;
        firstSepIsAt = false;
        int depth = 1;
        // Nesting of ~[ ~] / ~{ ~} / ~( ~) inside this ~<...~>. Their own ~; / ~:;
        // separators must NOT be treated as this justification block's section
        // separators.
        int condDepth = 0;
        bool isFirstSep = true;
        while (pos < template.Length && depth > 0)
        {
            if (template[pos] == '~' && pos + 1 < template.Length)
            {
                int start = pos;
                pos++;
                // skip numeric prefix and comma-separated params (including 'char params)
                int paramStart = pos;
                while (pos < template.Length && (char.IsDigit(template[pos]) || template[pos] == ',' || template[pos] == '-'))
                    pos++;
                // Also handle 'char params embedded in the prefix
                // Re-scan properly: go back and scan prefix params
                pos = paramStart;
                while (pos < template.Length)
                {
                    if (char.IsDigit(template[pos]) || template[pos] == '-')
                    {
                        if (template[pos] == '-') pos++; // consume minus sign
                        while (pos < template.Length && char.IsDigit(template[pos])) pos++;
                    }
                    else if (template[pos] == '\'' && pos + 1 < template.Length)
                    {
                        pos += 2; // skip 'char
                    }
                    else if (template[pos] == ',')
                    {
                        pos++; // skip comma separator
                    }
                    else if (template[pos] == 'V' || template[pos] == 'v' || template[pos] == '#')
                    {
                        pos++;
                    }
                    else
                    {
                        break;
                    }
                }
                string paramStr = template[paramStart..pos];
                // skip modifiers
                bool hasColon = false;
                bool hasAt = false;
                while (pos < template.Length && (template[pos] == ':' || template[pos] == '@'))
                {
                    if (template[pos] == ':') hasColon = true;
                    if (template[pos] == '@') hasAt = true;
                    pos++;
                }
                if (pos >= template.Length) break;
                char d = CharCase.AsciiUpper(template[pos]);
                pos++;
                if (d == '>' && depth == 1)
                {
                    if (hasAt && !hasColon)
                        BadFormatDirective('>', "the at-sign modifier is not allowed in the close directive");
                    depth--;
                    closedWithColon = hasColon;
                    closedWithAt = hasAt;
                    sections.Add(current.ToString());
                    break;
                }
                else if (d == '>')
                {
                    depth--;
                    current.Append(template[start..pos]);
                }
                else if (d == '<')
                {
                    depth++;
                    current.Append(template[start..pos]);
                }
                else if ((d == '[' || d == '{' || d == '(') )
                {
                    condDepth++;
                    current.Append(template[start..pos]);
                }
                else if ((d == ']' || d == '}' || d == ')'))
                {
                    condDepth = Math.Max(0, condDepth - 1);
                    current.Append(template[start..pos]);
                }
                else if (d == ';' && depth == 1 && condDepth == 0)
                {
                    // ~; or ~:; separator at this justification block's top level
                    // (not one belonging to a nested ~[...~] / ~{...~}).
                    if (isFirstSep)
                    {
                        firstSepIsColon = hasColon;
                        firstSepIsAt = hasAt;
                        firstSepParams = paramStr.Length > 0 ? paramStr : null;
                        isFirstSep = false;
                    }
                    sections.Add(current.ToString());
                    current.Clear();
                }
                else
                {
                    current.Append(template[start..pos]);
                }
            }
            else
            {
                current.Append(template[pos]);
                pos++;
            }
        }
        if (depth > 0) throw FormatUnclosed('<', '>');
        return sections;
    }

    private static int CountFormatArgs(string fmt)
    {
        int count = 0;
        for (int j = 0; j < fmt.Length - 1; j++)
        {
            if (fmt[j] == '~')
            {
                j++;
                while (j < fmt.Length && (char.IsDigit(fmt[j]) || fmt[j] == ',' || fmt[j] == '\'' || fmt[j] == ':' || fmt[j] == '@')) j++;
                if (j < fmt.Length)
                {
                    char d = CharCase.AsciiUpper(fmt[j]);
                    if (d is 'A' or 'S' or 'D' or 'B' or 'O' or 'X' or 'R' or 'F' or 'C' or 'W')
                        count++;
                }
            }
        }
        return count;
    }

    private static LispErrorException FormatUnclosed(char open, char close) =>
        new LispErrorException(new LispProgramError($"FORMAT: no matching ~{close} for ~{open}"));

    private static string ParseCaseBody(string template, ref int pos)
    {
        var body = new System.Text.StringBuilder();
        int depth = 1;
        while (pos < template.Length && depth > 0)
        {
            if (template[pos] == '~' && pos + 1 < template.Length)
            {
                int start = pos;
                pos++;
                SkipDirectivePrefix(template, ref pos, out _);
                if (pos >= template.Length) break;
                char d = CharCase.AsciiUpper(template[pos]);
                pos++;
                if (d == ')')
                {
                    depth--;
                    if (depth == 0) break;
                    body.Append(template[start..pos]);
                }
                else if (d == '(')
                {
                    depth++;
                    body.Append(template[start..pos]);
                }
                else
                {
                    body.Append(template[start..pos]);
                }
            }
            else
            {
                body.Append(template[pos]);
                pos++;
            }
        }
        if (depth > 0) throw FormatUnclosed('(', ')');
        return body.ToString();
    }

    /// <summary>
    /// Step over a directive's prefix parameters and modifiers, leaving POS on the
    /// directive character itself. HASCOLON reports a : modifier.
    ///
    /// A scanner that looks for the end of a block has to agree with the real
    /// parser about where each directive ends, or it mistakes a directive
    /// character for a block delimiter. Skipping only digits is not enough: a
    /// prefix parameter is also # (argument count), v (take it from an argument),
    /// 'c (a character), a sign, or several of those separated by commas -- and
    /// ~#[ is common enough that missing it made every ~[ nested in a conditional
    /// close the outer one instead of itself.
    /// </summary>
    private static void SkipDirectivePrefix(string template, ref int pos, out bool hasColon)
    {
        hasColon = false;
        while (pos < template.Length)
        {
            char ch = template[pos];
            if (ch == ':') { hasColon = true; pos++; }
            else if (char.IsDigit(ch) || ch == ',' || ch == '-' || ch == '+' ||
                     ch == 'v' || ch == 'V' || ch == '#' || ch == '@')
                pos++;
            else if (ch == '\'' && pos + 1 < template.Length)
                pos += 2; // 'c -- the character itself may be any directive character
            else
                break;
        }
    }

    private static (List<string> clauses, bool hasDefault) ParseConditionalClauses(string template, ref int pos)
    {
        var clauses = new List<string>();
        var current = new System.Text.StringBuilder();
        int depth = 1;
        int otherDepth = 0; // track ~< ~> and ~( ~) nesting
        bool lastSepWasColon = false; // tracks if last ~; was ~:;
        while (pos < template.Length && depth > 0)
        {
            if (template[pos] == '~' && pos + 1 < template.Length)
            {
                int start = pos;
                pos++;
                SkipDirectivePrefix(template, ref pos, out bool hasColonMod);
                if (pos >= template.Length) break;
                char d = CharCase.AsciiUpper(template[pos]);
                pos++;
                if (d == ']' && otherDepth == 0)
                {
                    depth--;
                    if (depth == 0) { clauses.Add(current.ToString()); break; }
                    current.Append(template[start..pos]);
                }
                else if (d == '[' && otherDepth == 0)
                {
                    depth++;
                    current.Append(template[start..pos]);
                }
                else if (d == '<' || d == '(')
                {
                    otherDepth++;
                    current.Append(template[start..pos]);
                }
                else if (d == '>' || d == ')')
                {
                    otherDepth = Math.Max(0, otherDepth - 1);
                    current.Append(template[start..pos]);
                }
                else if (d == ';' && depth == 1 && otherDepth == 0)
                {
                    clauses.Add(current.ToString());
                    current.Clear();
                    lastSepWasColon = hasColonMod;
                }
                else
                {
                    current.Append(template[start..pos]);
                }
            }
            else
            {
                current.Append(template[pos]);
                pos++;
            }
        }
        if (depth > 0) throw FormatUnclosed('[', ']');
        return (clauses, lastSepWasColon);
    }



    /// <summary>
    /// CLHS 22.3.6.1: ~I, ~_, ~W, ~:T, and ~<...~:> cannot coexist with ~<...~:;...~>
    /// (justify with overflow) in the same format string. Check for this conflict and signal an error.
    /// </summary>
    private static void ValidateJustifyPrettyPrintConflict(string template)
    {
        bool hasJustifyWithOverflow = false;
        bool hasPPDirective = false;
        bool hasLogicalBlock = false;
        int depth = 0; // nesting depth of ~< ~>
        // Nesting depth of ~[ ~] / ~{ ~} / ~( ~), whose own ~:; / ~; separators must
        // NOT be mistaken for a justification overflow ~:;. Only a ~:; sitting
        // DIRECTLY inside a ~<...~> (these counters all 0) is the justify-overflow one.
        int condDepth = 0;
        for (int ci = 0; ci < template.Length; ci++)
        {
            if (template[ci] != '~' || ci + 1 >= template.Length) continue;
            int di = ci + 1;
            // Skip params
            while (di < template.Length && (char.IsDigit(template[di]) || template[di] == ','
                || template[di] == 'V' || template[di] == 'v' || template[di] == '#'
                || template[di] == '\'' || template[di] == '+' || template[di] == '-'))
            {
                if (template[di] == '\'' && di + 1 < template.Length) di += 2; else di++;
            }
            bool hasColon = false;
            while (di < template.Length && (template[di] == ':' || template[di] == '@'))
            {
                if (template[di] == ':') hasColon = true;
                di++;
            }
            if (di >= template.Length) break;
            char dc = CharCase.AsciiUpper(template[di]);
            ci = di; // advance past this directive
            if (dc == '<') depth++;
            else if (dc == '>')
            {
                depth = Math.Max(0, depth - 1);
                // ~:> at depth 0 means a logical block was closed
                if (hasColon) hasLogicalBlock = true;
            }
            else if (dc == '[' || dc == '{' || dc == '(') condDepth++;
            else if (dc == ']' || dc == '}' || dc == ')') condDepth = Math.Max(0, condDepth - 1);
            else if (dc == ';' && depth == 1 && condDepth == 0 && hasColon)
            {
                // ~:; sitting DIRECTLY in a top-level ~<...~> means justify with overflow.
                // A ~:; inside a nested ~[...~] / ~{...~} is that block's own separator.
                hasJustifyWithOverflow = true;
            }
            else if (depth == 0 && (dc == 'I' || dc == '_' || dc == 'W' || (dc == 'T' && hasColon)))
            {
                hasPPDirective = true;
            }
        }
        if (hasJustifyWithOverflow && (hasPPDirective || hasLogicalBlock))
            throw new LispErrorException(new LispError(
                "FORMAT: ~I, ~_, ~W, ~:T, and ~<...~:> cannot be used in the same format string as ~<...~:;...~>"));
    }

    /// <summary>
    /// Check if a string contains format directives (any ~ followed by a directive char).
    /// Used to validate that ~<...~:> prefix/suffix segments are plain strings.
    /// </summary>
    private static bool ContainsFormatDirective(string s)
    {
        for (int ci = 0; ci < s.Length - 1; ci++)
        {
            if (s[ci] == '~')
            {
                // Skip past parameters, modifiers to find directive char
                int di = ci + 1;
                // Skip whitespace/newline (which would be ~\n directive)
                if (di < s.Length && (s[di] == '\n' || s[di] == '\r'))
                    return true;
                // Skip numeric params, commas, V, #, '
                while (di < s.Length && (char.IsDigit(s[di]) || s[di] == ',' || s[di] == 'V' || s[di] == 'v'
                    || s[di] == '#' || s[di] == '\'' || s[di] == '+' || s[di] == '-'))
                {
                    if (s[di] == '\'' && di + 1 < s.Length) di += 2; else di++;
                }
                // Skip modifiers : @
                while (di < s.Length && (s[di] == ':' || s[di] == '@')) di++;
                // Now at directive char: any valid directive means this has format content
                if (di < s.Length)
                    return true;
            }
        }
        return false;
    }

    /// <summary>
    /// Check if a format string contains any of the specified directives.
    /// Used to validate ~I, ~_ are not in justify body per CLHS 22.3.6.1.
    /// </summary>
    private static bool ContainsPrettyPrintDirective(string s)
    {
        int depth = 0;
        for (int ci = 0; ci < s.Length - 1; ci++)
        {
            if (s[ci] == '~')
            {
                int di = ci + 1;
                // Skip numeric params, commas, V, #, '
                while (di < s.Length && (char.IsDigit(s[di]) || s[di] == ',' || s[di] == 'V' || s[di] == 'v'
                    || s[di] == '#' || s[di] == '\'' || s[di] == '+' || s[di] == '-'))
                {
                    if (s[di] == '\'' && di + 1 < s.Length) di += 2; else di++;
                }
                // Check for modifiers : @
                bool hasColon = false;
                while (di < s.Length && (s[di] == ':' || s[di] == '@'))
                {
                    if (s[di] == ':') hasColon = true;
                    di++;
                }
                if (di < s.Length)
                {
                    char dc = CharCase.AsciiUpper(s[di]);
                    if (dc == '<') depth++;
                    else if (dc == '>')
                    {
                        depth = Math.Max(0, depth - 1);
                        // ~:> means logical block: error in justify
                        if (hasColon) return true;
                    }
                    else if (depth == 0)
                    {
                        // ~I (pprint-indent), ~_ (pprint-newline) are errors in justify
                        if (dc == 'I' || dc == '_') return true;
                        // ~W is also an error in justify body
                        if (dc == 'W') return true;
                        // ~:T is an error in justify (but ~T without colon is ok)
                        if (dc == 'T' && hasColon) return true;
                    }
                    ci = di;
                }
            }
        }
        return false;
    }

    private static bool EscapeParamIsZero(object p)
    {
        if (p is int iv) return iv == 0;
        if (p is Bignum bv) return bv.Value.IsZero;
        return false;
    }

    private static bool EscapeParamsEqual(object a, object b)
    {
        if (a is int ia && b is int ib) return ia == ib;
        // Convert to BigInteger for mixed/bignum comparison
        var ba = a is int ia2 ? new System.Numerics.BigInteger(ia2) : (a is Bignum bna ? bna.Value : System.Numerics.BigInteger.Zero);
        var bb = b is int ib2 ? new System.Numerics.BigInteger(ib2) : (b is Bignum bnb ? bnb.Value : System.Numerics.BigInteger.Zero);
        return ba == bb;
    }

    private static bool EscapeParamLessOrEqual(object a, object b)
    {
        if (a is int ia && b is int ib) return ia <= ib;
        var ba = a is int ia2 ? new System.Numerics.BigInteger(ia2) : (a is Bignum bna ? bna.Value : System.Numerics.BigInteger.Zero);
        var bb = b is int ib2 ? new System.Numerics.BigInteger(ib2) : (b is Bignum bnb ? bnb.Value : System.Numerics.BigInteger.Zero);
        return ba <= bb;
    }

    /// <summary>~:( capitalizes the words of INNER as STRING-CAPITALIZE does (CLHS 22.3.8.3):
    /// a word is a run of letters and digits, so "don't stop" is "Don'T Stop" and
    /// "3d rendering" is "3d Rendering". The .NET title case it replaces disagreed on both.</summary>
    private static string CapitalizeWords(string inner)
    {
        var chars = inner.ToCharArray();
        bool wordBoundary = true;
        for (int i = 0; i < chars.Length; i++)
        {
            char c = chars[i];
            if (char.IsLetter(c))
            {
                chars[i] = wordBoundary ? CharCase.Upcase(c) : CharCase.Downcase(c);
                wordBoundary = false;
            }
            else if (char.IsDigit(c)) wordBoundary = false;
            else wordBoundary = true;
        }
        return new string(chars);
    }

    private static string ApplyCaseConversion(string inner, bool colonMod, bool atMod)
    {
        if (colonMod && atMod)
            return CharCase.SimpleUpper(inner);
        if (colonMod)
            return CapitalizeWords(inner);
        if (atMod)
        {
            string lowered = CharCase.SimpleLower(inner);
            var csb = new System.Text.StringBuilder(lowered.Length);
            bool found = false;
            for (int ci = 0; ci < lowered.Length; ci++)
            {
                // The first word starts at the first letter or digit: "3rd place" stays "3rd place".
                if (!found && char.IsLetterOrDigit(lowered[ci]))
                {
                    csb.Append(char.IsLetter(lowered[ci]) ? CharCase.SimpleUpper(lowered[ci]) : lowered[ci]);
                    found = true;
                }
                else csb.Append(lowered[ci]);
            }
            return csb.ToString();
        }
        return CharCase.SimpleLower(inner);
    }

    private static bool IsRealNumber(LispObject arg) =>
        arg is SingleFloat or DoubleFloat or Fixnum or Bignum or Ratio;

    /// <summary>The PRIN1 text of a non-finite float, or null when ARG is finite.</summary>
    private static string? NonFiniteFloatText(LispObject arg)
    {
        if (arg is SingleFloat sf && (float.IsNaN(sf.Value) || float.IsInfinity(sf.Value)))
            return FormatFloat(sf, true);
        if (arg is DoubleFloat df && (double.IsNaN(df.Value) || double.IsInfinity(df.Value)))
            return FormatFloat(df, true);
        return null;
    }

    /// <summary>Put non-finite text in its field without ever splitting it.</summary>
    private static string FitNonFiniteField(string text, int? width, char padChar, char? overflowChar)
    {
        if (!width.HasValue || width.Value <= 0) return text;
        if (text.Length > width.Value)
            return overflowChar.HasValue ? new string(overflowChar.Value, width.Value) : text;
        return new string(padChar, width.Value - text.Length) + text;
    }

    /// <summary>Pad a non-number for the floating-point directives' ~wD fallback.</summary>
    private static string PadFormatField(string text, int? width, char padChar, bool leftPad)
    {
        int w = width ?? 0;
        if (text.Length >= w) return text;
        string padding = new string(padChar, w - text.Length);
        return leftPad ? padding + text : text + padding;
    }

    /// <summary>Iterate with a flat element array (for ~{~} and ~@{~} empty body).</summary>
    private static void FormatIterateFlat(LispObject fmtArg, LispObject[] elemArr, ref int elemIdx,
        int maxIter, bool forceOnce, System.Text.StringBuilder sb, ref int iterCount)
    {
        if (fmtArg is LispFunction fmtFn)
        {
            while ((elemIdx < elemArr.Length || (forceOnce && iterCount == 0)) && (maxIter < 0 || iterCount < maxIter))
            {
                var iterArgs = elemArr.SubArray(elemIdx);
                var callArgs = new LispObject[iterArgs.Length + 1];
                var strStream = new System.IO.StringWriter();
                callArgs[0] = new LispOutputStream(strStream);
                Array.Copy(iterArgs, 0, callArgs, 1, iterArgs.Length);
                var tail = fmtFn.Invoke(callArgs);
                sb.Append(strStream.ToString());
                int tailLen = 0;
                while (tail is Cons tc) { tailLen++; tail = tc.Cdr; }
                int consumed = iterArgs.Length - tailLen;
                elemIdx += consumed;
                iterCount++;
                if (consumed == 0 && maxIter < 0) break;
            }
        }
        else
        {
            string indirectFmt = fmtArg is LispString ls ? ls.Value : FormatTop(fmtArg, false);
            while ((elemIdx < elemArr.Length || (forceOnce && iterCount == 0)) && (maxIter < 0 || iterCount < maxIter))
            {
                var iterArgs = elemArr.SubArray(elemIdx);
                int subIdx = 0;
                try
                {
                    PprintStageFlush(sb); sb.Append(FormatString(indirectFmt, iterArgs, ref subIdx));
                }
                catch (FormatUpAndOutException ex)
                {
                    sb.Append(ex.PartialOutput);
                    elemIdx += subIdx;
                    break;
                }
                elemIdx += subIdx;
                iterCount++;
                if (subIdx == 0 && maxIter < 0) break;
            }
        }
    }

    /// <summary>Iterate over sublists (for ~:{~} and ~:@{~} empty body).</summary>
    private static void FormatIterateOverSublists(LispObject fmtArg, List<LispObject> sublists,
        int maxIter, bool forceOnce, System.Text.StringBuilder sb, ref int iterCount)
    {
        int slIdx = 0;
        if (fmtArg is LispFunction fmtFn)
        {
            while ((slIdx < sublists.Count || (forceOnce && iterCount == 0)) && (maxIter < 0 || iterCount < maxIter))
            {
                LispObject[] subArr;
                if (slIdx < sublists.Count)
                {
                    var subList = sublists[slIdx++];
                    var subElems = new List<LispObject>();
                    while (subList is Cons sc) { subElems.Add(sc.Car); subList = sc.Cdr; }
                    subArr = subElems.ToArray();
                }
                else { subArr = Array.Empty<LispObject>(); slIdx++; }
                var savedLastSublist = _isLastSublist;
                var savedColonIteration = _inColonIteration;
                _isLastSublist = slIdx >= sublists.Count;
                _inColonIteration = true;
                var callArgs = new LispObject[subArr.Length + 1];
                var strStream = new System.IO.StringWriter();
                callArgs[0] = new LispOutputStream(strStream);
                Array.Copy(subArr, 0, callArgs, 1, subArr.Length);
                try
                {
                    var tail = fmtFn.Invoke(callArgs);
                    sb.Append(strStream.ToString());
                }
                finally { _isLastSublist = savedLastSublist; _inColonIteration = savedColonIteration; }
                iterCount++;
            }
        }
        else
        {
            string indirectFmt = fmtArg is LispString ls ? ls.Value : FormatTop(fmtArg, false);
            while ((slIdx < sublists.Count || (forceOnce && iterCount == 0)) && (maxIter < 0 || iterCount < maxIter))
            {
                LispObject[] subArr;
                if (slIdx < sublists.Count)
                {
                    var subList = sublists[slIdx++];
                    var subElems = new List<LispObject>();
                    while (subList is Cons sc) { subElems.Add(sc.Car); subList = sc.Cdr; }
                    subArr = subElems.ToArray();
                }
                else { subArr = Array.Empty<LispObject>(); slIdx++; }
                int subIdx = 0;
                var savedLastSublist = _isLastSublist;
                var savedColonIteration = _inColonIteration;
                _isLastSublist = slIdx >= sublists.Count;
                _inColonIteration = true;
                try
                {
                    PprintStageFlush(sb); sb.Append(FormatString(indirectFmt, subArr, ref subIdx));
                }
                catch (FormatUpAndOutException ex) { sb.Append(ex.PartialOutput); }
                finally { _isLastSublist = savedLastSublist; _inColonIteration = savedColonIteration; }
                iterCount++;
            }
        }
    }

    private static string ParseIterationBody(string template, ref int pos, out bool colonClose)
    {
        var body = new System.Text.StringBuilder();
        int depth = 1;
        colonClose = false;
        while (pos < template.Length && depth > 0)
        {
            if (template[pos] == '~' && pos + 1 < template.Length)
            {
                int tildeStart = pos;
                pos++; // skip ~
                // Collect everything between ~ and the directive char (params, modifiers)
                int afterTilde = pos;
                bool hasColon = false;
                // Skip prefix params and modifiers to find the directive char
                while (pos < template.Length)
                {
                    char ch = template[pos];
                    if (ch == ':') { hasColon = true; pos++; }
                    else if (char.IsDigit(ch) || ch == ',' || ch == '-' || ch == '+' ||
                        ch == 'v' || ch == 'V' || ch == '#' || ch == '@')
                    {
                        pos++;
                    }
                    else if (ch == '\'' && pos + 1 < template.Length)
                    {
                        pos += 2; // skip 'c
                    }
                    else
                    {
                        break;
                    }
                }
                if (pos >= template.Length) break;
                char d = template[pos];
                char du = CharCase.AsciiUpper(d);
                pos++;
                if (du == '}')
                {
                    depth--;
                    if (depth == 0) { colonClose = hasColon; break; }
                    // Include the full directive text for nested ~}
                    body.Append(template[tildeStart..pos]);
                }
                else if (du == '{')
                {
                    depth++;
                    body.Append(template[tildeStart..pos]);
                }
                else
                {
                    // Preserve full directive text including params and modifiers
                    body.Append(template[tildeStart..pos]);
                }
            }
            else
            {
                body.Append(template[pos]);
                pos++;
            }
        }
        if (depth > 0) throw FormatUnclosed('{', '}');
        return body.ToString();
    }


}

using System.Numerics;

namespace DotCL;

public static partial class Runtime
{
    // --- Pretty Printing State ---
    [ThreadStatic] private static int _pprintColumn;        // current column position
    [ThreadStatic] private static int _pprintBlockColumn;   // column where current logical block started
    public static int _pprintBlockColumnPublic => _pprintBlockColumn;
    [ThreadStatic] private static int _pprintIndent;        // indentation level (absolute column)
    [ThreadStatic] private static bool _pprintActive;       // are we inside a logical block?
    /// <summary>True while a pretty-printing logical block is open on this thread: the writers of console
    /// and file streams then hold trailing blanks back (IBlankTrimmingWriter).</summary>
    internal static bool PprintHoldsBlanks => _pprintActive;
    [ThreadStatic] private static TextWriter? _pprintStream; // stream being tracked
    [ThreadStatic] private static int _pprintBufferPrefixLength; // chars of the outermost block's own prefix just before the buffer
    // The stream objects PPRINT-LOGICAL-BLOCK was opened on (innermost last), so a pretty directive
    // aimed at a stream that wraps one of them (a two-way stream, say) can be told apart: the wrapper
    // is not the pretty stream, and PPRINT-NEWLINE on it does nothing.
    [ThreadStatic] private static System.Collections.Generic.List<LispObject>? _pprintBlockObjs;
    internal static void PprintBlockObjPush(LispObject s) => (_pprintBlockObjs ??= new()).Add(s);
    internal static void PprintBlockObjPop()
    {
        var l = _pprintBlockObjs;
        if (l != null && l.Count > 0) l.RemoveAt(l.Count - 1);
    }
    /// <summary>True when DEST is a two-way, echo or broadcast stream that is not itself a stream a
    /// logical block is open on: it is not a pretty printing stream, so PPRINT-NEWLINE, ~_ and ~I
    /// have no effect on it (CLHS PPRINT-NEWLINE).</summary>
    internal static bool PprintDestIsForeignWrapper(LispObject? dest)
    {
        if (dest is not (LispTwoWayStream or LispEchoStream or LispBroadcastStream)) return false;
        var l = _pprintBlockObjs;
        if (l == null || l.Count == 0) return false;
        foreach (var o in l) if (ReferenceEquals(o, dest)) return false;
        return true;
    }
    [ThreadStatic] private static string? _pprintPerLinePrefix; // per-line prefix string (output at start of each line)
    // Pending fill break: deferred newline that fires before the next write
    [ThreadStatic] private static bool _pprintPendingFillBreak;
    [ThreadStatic] private static int _pprintColumnAtLastFillCheck;
    // XP-style buffering: defer conditional newlines and process at outermost block end
    // These fields are NOT saved/restored per inner block: they persist across the full outermost block.
    [ThreadStatic] private static bool _pprintBuffering;        // are we buffering for XP processing?
    [ThreadStatic] private static int _pprintBufferNestLevel;   // nesting level (0 = outermost)
    [ThreadStatic] private static int _pprintBufferStart;       // StringWriter position at outermost block start
    [ThreadStatic] private static List<(int pos, string kind, int blockCol, int indent, string? plp, int suffixLen)>? _pprintDeferredNewlines;
    [ThreadStatic] private static List<int>? _pprintBlockStarts;
    // A block whose text goes to a buffer of its own (a PRINT-OBJECT method's stream, inside
    // a block of another buffer) is laid out on its own, as a finished text, so its tokens
    // never mix with the outer buffer's. This holds the outer buffering state it set aside,
    // one entry per block on _pprintStack (null for the blocks that did not set any aside).
    [ThreadStatic] private static Stack<(int nest, int start, List<(int pos, string kind, int blockCol, int indent, string? plp, int suffixLen)>? deferred, List<int>? starts)?>? _pprintBufSaves;
    // Saved state stack for nested logical blocks
    [ThreadStatic] private static Stack<(int col, int blockCol, int indent, bool active, TextWriter? stream, string? perLinePrefix,
        bool pendingFill, int colAtFillCheck)>? _pprintStack;

    // Safety threshold multiplier for XP-style buffering.
    // When the buffered output exceeds (right-margin * PprintBufferMarginMultiplier) characters,
    // we abandon deferred-newline buffering to prevent unbounded memory use.
    // A multiplier of 100 allows up to 100 lines' worth of characters before the safety valve
    // triggers; legitimate pretty-printed output rarely needs more than a few lines of buffer.
    private const int PprintBufferMarginMultiplier = 100;

    /// <summary>Start a pretty-printing logical block. Records block start column and activates tracking.</summary>
    public static void PprintStartBlock(TextWriter writer, int prefixLength)
    {
        PprintStartBlock(writer, prefixLength, null);
    }

    /// <summary>Start a pretty-printing logical block with optional per-line-prefix and column offset.</summary>
    public static void PprintStartBlock(TextWriter writer, int prefixLength, string? perLinePrefix, int columnOffset = 0)
    {
        // Save current state for nesting
        _pprintStack ??= new();
        _pprintStack.Push((_pprintColumn, _pprintBlockColumn, _pprintIndent, _pprintActive, _pprintStream, _pprintPerLinePrefix,
            _pprintPendingFillBreak, _pprintColumnAtLastFillCheck));

        bool wasActive = _pprintActive;
        string? outerPerLinePrefix = wasActive ? _pprintPerLinePrefix : null;
        _pprintBufSaves ??= new();
        if (wasActive && _pprintBuffering && writer is StringWriter fsw && !ReferenceEquals(fsw, _pprintStream))
        {
            _pprintBufSaves.Push((_pprintBufferNestLevel, _pprintBufferStart, _pprintDeferredNewlines, _pprintBlockStarts));
            _pprintBuffering = false;
            _pprintBufferNestLevel = 0;
            _pprintDeferredNewlines = null;
            _pprintBlockStarts = null;
        }
        else
            _pprintBufSaves.Push(null);
        // If not already in a logical block, compute column from stream content
        if (!wasActive)
        {
            if (writer is StringWriter sw0)
            {
                // Compute column from existing content (prefix already written to stream)
                _pprintColumn = 0;
                var sb0 = sw0.GetStringBuilder();
                for (int i = sb0.Length - 1; i >= 0; i--)
                {
                    if (sb0[i] == '\n') break;
                    _pprintColumn++;
                }
                // Add column offset from outer context (e.g. format sb position)
                _pprintColumn += columnOffset;
            }
            else
            {
                // A writer that counts its column has the prefix counted already;
                // otherwise assume the block's line began with the prefix.
                _pprintColumn = (WriterColumn(writer) ?? prefixLength) + columnOffset;
            }
        }
        else if (writer == null)
        {
            // format's null writer: prefix not tracked, add explicitly
            _pprintColumn += prefixLength;
        }

        PprintStructureCount++;
        _pprintActive = true;
        _pprintStream = writer;
        // Every line the block starts begins with the enclosing blocks' prefixes
        // too, and this block's own per-line prefix sits at the column where it
        // was printed on the first line (XP; SBCL agrees). The column is
        // _pprintColumn - prefixLength here: every caller has the prefix counted
        // in the column by now.
        _pprintPerLinePrefix = EffectivePerLinePrefix(outerPerLinePrefix, perLinePrefix,
            _pprintColumn - prefixLength);
        _pprintBlockColumn = _pprintColumn;
        // Default indent is right after the prefix
        _pprintIndent = _pprintBlockColumn;
        _pprintPendingFillBreak = false;
        _pprintColumnAtLastFillCheck = _pprintColumn;

        // XP-style buffering: only the outermost block starts a new buffer
        if (!_pprintBuffering && writer is StringWriter sw)
        {
            _pprintBuffering = true;
            _pprintBufferNestLevel = 0;
            _pprintBufferStart = sw.GetStringBuilder().Length;
            _pprintBufferPrefixLength = prefixLength;
            _pprintDeferredNewlines = new();
            _pprintBlockStarts = new();
            // Record block-start for the outermost block
            _pprintDeferredNewlines.Add((sw.GetStringBuilder().Length, "BLOCK_START", _pprintBlockColumn, _pprintIndent, _pprintPerLinePrefix, 0));
            _pprintBlockStarts.Add(_pprintDeferredNewlines.Count - 1);
        }
        else if (_pprintBuffering && writer is StringWriter sw2)
        {
            _pprintBufferNestLevel++;
            // Record inner block start
            _pprintDeferredNewlines?.Add((sw2.GetStringBuilder().Length, "BLOCK_START", _pprintBlockColumn, _pprintIndent, _pprintPerLinePrefix, 0));
            _pprintBlockStarts?.Add(_pprintDeferredNewlines!.Count - 1);
        }
    }

    /// <summary>The string a new line in a block starts with: OUTER (the enclosing
    /// blocks' prefix, or null), then, when the block has a per-line prefix OWN of
    /// its own, spaces up to START (the column OWN was printed at) and OWN.
    /// Null when neither exists, so a line starts with indentation only.</summary>
    private static string? EffectivePerLinePrefix(string? outer, string? own, int start)
    {
        if (own == null) return outer;
        var head = outer ?? "";
        if (start < head.Length) start = head.Length;
        return start == 0 ? own : head + new string(' ', start - head.Length) + own;
    }

    /// <summary>Set the suffix length for the current block (used for fit/break calculations).</summary>
    public static void PprintSetBlockSuffix(int suffixLen)
    {
        var starts = _pprintBlockStarts;
        if (_pprintDeferredNewlines == null || starts == null || starts.Count == 0) return;
        int i = starts[starts.Count - 1];
        var tok = _pprintDeferredNewlines[i];
        _pprintDeferredNewlines[i] = (tok.pos, tok.kind, tok.blockCol, tok.indent, tok.plp, suffixLen);
    }

    /// <summary>End a block that was left by a non-local exit. The block's newline has already
    /// printed the prefix of the line it began, which SBCL does not do when it is unwound: take
    /// that pending prefix off the end of the text so it is not taken for the start of the next
    /// line of whatever is written to the stream afterwards.</summary>
    public static void PprintEndBlockAbandoned(LispObject stream)
    {
        var prefix = _pprintActive ? _pprintPerLinePrefix : null;
        PprintEndBlock();
        // The text lives in the string stream under a two-way stream
        while (stream is LispTwoWayStream tw) stream = tw.OutputStream;
        if (prefix == null || prefix.Length == 0 || stream is not LispOutputStream { Writer: StringWriter sw }) return;
        var sb = sw.GetStringBuilder();
        int n = prefix.Length;
        if (sb.Length > n && sb[sb.Length - n - 1] == '\n' && sb.ToString(sb.Length - n, n) == prefix)
            sb.Length -= n;
    }

    /// <summary>End a pretty-printing logical block. Processes XP buffer if outermost.</summary>
    public static void PprintEndBlock()
    {
        // Record block-end token
        if (_pprintBuffering && _pprintStream is StringWriter sw)
        {
            _pprintDeferredNewlines?.Add((sw.GetStringBuilder().Length, "BLOCK_END", 0, 0, null, 0));

            _pprintBlockStarts?.RemoveAt(_pprintBlockStarts.Count - 1);
            if (_pprintBufferNestLevel == 0)
            {
                // Outermost block: process the full XP buffer
                ProcessXpBuffer(sw);
                _pprintBuffering = false;
                _pprintDeferredNewlines = null;
                _pprintBlockStarts = null;
            }
            else
            {
                _pprintBufferNestLevel--;
            }
        }

        _pprintPendingFillBreak = false;
        if (_pprintStack != null && _pprintStack.Count > 0)
        {
            var (col, blockCol, indent, active, stream, perLinePrefix,
                pendingFill, colAtFillCheck) = _pprintStack.Pop();
            // Restore saved state but keep current column for the outer block
            _pprintBlockColumn = blockCol;
            _pprintIndent = indent;
            _pprintActive = active;
            _pprintStream = stream;
            _pprintPerLinePrefix = perLinePrefix;
            _pprintPendingFillBreak = pendingFill;
            _pprintColumnAtLastFillCheck = colAtFillCheck;
            // Don't restore column - the outer block needs to track where we are now
            if (_pprintBufSaves != null && _pprintBufSaves.Count > 0)
            {
                var saved = _pprintBufSaves.Pop();
                if (saved is { } sv)
                {
                    _pprintBuffering = true;
                    _pprintBufferNestLevel = sv.nest;
                    _pprintBufferStart = sv.start;
                    _pprintDeferredNewlines = sv.deferred;
                    _pprintBlockStarts = sv.starts;
                }
            }
        }
        else
        {
            _pprintActive = false;
            _pprintStream = null;
            _pprintPerLinePrefix = null;
        }
    }

    /// <summary>Update column position after writing text. Handles newlines.</summary>
    public static void PprintTrackWrite(string text)
    {
        if (!_pprintActive) return;
        for (int i = 0; i < text.Length; i++)
        {
            if (text[i] == '\n')
                _pprintColumn = 0;
            else
                _pprintColumn++;
        }
    }

    /// <summary>True when WRITER is a string buffer that has nothing to do with the
    /// current logical block: neither the block's stream nor a buffer staged for
    /// it (the stream of a PRINT-OBJECT method or ~/fn/ inside the block). Text
    /// written there, e.g. to a WITH-OUTPUT-TO-STRING stream opened inside the
    /// block, must not move the block's column.</summary>
    internal static bool PprintUnrelatedWriter(TextWriter writer)
    {
        if (!_pprintActive || _pprintStream == null || ReferenceEquals(writer, _pprintStream)) return false;
        if (writer is not StringWriter sw) return false;
        var st = _pprintStaged;
        if (st != null)
        {
            var b = sw.GetStringBuilder();
            for (int k = 0; k < st.Count; k++)
                if (ReferenceEquals(st[k].sb, b)) return false;
        }
        return true;
    }

    /// <summary>The indent of a pending fill newline, when one is waiting.</summary>
    /// <summary>The pending fill newline (see PprintPendingFill) becomes a linear one, which breaks
    /// whenever its block does not fit: the section after it holds a forced newline.</summary>
    internal static void PprintForcePendingFill()
    {
        if (!_pprintBuffering || _pprintDeferredNewlines == null) return;
        for (int i = _pprintDeferredNewlines.Count - 1; i >= 0; i--)
        {
            var t = _pprintDeferredNewlines[i];
            if (t.kind == "FILL") { _pprintDeferredNewlines[i] = (t.pos, "LINEAR", t.blockCol, t.indent, t.plp, t.suffixLen); return; }
            if (t.kind == "LINEAR" || t.kind == "MANDATORY" || t.kind == "MISER") return;
        }
    }

    internal static bool PprintPendingFill(out int indent)
    {
        indent = 0;
        if (!_pprintBuffering || _pprintDeferredNewlines == null) return false;
        for (int i = _pprintDeferredNewlines.Count - 1; i >= 0; i--)
        {
            var kind = _pprintDeferredNewlines[i].kind;
            if (kind == "FILL") { indent = _pprintDeferredNewlines[i].indent; return true; }
            if (kind == "LINEAR" || kind == "MANDATORY" || kind == "MISER") return false;
            if (kind == "BLOCK_START" || kind == "BLOCK_END" || kind.StartsWith("TAB:", System.StringComparison.Ordinal)) continue;
        }
        return false;
    }

    /// <summary>The column the next output will start at once pending deferred
    /// newlines are decided, so a nested object is laid out against the real line.</summary>
    internal static int PprintAnticipatedColumn()
    {
        if (!_pprintBuffering || _pprintDeferredNewlines == null) return _pprintColumn;
        for (int i = _pprintDeferredNewlines.Count - 1; i >= 0; i--)
        {
            var kind = _pprintDeferredNewlines[i].kind;
            if (kind == "LINEAR" || kind == "MANDATORY") return _pprintDeferredNewlines[i].indent;
            if (kind == "MISER") return IsMiserMode() ? _pprintDeferredNewlines[i].indent : _pprintColumn;
            if (kind == "FILL") return _pprintColumn;
            if (kind == "BLOCK_START" || kind == "BLOCK_END" || kind.StartsWith("TAB:", System.StringComparison.Ordinal)) continue;
        }
        return _pprintColumn;
    }

    /// <summary>Update column position after writing a single character.</summary>
    public static void PprintTrackWriteChar(char c)
    {
        if (!_pprintActive) return;
        if (c == '\n')
            _pprintColumn = 0;
        else
            _pprintColumn++;
    }

    /// <summary>Text going to a logical block that has a per-line prefix: every
    /// newline in it starts a new line of the block, so the prefix follows it, as
    /// after TERPRI. Indentation is not added: that belongs to conditional
    /// newlines, not to a literal one (SBCL agrees). TEXT unchanged otherwise.</summary>
    internal static string PprintPrefixLiteralNewlines(string text)
    {
        var p = _pprintPerLinePrefix;
        if (!_pprintActive || p == null || text.IndexOf('\n') < 0) return text;
        return text.Replace("\n", "\n" + p);
    }

    /// <summary>After a newline is written to writer inside a pprint block,
    /// emit the per-line-prefix and reset column tracking.</summary>
    public static void PprintAfterNewline(TextWriter writer)
    {
        if (!_pprintActive || _pprintPerLinePrefix == null) return;
        writer.Write(_pprintPerLinePrefix);
        _pprintColumn = _pprintPerLinePrefix.Length;
    }

    /// <summary>Trim trailing whitespace (spaces/tabs) from a TextWriter's buffer.
    /// Only works for StringWriter; other writers are left unchanged.
    /// Also adjusts _pprintColumn to account for removed characters.</summary>
    private static void PprintTrimTrailingWhitespace(TextWriter writer)
    {
        if (writer is StringWriter sw)
        {
            var sb = sw.GetStringBuilder();
            int removed = 0;
            while (sb.Length > 0 && (sb[sb.Length - 1] == ' ' || sb[sb.Length - 1] == '\t'))
            {
                sb.Length--;
                removed++;
            }
            _pprintColumn = Math.Max(0, _pprintColumn - removed);
        }
        else if (writer is FillPointerStringWriter fw)
        {
            // WITH-OUTPUT-TO-STRING into a string with a fill pointer.
            _pprintColumn = Math.Max(0, _pprintColumn - fw.TrimTrailingBlanks());
        }
        else if (writer is IBlankTrimmingWriter bw)
        {
            // Console and file streams hold trailing blanks back for this.
            _pprintColumn = Math.Max(0, _pprintColumn - bw.TrimTrailingBlanks());
        }
    }

    /// <summary>Emit a mandatory pprint newline: newline + per-line-prefix + indent spaces.</summary>
    public static void PprintMandatoryNewline(TextWriter writer)
    {
        if (!_pprintActive) return;
        // XP fit tests measure the spaces before the newline; layout trims them.
        if (!_pprintBuffering) PprintTrimTrailingWhitespace(writer);
        writer.Write('\n');
        int col = 0;
        if (_pprintPerLinePrefix != null)
        {
            writer.Write(_pprintPerLinePrefix);
            col = _pprintPerLinePrefix.Length;
        }
        if (_pprintIndent > col)
            writer.Write(new string(' ', _pprintIndent - col));
        _pprintColumn = Math.Max(col, _pprintIndent);
        // Under XP buffering, mark where this newline ends so the block pass can
        // tell it from a literal newline: a mandatory newline starts a new section,
        // a literal one does not (a following fill newline must then break).
        if (_pprintBuffering && writer is StringWriter sw)
            _pprintDeferredNewlines?.Add((sw.GetStringBuilder().Length, "MANDATORY", _pprintBlockColumn, _pprintIndent, _pprintPerLinePrefix, 0));
    }

    /// <summary>Get *print-right-margin* value, defaulting to 80 (as SBCL does
    /// for a stream whose line length is unknown). Values beyond the int range
    /// are clamped, so any non-negative integer margin disables wrapping.</summary>
    internal static int GetPrintRightMargin()
    {
        var rmSym = Startup.Sym("*PRINT-RIGHT-MARGIN*");
        var val = DynamicBindings.TryGet(rmSym, out var rmVal) ? rmVal : rmSym.Value;
        if (val is Fixnum f)
            return f.Value > int.MaxValue ? int.MaxValue
                 : f.Value < int.MinValue ? int.MinValue
                 : (int)f.Value;
        if (val is Bignum b)
            return b.Value > int.MaxValue ? int.MaxValue
                 : b.Value < int.MinValue ? int.MinValue
                 : (int)b.Value;
        return 80; // default
    }

    /// <summary>Execute a pending fill break if one is set. Call before writing new content.</summary>
    public static void PprintFlushPendingBreak(TextWriter writer)
    {
        if (_pprintBuffering) return; // suppressed during XP buffering
        if (!_pprintPendingFillBreak || !_pprintActive || writer == null) return;
        _pprintPendingFillBreak = false;
        PprintTrimTrailingWhitespace(writer);
        writer.Write('\n');
        int col = 0;
        if (_pprintPerLinePrefix != null)
        {
            writer.Write(_pprintPerLinePrefix);
            col = _pprintPerLinePrefix.Length;
        }
        if (_pprintIndent > col)
            writer.Write(new string(' ', _pprintIndent - col));
        _pprintColumn = Math.Max(col, _pprintIndent);
        _pprintColumnAtLastFillCheck = _pprintColumn;
    }

    /// <summary>Emit a fill/linear pprint newline. When XP buffering is active, defers the decision.</summary>
    public static void PprintConditionalNewline(TextWriter writer, string kind)
    {
        if (!_pprintActive) return;

        // XP buffering: defer ALL conditional newlines (LINEAR, FILL, MISER)
        // Must check buffering BEFORE miser mode, because miser mode uses
        // pre-break column which may change after outer block breaks resolve.
        if (_pprintBuffering && writer is StringWriter sw)
        {
            // Safety: if buffer is too large, abandon XP buffering to prevent OOM.
            // The threshold is margin * PprintBufferMarginMultiplier. A multiplier of 100
            // means we allow up to 100 lines worth of buffering before giving up.
            // This is an arbitrary but generous limit; legitimate pretty-printed output
            // rarely exceeds a few lines, so this catches runaway buffering (e.g. circular
            // structures or deeply nested output) before it causes memory exhaustion.
            int bufSize = sw.GetStringBuilder().Length - _pprintBufferStart;
            if ((long)bufSize > (long)GetPrintRightMargin() * PprintBufferMarginMultiplier)
            {
                TrimBufferedMandatorySpaces(sw, _pprintDeferredNewlines);
                _pprintBuffering = false;
                _pprintDeferredNewlines = null;
                // Fall through to non-buffered handling below
            }
            else
            {
                _pprintDeferredNewlines?.Add((sw.GetStringBuilder().Length, kind, _pprintBlockColumn, _pprintIndent, _pprintPerLinePrefix, 0));
                return;
            }
        }

        // Non-buffered: In miser mode, FILL and MISER become mandatory
        if ((kind == "FILL" || kind == "MISER") && IsMiserMode())
        {
            PprintMandatoryNewline(writer);
            return;
        }

        // Non-buffered fallback (for non-StringWriter streams)
        if (kind == "FILL")
        {
            int sectionWidth = _pprintColumn - _pprintColumnAtLastFillCheck;
            if (sectionWidth < 1) sectionWidth = 1;
            if (_pprintColumn + sectionWidth > GetPrintRightMargin())
            {
                _pprintPendingFillBreak = true;
            }
            _pprintColumnAtLastFillCheck = _pprintColumn;
        }
        else if (kind == "LINEAR")
        {
            if (_pprintColumn >= GetPrintRightMargin())
            {
                PprintTrimTrailingWhitespace(writer);
                writer.Write('\n');
                int col = 0;
                if (_pprintPerLinePrefix != null)
                {
                    writer.Write(_pprintPerLinePrefix);
                    col = _pprintPerLinePrefix.Length;
                }
                if (_pprintIndent > col)
                    writer.Write(new string(' ', _pprintIndent - col));
                _pprintColumn = Math.Max(col, _pprintIndent);
            }
        }
    }

    /// <summary>Process the XP buffer at outermost block end. Handles nested blocks.</summary>
    private static void ProcessXpBuffer(StringWriter sw)
    {
        var sb = sw.GetStringBuilder();
        var tokens = _pprintDeferredNewlines;
        if (tokens == null || tokens.Count == 0) return;

        int margin = GetPrintRightMargin();
        string content = sb.ToString(_pprintBufferStart, sb.Length - _pprintBufferStart);

        int[] sectionEnds = ComputeXpSectionEnds(content, tokens, _pprintBufferStart);
        // Process the token stream, handling nested blocks recursively
        var result = new System.Text.StringBuilder();
        int col = ProcessXpBlock(content, tokens, sectionEnds, 0, tokens.Count, _pprintBufferStart, margin, result,
                                  tokens[0].suffixLen);

        if (GetPrintLinesLimit() is int maxLines)
            ApplyPrintLines(result, content, tokens, _pprintBufferStart, maxLines);

        // A block that opens on a mandatory newline leaves its first line empty: the blanks that end
        // the block's own prefix (already in the stream before the buffer) are trimmed with the
        // other blanks before a newline; the text the caller wrote before the block is left alone.
        int keep = _pprintBufferStart;
        if (content.Length > 0 && content[0] == '\n' && tokens.Count > 1 && tokens[1].kind == "MANDATORY")
            for (int n = _pprintBufferPrefixLength; n > 0 && keep > 0 && sb[keep - 1] == ' '; n--) keep--;

        // Replace content in StringWriter
        sb.Length = keep;
        sb.Append(result);

        _pprintColumn = col;
    }

    /// <summary>*PRINT-LINES* as a positive limit, or null when unlimited (or readably printing).</summary>
    private static int? GetPrintLinesLimit()
    {
        if (GetPrintReadably()) return null;
        var sym = Startup.Sym("*PRINT-LINES*");
        var val = DynamicBindings.TryGet(sym, out var v) ? v : sym.Value;
        return val is Fixnum f && f.Value >= 1 && f.Value < int.MaxValue ? (int)f.Value : null;
    }

    /// <summary>When the laid-out block RESULT has more than MAXLINES lines, cut it after line
    /// MAXLINES, add " .." and the closing text of every block still open at the cut. Layout only
    /// changes white space, so the cut is located in CONTENT by matching non-blank characters.</summary>
    private static void ApplyPrintLines(System.Text.StringBuilder result, string content,
        List<(int pos, string kind, int blockCol, int indent, string? plp, int suffixLen)> tokens,
        int bufStart, int maxLines)
    {
        int lines = 1, cut = -1;
        for (int i = 0; i < result.Length; i++)
        {
            if (result[i] != '\n') continue;
            if (++lines == maxLines + 1) { cut = i; break; }
        }
        if (cut < 0) return;
        int end = cut;
        while (end > 0 && result[end - 1] == ' ') end--;
        int ci = 0;
        for (int ri = 0; ri < end; ri++)
        {
            char rc = result[ri];
            if (char.IsWhiteSpace(rc)) continue;
            int j = ci;
            while (j < content.Length && char.IsWhiteSpace(content[j])) j++;
            if (j < content.Length && content[j] == rc) ci = j + 1;
        }
        // The blanks at the end of the last line go, as before a conditional newline; before a
        // newline the program wrote itself the line is kept as it is, indentation included.
        int resultNewlines = 1;   // the cut itself
        for (int ri = end; ri < cut; ri++) if (result[ri] == '\n') resultNewlines++;
        if (NewlineAfterIsLiteral(content, tokens, bufStart, ci, resultNewlines)) end = cut;
        var closers = new System.Text.StringBuilder();
        var open = new Stack<int>();
        for (int i = 0; i < tokens.Count; i++)
        {
            if (tokens[i].kind == "BLOCK_START") { open.Push(i); continue; }
            if (tokens[i].kind != "BLOCK_END" || open.Count == 0) continue;
            int s = open.Pop();
            int startPos = tokens[s].pos - bufStart, endPos = tokens[i].pos - bufStart;
            if (startPos > ci || endPos < ci) continue;
            int len = System.Math.Min(tokens[s].suffixLen, content.Length - endPos);
            if (len > 0) closers.Append(content, endPos, len);
        }
        result.Length = end;
        result.Append(" ..").Append(closers);
    }

    /// <summary>True when the first newline in CONTENT after position CI, before the next
    /// character that is not blank, is one the program wrote (not a queued mandatory newline's).</summary>
    private static bool NewlineAfterIsLiteral(string content,
        List<(int pos, string kind, int blockCol, int indent, string? plp, int suffixLen)> tokens,
        int bufStart, int ci, int resultNewlines)
    {
        // The newlines of CONTENT in the stretch of blanks after position CI are the ones the
        // program wrote or a queued mandatory newline wrote. The cut is the last of them only
        // when the layout made none of its own in that stretch (the counts agree); otherwise
        // there is no telling which is which, and the blanks go.
        int q = ci, last = -1, count = 0;
        while (q < content.Length)
        {
            if (content[q] == '\n') { last = q; count++; }
            else if (!char.IsWhiteSpace(content[q])) break;
            q++;
        }
        if (last < 0 || count != resultNewlines) return false;
        foreach (var t in tokens)
        {
            if (t.kind != "MANDATORY") continue;
            int p = t.pos - bufStart;
            if (p > last && content.LastIndexOf('\n', System.Math.Min(p, content.Length) - 1) == last) return false;
        }
        return true;
    }

    /// <summary>Remove the spaces kept before buffered mandatory newlines when buffering stops.</summary>
    private static void TrimBufferedMandatorySpaces(StringWriter sw,
        List<(int pos, string kind, int blockCol, int indent, string? plp, int suffixLen)>? tokens)
    {
        if (tokens == null) return;
        var sb = sw.GetStringBuilder();
        for (int i = tokens.Count - 1; i >= 0; i--)
        {
            if (tokens[i].kind != "MANDATORY") continue;
            int pos = System.Math.Min(tokens[i].pos, sb.Length);
            int nl = -1;
            for (int k = pos - 1; k >= 0; k--)
                if (sb[k] == '\n') { nl = k; break; }
            if (nl < 0) continue;
            int end = nl;
            while (end > 0 && sb[end - 1] == ' ') end--;
            if (end < nl) sb.Remove(end, nl - end);
        }
    }

    private static bool IsXpNewline(string kind)
        => kind is "FILL" or "LINEAR" or "MISER" or "MANDATORY"
           or "STD:FILL" or "STD:LINEAR" or "STD:MISER" or "STD:MANDATORY";

    /// <summary>Section end for each block start and newline: next newline at depth <= its depth.</summary>
    private static int[] ComputeXpSectionEnds(string content,
        List<(int pos, string kind, int blockCol, int indent, string? plp, int suffixLen)> tokens, int bufStart)
    {
        int n = tokens.Count;
        var depth = new int[n];
        int open = 0, maxDepth = 0;
        for (int i = 0; i < n; i++)
        {
            string kind = tokens[i].kind;
            if (kind == "BLOCK_START") depth[i] = open++;
            else if (kind == "BLOCK_END") depth[i] = --open;
            else depth[i] = open;
            if (depth[i] > maxDepth) maxDepth = depth[i];
        }

        var sectionEnds = new int[n];
        var next = new int[maxDepth + 2];
        for (int d = 0; d < next.Length; d++) next[d] = -1;
        for (int i = n - 1; i >= 0; i--)
        {
            string kind = tokens[i].kind;
            bool newline = IsXpNewline(kind);
            if (kind == "BLOCK_START" || newline)
                sectionEnds[i] = next[depth[i]];
            if (newline && i + 1 < n)
            {
                // A literal newline written before the next token (FORMAT ~&, ~%) ends the
                // section too: what follows it starts a line of its own and is not part of
                // what has to fit on this one.
                int from = System.Math.Min(tokens[i].pos - bufStart, content.Length);
                int limit = System.Math.Min(tokens[i + 1].pos - bufStart, content.Length);
                if (limit > from)
                {
                    int lit = content.IndexOf('\n', from, limit - from);
                    if (lit >= 0 && (sectionEnds[i] < 0 || lit < sectionEnds[i])) sectionEnds[i] = lit;
                }
            }
            if (newline)
            {
                int pos = tokens[i].pos - bufStart;
                if (kind == "MANDATORY")
                {
                    int nl = pos > 0 ? content.LastIndexOf('\n', System.Math.Min(pos, content.Length) - 1) : -1;
                    if (nl >= 0) pos = nl;
                }
                for (int d = depth[i]; d < next.Length; d++) next[d] = pos;
            }
        }
        return sectionEnds;
    }

    /// <summary>Process a single block within the XP buffer. Returns final column.</summary>
    /// <param name="content">Full buffer content</param>
    /// <param name="tokens">All tokens</param>
    /// <param name="sectionEnds">Section end position for each token, -1 for none</param>
    /// <param name="tokenStart">Index of BLOCK_START token for this block</param>
    /// <param name="tokenEnd">Index past BLOCK_END token for this block</param>
    /// <param name="bufStart">Buffer offset (to convert token positions)</param>
    /// <param name="margin">Right margin</param>
    /// <param name="result">Output StringBuilder</param>
    /// <returns>Column position after output</returns>
    [ThreadStatic] private static List<(int shift, int ownLen)>? _xpOwnersStore;
    private static List<(int shift, int ownLen)> _xpOwners => _xpOwnersStore ??= new();

    private static int ProcessXpBlock(string content, List<(int pos, string kind, int blockCol, int indent, string? plp, int suffixLen)> tokens,
        int[] sectionEnds, int tokenStart, int tokenEnd, int bufStart, int margin, System.Text.StringBuilder result,
        int rootSuffixLen, int colOverride = -1)
    {
        // Track how far each block was moved and how long a per-line prefix of its
        // own it adds, for the mandatory newlines of the blocks inside it.
        int shift = 0, ownLen = 0;
        if (tokenStart < tokenEnd && tokens[tokenStart].kind == "BLOCK_START")
        {
            var st = tokens[tokenStart];
            if (colOverride >= 0) shift = colOverride - st.blockCol;
            string? parentPlp = null;
            bool found = false;
            int depth = 0;
            for (int pi = tokenStart - 1; pi >= 0 && !found; pi--)
            {
                if (tokens[pi].kind == "BLOCK_END") depth++;
                else if (tokens[pi].kind == "BLOCK_START")
                {
                    if (depth == 0) { parentPlp = tokens[pi].plp; found = true; }
                    else depth--;
                }
            }
            if (st.plp != null && !string.Equals(st.plp, parentPlp, StringComparison.Ordinal))
                ownLen = st.plp.Length > (parentPlp?.Length ?? 0)
                    ? st.plp[(parentPlp?.Length ?? 0)..].TrimStart(' ').Length : 0;
        }
        _xpOwners.Add((shift, ownLen));
        try
        {
            return ProcessXpBlockCore(content, tokens, sectionEnds, tokenStart, tokenEnd, bufStart, margin, result, rootSuffixLen, colOverride);
        }
        finally { _xpOwners.RemoveAt(_xpOwners.Count - 1); }
    }

    private static int ProcessXpBlockCore(string content, List<(int pos, string kind, int blockCol, int indent, string? plp, int suffixLen)> tokens,
        int[] sectionEnds, int tokenStart, int tokenEnd, int bufStart, int margin, System.Text.StringBuilder result,
        int rootSuffixLen, int colOverride = -1)
    {
        // Find the BLOCK_START token to get block parameters
        if (tokenStart >= tokenEnd) return 0;
        var startToken = tokens[tokenStart];
        if (startToken.kind != "BLOCK_START") return 0;

        int blockCol = colOverride >= 0 ? colOverride : startToken.blockCol;
        int blockIndent = colOverride >= 0 ? colOverride : startToken.indent;
        // When colOverride shifts the block, compute offset to adjust token indents
        int colShift = colOverride >= 0 ? colOverride - startToken.blockCol : 0;
        string? plp = startToken.plp;
        // Collect this block's own tokens (skip inner blocks)
        // Own tokens are those at nesting level 0 relative to this block
        // (unused, replaced by ownTokens2 below)
        int nestLevel = 0;
        int contentStart = startToken.pos - bufStart; // content position where block starts

        // Find content end (BLOCK_END position)
        int contentEnd = content.Length;
        int blockEndTokenIdx = -1;
        {
            int depth = 0;
            for (int i = tokenStart; i < tokenEnd; i++)
            {
                if (tokens[i].kind == "BLOCK_START") depth++;
                else if (tokens[i].kind == "BLOCK_END")
                {
                    depth--;
                    if (depth == 0)
                    {
                        contentEnd = tokens[i].pos - bufStart;
                        blockEndTokenIdx = i;
                        break;
                    }
                }
            }
        }

        string blockContent = content[contentStart..contentEnd];

        // Get suffix length from BLOCK_START token (set via PprintSetBlockSuffix)
        int suffixLen = startToken.suffixLen;
        // For inner blocks, also check content after BLOCK_END for suffix chars
        if (suffixLen == 0 && contentEnd < content.Length)
        {
            for (int si = contentEnd; si < content.Length; si++)
            {
                char c = content[si];
                if (c == ' ' || c == '\n') break;
                suffixLen++;
            }
        }

        // A queued tab adds spaces not in the content, so such a block uses tokens.
        bool hasHardNewline = blockContent.Contains('\n');
        bool hasTab = false;
        for (int ti = tokenStart; ti < tokenEnd; ti++)
            if (tokens[ti].kind.StartsWith("TAB:", StringComparison.Ordinal)) { hasTab = true; break; }
        // A mandatory newline queued by a standard pprint function: this block and the
        // ones around it cannot print flat.
        for (int ti = tokenStart; ti < tokenEnd; ti++)
            if (tokens[ti].kind == "STD:MANDATORY") { hasHardNewline = true; break; }
        int blockSectionEnd = tokenStart < sectionEnds.Length ? sectionEnds[tokenStart] : -1;
        int fitEnd = blockSectionEnd >= contentStart ? blockSectionEnd : content.Length;
        int fitWidth = MeasureXpWidth(content, tokens, bufStart, contentStart, fitEnd, blockCol);
        if (blockSectionEnd < 0) fitWidth += rootSuffixLen;
        string flatBlock = blockContent;
        bool blockFits;
        if (!hasHardNewline && hasTab)
        {
            // A block whose tabs fit flat prints as one line, tabs expanded.
            (flatBlock, int flatCol) = ExpandFlatBlock(content, tokens, tokenStart, tokenEnd,
                                                       bufStart, contentStart, contentEnd, blockCol);
            blockFits = flatCol + suffixLen <= margin;
        }
        else
        {
            blockFits = !hasHardNewline && !hasTab
                        && (blockCol + fitWidth <= margin);
        }

        if (blockFits)
        {
            // Block fits: output as-is, no conditional newlines fire
            result.Append(flatBlock);
            return blockCol + flatBlock.Length;
        }

        // Check if this block is in miser mode (using resolved blockCol)
        bool blockMiserMode = false;
        {
            var miserSym = Startup.Sym("*PRINT-MISER-WIDTH*");
            var miserVal = DynamicBindings.TryGet(miserSym, out var mv) ? mv : miserSym.Value;
            if (miserVal is Fixnum miserWidth)
            {
                int availWidth = margin - blockCol;
                blockMiserMode = (availWidth <= (int)miserWidth.Value);
            }
        }

        // Block doesn't fit: process tokens
        // Collect own-level tokens (excluding inner block contents)
        // Store (adjustedPos, kind, indent, plp, tokenIndex) where tokenIndex is for inner blocks
        var ownTokens2 = new List<(int adjustedPos, string kind, int tokIndent, string? tokPlp, int tokenIdx, int tokenEndIdx)>();
        nestLevel = 0;
        for (int i = tokenStart + 1; i < tokenEnd; i++)
        {
            var tok = tokens[i];
            if (tok.kind == "BLOCK_START")
            {
                if (nestLevel == 0)
                {
                    // Find matching BLOCK_END
                    int innerDepth = 1;
                    int j = i + 1;
                    while (j < tokenEnd && innerDepth > 0)
                    {
                        if (tokens[j].kind == "BLOCK_START") innerDepth++;
                        else if (tokens[j].kind == "BLOCK_END") innerDepth--;
                        j++;
                    }
                    // Record inner block with its token range
                    ownTokens2.Add((tok.pos - bufStart, "INNER_BLOCK", 0, null, i, j));
                    i = j - 1; // skip past inner block (loop will increment i)
                }
                else
                {
                    nestLevel++;
                }
            }
            else if (tok.kind == "BLOCK_END")
            {
                if (nestLevel == 0) break; // end of our block
                nestLevel--;
            }
            else if (nestLevel == 0)
            {
                // Own-level conditional newline: adjust indent by colShift
                ownTokens2.Add((tok.pos - bufStart, tok.kind, Math.Max(0, tok.indent + colShift), tok.plp, i, -1));
            }
        }

        // Output content with breaks at own-level tokens
        int col = blockCol;
        int sectionStart = blockCol; // start of the current pprint section
        int lastPos = contentStart;
        // Set when output since this block's last own newline (conditional break or
        // mandatory newline) spans lines: an inner block broke, or a literal newline
        // was printed. The preceding section then did not fit on one line, so the
        // next fill newline breaks (CLHS PPRINT-NEWLINE :FILL).
        bool innerBlockBroke = false;
        // The indentation the layout worked out from this block's pprint-indent calls so far.
        int? xpIndent = null;

        for (int ti = 0; ti < ownTokens2.Count; ti++)
        {
            var (adjPos, kind, tokIndent, tokPlp, tokenIdx, tokenEndIdx) = ownTokens2[ti];
            if (adjPos < lastPos || adjPos > contentEnd) continue;

            string segment = content[lastPos..adjPos];
            bool doBreak = false;
            bool std = kind.StartsWith("STD:", StringComparison.Ordinal);
            string kindBase = std ? kind[4..] : kind;

            if (kind.StartsWith("XPINDENT:", StringComparison.Ordinal))
            {
                result.Append(segment);
                col = CountColumnAfter(segment, col);
                if (segment.Contains('\n')) sectionStart = col;
                var xp = kind.Split(':');
                int xpAmount = int.Parse(xp[2], System.Globalization.CultureInfo.InvariantCulture);
                // In miser mode every indentation is the block's own column (CLHS 22.2.1.1).
                xpIndent = blockMiserMode ? blockCol
                    : System.Math.Max(0, (xp[1] == "BLOCK" ? blockCol : col) + xpAmount);
                lastPos = adjPos;
                continue;
            }
            if (kind.StartsWith("STDINDENT:", StringComparison.Ordinal))
            {
                result.Append(segment);
                col = CountColumnAfter(segment, col);
                if (segment.Contains('\n')) sectionStart = col;
                var ip = kind.Split(':');
                int amount = int.Parse(ip[2], System.Globalization.CultureInfo.InvariantCulture);
                blockIndent = System.Math.Max(0, (ip[1] == "BLOCK" ? blockCol : col) + amount);
                lastPos = adjPos;
                continue;
            }
            else if (kind.StartsWith("TAB:", StringComparison.Ordinal))
            {
                result.Append(segment);
                col = CountColumnAfter(segment, col);
                if (segment.Contains('\n')) sectionStart = col;
                var tabParts = kind.Split(':');
                string tabKind = tabParts[1];
                int colnum = int.Parse(tabParts[2], System.Globalization.CultureInfo.InvariantCulture);
                int colinc = int.Parse(tabParts[3], System.Globalization.CultureInfo.InvariantCulture);
                int target;
                if (tabKind == "LINE")
                {
                    target = col < colnum ? colnum
                        : colinc <= 0 ? col
                        : colnum + (col - colnum + colinc) / colinc * colinc;
                }
                else if (tabKind == "SECTION")
                {
                    int sectionCol = col - sectionStart;
                    target = sectionCol < colnum ? sectionStart + colnum
                        : colinc <= 0 ? col
                        : sectionStart + colnum + (sectionCol - colnum + colinc) / colinc * colinc;
                }
                else if (tabKind == "LINE-RELATIVE")
                {
                    int newcol = col + colnum;
                    target = colinc <= 0 ? newcol
                        : newcol + (newcol % colinc == 0 ? 0 : colinc - newcol % colinc);
                }
                else
                {
                    int sectionCol = col - sectionStart;
                    int newSectionCol = sectionCol + colnum;
                    target = sectionStart + (colinc <= 0 ? newSectionCol
                        : newSectionCol + (newSectionCol % colinc == 0 ? 0 : colinc - newSectionCol % colinc));
                }
                if (target > col) result.Append(' ', target - col);
                col = Math.Max(col, target);
                lastPos = adjPos;
                continue;
            }
            else if (kind == "MANDATORY")
            {
                // The segment ends just after a mandatory newline (and its prefix and
                // indentation), which starts a new section.
                int nl = segment.LastIndexOf('\n');
                if (nl >= 0)
                {
                    bool onlySpaces = true;
                    for (int k = 0; k < nl; k++)
                        if (segment[k] != ' ') { onlySpaces = false; break; }
                    if (onlySpaces)
                        while (result.Length > 0 && result[result.Length - 1] == ' ')
                            result.Length--;
                    int spaces = nl;
                    while (spaces > 0 && segment[spaces - 1] == ' ') spaces--;
                    if (spaces < nl) { segment = segment[..spaces] + segment[nl..]; nl = spaces; }
                    // The prefix and indentation after the newline were written for the
                    // column the blocks had when they were buffered; blocks moved right
                    // (by a tab before them) keep their lines under their new start.
                    if (colShift > 0 || _xpOwners.Count > 0)
                    {
                        int ownerShift = 0, ownLen = 0;
                        for (int oi = _xpOwners.Count - 1; oi >= 0; oi--)
                            if (_xpOwners[oi].ownLen > 0) { ownerShift = _xpOwners[oi].shift; ownLen = _xpOwners[oi].ownLen; break; }
                        if (tokPlp == null) ownerShift = 0;
                        int plpLen = tokPlp?.Length ?? 0;
                        if (ownerShift > 0 && ownLen > 0 && plpLen >= ownLen
                            && nl + 1 + plpLen <= segment.Length
                            && string.CompareOrdinal(segment, nl + 1, tokPlp!, 0, plpLen) == 0)
                        {
                            int at = nl + 1 + plpLen - ownLen;
                            segment = segment[..at] + new string(' ', ownerShift) + segment[at..];
                        }
                        else if (ownerShift < 0 && ownLen > 0 && plpLen >= ownLen
                                 && nl + 1 + plpLen <= segment.Length
                                 && string.CompareOrdinal(segment, nl + 1, tokPlp!, 0, plpLen) == 0)
                        {
                            // The block moved left (a fill newline before it broke the line):
                            // the prefix was written for the column it had before the break.
                            int at = nl + 1 + plpLen - ownLen;
                            int drop = 0;
                            while (drop < -ownerShift && at - drop - 1 > nl && segment[at - drop - 1] == ' ') drop++;
                            segment = segment[..(at - drop)] + segment[at..];
                        }
                        int more = colShift - ownerShift;
                        if (more > 0) segment += new string(' ', more);
                        else if (more < 0)
                            for (int k = -more; k > 0 && segment.Length > nl + 1 && segment[^1] == ' '; k--)
                                segment = segment[..^1];
                    }
                }
                // The indentation written after the newline is the one the buffered text had;
                // a pprint-indent the layout has worked out since says what it is to be.
                if (xpIndent is int wantIndent)
                {
                    int nlAt = segment.LastIndexOf('\n');
                    int delta = wantIndent - tokIndent;
                    if (nlAt >= 0 && delta > 0) segment += new string(' ', delta);
                    else if (nlAt >= 0 && delta < 0)
                        for (int k = -delta; k > 0 && segment.Length > nlAt + 1 && segment[^1] == ' '; k--)
                            segment = segment[..^1];
                }
                result.Append(segment);
                col = CountColumnAfter(segment, col);
                sectionStart = col;
                innerBlockBroke = false;
                lastPos = adjPos;
                continue;
            }
            else if (kindBase == "LINEAR" || (std && kindBase == "MANDATORY"))
            {
                doBreak = true;
            }
            else if (kindBase == "MISER")
            {
                // MISER: break only if this block is in miser mode
                doBreak = blockMiserMode;
            }
            else if (kindBase == "FILL")
            {
                // In miser mode, FILL becomes mandatory (like LINEAR)
                if (blockMiserMode)
                {
                    doBreak = true;
                }
                else
                {
                    // FILL: break if segment + next section would exceed margin.
                    // Next section = everything from here to the next newline token
                    // (FILL/LINEAR/MISER), skipping INNER_BLOCK tokens since their
                    // content is part of the section.
                    int segWidth = MeasureSegmentWidth(segment);
                    int tempCol = col + segWidth;
                    // If a preceding inner block produced multi-line output,
                    // break here to maintain visual grouping.
                    if (innerBlockBroke || segment.Contains('\n'))
                    {
                        doBreak = true;
                    }
                    else
                    {
                        int sec = tokenIdx >= 0 && tokenIdx < sectionEnds.Length ? sectionEnds[tokenIdx] : -1;
                        int nextEnd = sec >= adjPos ? sec : content.Length;
                        int nextWidth = MeasureXpWidth(content, tokens, bufStart, adjPos, nextEnd, tempCol, tokenIdx,
                                                       trailingTabCounts: sec < 0 && rootSuffixLen > 0);
                        // The outermost block's suffix is outside the buffer.
                        if (sec < 0) nextWidth += rootSuffixLen;
                        // A section that holds a mandatory newline (of a nested block)
                        // cannot be printed on the end of this line; a literal newline
                        // does not end the section and does not count.
                        bool sectionHasMandatory = false;
                        for (int mj = tokenIdx + 1; mj < tokens.Count && !sectionHasMandatory; mj++)
                        {
                            int mpos = tokens[mj].pos - bufStart;
                            if (mpos > nextEnd + 1 + (tokens[mj].plp?.Length ?? 0) + tokens[mj].indent) break;
                            if (tokens[mj].kind == "STD:MANDATORY")
                            {
                                sectionHasMandatory = mpos > adjPos && mpos < nextEnd;
                                continue;
                            }
                            if (tokens[mj].kind != "MANDATORY") continue;
                            int nl = mpos > 0 ? content.LastIndexOf('\n', System.Math.Min(mpos, content.Length) - 1) : -1;
                            sectionHasMandatory = nl >= adjPos && nl < nextEnd;
                        }
                        doBreak = sectionHasMandatory || (tempCol + nextWidth > margin);
                    }
                }
            }
            else if (kind == "INNER_BLOCK")
            {
                // Inner block: output preceding segment, then process block recursively
                result.Append(segment);
                col = CountColumnAfter(segment, col);
                if (segment.Contains('\n')) { innerBlockBroke = true; sectionStart = col; }

                // Process inner block recursively with current actual column
                var innerResult = new System.Text.StringBuilder();
                int innerStartCol = col;
                col = ProcessXpBlock(content, tokens, sectionEnds, tokenIdx, tokenEndIdx, bufStart, margin, innerResult, rootSuffixLen, col);
                if (innerResult.ToString().IndexOf('\n') < 0) sectionStart = innerStartCol;
                // Track if inner block produced multi-line output
                for (int ri = 0; ri < innerResult.Length; ri++)
                {
                    if (innerResult[ri] == '\n') { innerBlockBroke = true; break; }
                }
                // A block that begins with a conditional newline ends the line before it, and a line
                // end takes the blanks off, the block's own prefix ("> ", "[ ") among them.
                if (innerResult.Length > 0 && innerResult[0] == '\n'
                    && !BlockStartsWithLiteralNewline(content, tokens, bufStart, tokenIdx))
                    while (result.Length > 0 && result[result.Length - 1] == ' ') result.Length--;
                result.Append(innerResult);
                // Skip past inner block content
                int innerContentEnd = tokens[tokenEndIdx - 1].pos - bufStart;
                lastPos = innerContentEnd;
                continue;
            }

            if (doBreak)
            {
                innerBlockBroke = false; // Reset after breaking
                // Trim trailing whitespace from segment
                int trimEnd = segment.Length;
                while (trimEnd > 0 && segment[trimEnd - 1] == ' ') trimEnd--;
                result.Append(segment[..trimEnd]);
                // Also trim trailing spaces already in result (e.g. from inner blocks)
                while (result.Length > 0 && result[result.Length - 1] == ' ')
                    result.Length--;
                result.Append('\n');
                // The new line gets its prefix and indentation even when a mandatory newline
                // follows at once: the prefix stays on the line it began (a line end takes the
                // blanks off, the prefix's own blanks among them), as SBCL lays it out.
                {
                    string? breakPlp = tokPlp;
                    // A block that a break before it moved left: its per-line prefix was built
                    // for the column it had in the buffer, so the spaces between the enclosing
                    // prefix and its own prefix are too many by the amount it moved.
                    if (breakPlp != null && _xpOwners.Count > 0)
                    {
                        var (ownerShift, ownLenHere) = _xpOwners[^1];
                        if (ownerShift < 0 && ownLenHere == 0)
                        {
                            // A blank prefix of its own: the blanks to shorten cannot be told from
                            // its own, so the blanks at the end give up the amount it moved.
                            int run = 0;
                            while (run < breakPlp.Length && breakPlp[breakPlp.Length - 1 - run] == ' ') run++;
                            int cut = System.Math.Min(-ownerShift, run);
                            breakPlp = breakPlp[..(breakPlp.Length - cut)];
                        }
                        else if (ownerShift < 0 && ownLenHere > 0 && breakPlp.Length >= ownLenHere)
                        {
                            int at = breakPlp.Length - ownLenHere;
                            int drop = 0;
                            while (drop < -ownerShift && at - drop > 0 && breakPlp[at - drop - 1] == ' ') drop++;
                            if (drop > 0) breakPlp = breakPlp[..(at - drop)] + breakPlp[at..];
                        }
                    }
                    int breakIndent = std ? blockIndent : xpIndent ?? tokIndent;
                    int breakPlpLen = breakPlp?.Length ?? 0;
                    if (breakPlp != null) result.Append(breakPlp);
                    int indentSpaces = Math.Max(0, breakIndent - breakPlpLen);
                    if (indentSpaces > 0) result.Append(new string(' ', indentSpaces));
                    col = Math.Max(breakPlpLen, breakIndent);
                }
            }
            else
            {
                result.Append(segment);
                col = CountColumnAfter(segment, col);
                if (segment.Contains('\n')) innerBlockBroke = true;
            }

            // Only an emitted newline starts a new section.
            if (doBreak || segment.Contains('\n')) sectionStart = col;
            lastPos = adjPos;
        }

        // Append remaining content
        if (lastPos < contentEnd)
        {
            result.Append(content[lastPos..contentEnd]);
            col = CountColumnAfter(content[lastPos..contentEnd], col);
        }

        return col;
    }

    /// <summary>True when the block opened by token BLOCKTOKEN begins with a newline the program wrote
    /// (not a queued mandatory newline's).</summary>
    private static bool BlockStartsWithLiteralNewline(string content,
        List<(int pos, string kind, int blockCol, int indent, string? plp, int suffixLen)> tokens,
        int bufStart, int blockToken)
    {
        int p = tokens[blockToken].pos - bufStart;
        if (p < 0 || p >= content.Length || content[p] != '\n') return false;
        return !NextTokenIsMandatoryEndingAt(tokens, blockToken, bufStart, p, content);
    }

    /// <summary>True when the newline at ADJPOS (content position) is the one a queued mandatory
    /// newline wrote: the next token after TOKENIDX is that newline's own, positioned after it.</summary>
    private static bool NextTokenIsMandatoryEndingAt(
        List<(int pos, string kind, int blockCol, int indent, string? plp, int suffixLen)> tokens,
        int tokenIdx, int bufStart, int adjPos, string content)
    {
        for (int j = tokenIdx + 1; j < tokens.Count; j++)
        {
            var t = tokens[j];
            int p = t.pos - bufStart;
            if (p <= adjPos) continue;
            if (t.kind != "MANDATORY") { if (IsXpNewline(t.kind)) return false; continue; }
            int nl = p > 0 ? content.LastIndexOf('\n', System.Math.Min(p, content.Length) - 1) : -1;
            return nl == adjPos;
        }
        return false;
    }

    /// <summary>Expand a block that fits on one line, including its queued tabs.</summary>
    private static (string text, int col) ExpandFlatBlock(string content,
        List<(int pos, string kind, int blockCol, int indent, string? plp, int suffixLen)> tokens,
        int tokenStart, int tokenEnd, int bufStart, int contentStart, int contentEnd, int blockCol)
    {
        var result = new System.Text.StringBuilder();
        int col = blockCol;
        var sections = new List<int> { blockCol };
        int lastPos = contentStart;
        for (int i = tokenStart + 1; i < tokenEnd; i++)
        {
            var tok = tokens[i];
            int pos = tok.pos - bufStart;
            if (pos < lastPos || pos > contentEnd) continue;
            string segment = content[lastPos..pos];
            result.Append(segment);
            col = CountColumnAfter(segment, col);
            if (tok.kind.StartsWith("TAB:", StringComparison.Ordinal))
            {
                var tp = tok.kind.Split(':');
                int target = TabTarget(tp[1], col, sections[^1], int.Parse(tp[2], System.Globalization.CultureInfo.InvariantCulture), int.Parse(tp[3], System.Globalization.CultureInfo.InvariantCulture));
                if (target > col) result.Append(' ', target - col);
                col = Math.Max(col, target);
            }
            else if (tok.kind == "BLOCK_START")
            {
                sections.Add(col);
            }
            else if (tok.kind == "BLOCK_END")
            {
                // The section that was open inside the block stays the current one (SBCL): a tab of
                // the enclosing block measures from where the closed block's text began.
                if (sections.Count > 1) { sections[^2] = sections[^1]; sections.RemoveAt(sections.Count - 1); }
            }
            else if (tok.kind is "FILL" or "LINEAR" or "MISER"
                     or "STD:FILL" or "STD:LINEAR" or "STD:MISER" or "STD:MANDATORY")
            {
                sections[^1] = col;
            }
            lastPos = pos;
        }
        if (lastPos < contentEnd)
        {
            string rest = content[lastPos..contentEnd];
            result.Append(rest);
            col = CountColumnAfter(rest, col);
        }
        return (result.ToString(), col);
    }

    /// <summary>Column a pprint tab reaches from COL, relative to SECTIONSTART.</summary>
    private static int TabTarget(string kind, int col, int sectionStart, int colnum, int colinc)
    {
        if (kind == "LINE")
        {
            return col < colnum ? colnum
                : colinc <= 0 ? col
                : colnum + (col - colnum + colinc) / colinc * colinc;
        }
        if (kind == "LINE-RELATIVE")
        {
            int newcol = col + colnum;
            return colinc <= 0 ? newcol
                : newcol + (newcol % colinc == 0 ? 0 : colinc - newcol % colinc);
        }
        if (kind == "SECTION")
        {
            int sectionCol = col - sectionStart;
            return sectionCol < colnum ? sectionStart + colnum
                : colinc <= 0 ? col
                : sectionStart + colnum + (sectionCol - colnum + colinc) / colinc * colinc;
        }
        int sc = col - sectionStart + colnum;
        return sectionStart + (colinc <= 0 ? sc
            : sc + (sc % colinc == 0 ? 0 : colinc - sc % colinc));
    }

    /// <summary>Count column after writing text, accounting for newlines.</summary>
    private static int CountColumnAfter(string text, int startCol)
    {
        int col = startCol;
        for (int i = 0; i < text.Length; i++)
        {
            if (text[i] == '\n') col = 0;
            else col++;
        }
        return col;
    }

    /// <summary>Measure the width of a segment (characters, no newlines counted).</summary>
    private static int MeasureSegmentWidth(string segment)
    {
        int width = 0;
        for (int i = 0; i < segment.Length; i++)
        {
            if (segment[i] == '\n') width = 0;
            else width++;
        }
        return width;
    }

    /// <summary>Width of a buffered section, expanding queued line-relative
    /// tabs at the columns the layout will put them.</summary>
    private static int MeasureXpWidth(string content,
        List<(int pos, string kind, int blockCol, int indent, string? plp, int suffixLen)> tokens,
        int bufStart, int startPos, int endPos, int startCol, int afterToken = -1, bool trailingTabCounts = false)
    {
        int col = startCol;
        int sectionStart = startCol;
        int width = 0;
        int lastPos = startPos;
        for (int i = 0; i < tokens.Count; i++)
        {
            int pos = tokens[i].pos - bufStart;
            // A tab queued right at the end of the section moves only what follows it (the
            // suffix of the block); with nothing after it, the spaces it makes do not count.
            bool tab = tokens[i].kind.StartsWith("TAB:", StringComparison.Ordinal);
            // A tab queued after the newline, with no text between them, sits at the same position.
            if (pos < startPos || (pos == startPos && !(tab && i > afterToken)) || pos > endPos
                || (pos == endPos && !(tab && trailingTabCounts)) || pos < lastPos) continue;
            string segment = content[lastPos..pos];
            foreach (char c in segment)
            {
                if (c == '\n') { col = 0; width = 0; sectionStart = 0; }
                else { col++; width++; }
            }
            if (tokens[i].kind.StartsWith("TAB:", StringComparison.Ordinal))
            {
                var tp = tokens[i].kind.Split(':');
                // A section tab counts from where the measured section starts: the column the
                // newline in front of it is at (the text up to a line break in it starts over).
                int target = TabTarget(tp[1], col, sectionStart, int.Parse(tp[2], System.Globalization.CultureInfo.InvariantCulture), int.Parse(tp[3], System.Globalization.CultureInfo.InvariantCulture));
                if (target > col) { width += target - col; col = target; }
            }
            lastPos = pos;
        }
        if (lastPos < endPos)
        {
            foreach (char c in content[lastPos..endPos])
            {
                if (c == '\n') { col = 0; width = 0; }
                else { col++; width++; }
            }
        }
        return width;
    }

    /// <summary>Check if current section is in miser mode.</summary>
    public static bool IsMiserMode()
    {
        var miserSym = Startup.Sym("*PRINT-MISER-WIDTH*");
        var miserVal = DynamicBindings.TryGet(miserSym, out var mv) ? mv : miserSym.Value;
        if (miserVal is Fixnum miserWidth)
        {
            int rightMargin = GetPrintRightMargin();
            int availWidth = rightMargin - _pprintBlockColumn;
            return availWidth <= (int)miserWidth.Value;
        }
        return false;
    }

    /// <summary>True when a logical block opened on STREAM is laid out in a shadow string stream: a file
    /// or console stream (LispFileStream or a LispOutputStream whose writer is not a string's), with
    /// no block open yet and *print-pretty* on.</summary>
    internal static bool PprintShadowWanted(LispObject stream)
    {
        if (_pprintActive) return false;
        var prettyVal = DynamicBindings.TryGet(Startup.Sym("*PRINT-PRETTY*"), out var pv) ? pv : Startup.Sym("*PRINT-PRETTY*").Value;
        if (prettyVal is Nil) return false;
        return stream is LispFileStream { IsOutput: true }
            || (stream is LispOutputStream os && os is not LispStringOutputStream && os.Writer is not StringWriter);
    }

    /// <summary>Set pprint indentation level.</summary>
    public static void PprintSetIndent(string relativeTo, int n, TextWriter? writer = null)
    {
        // While the output is buffered the columns are those of the text before any line
        // break is chosen, so the indentation is queued and worked out when the layout
        // reaches it (a :CURRENT indent is relative to where the text really is by then).
        if (_pprintBuffering && writer is StringWriter qsw && _pprintActive)
            _pprintDeferredNewlines?.Add((qsw.GetStringBuilder().Length,
                "XPINDENT:" + relativeTo + ":" + n, 0, 0, null, 0));
        // Per CLHS 22.2.1.1: in miser mode, all indentations revert to body indent (blockColumn)
        if (IsMiserMode())
        {
            _pprintIndent = _pprintBlockColumn;
            return;
        }
        if (relativeTo == "BLOCK")
            _pprintIndent = Math.Max(0, _pprintBlockColumn + n);
        else if (relativeTo == "CURRENT")
            _pprintIndent = Math.Max(0, _pprintColumn + n);
    }

    /// <summary>Implement pprint-tab: emit spaces to reach a tab stop.</summary>
    public static void PprintTab(TextWriter writer, string kind, int colnum, int colinc)
    {
        if (!_pprintActive) return;
        // XP buffering: a tab after an undecided conditional newline must be
        // resolved after that newline is, so queue it rather than writing now.
        if (_pprintBuffering && writer is StringWriter sw)
        {
            _pprintDeferredNewlines?.Add((sw.GetStringBuilder().Length,
                "TAB:" + kind + ":" + colnum + ":" + colinc, 0, 0, null, 0));
            return;
        }
        int col = _pprintColumn;
        int target;
        if (kind == "LINE")
        {
            if (col < colnum)
                target = colnum;
            else if (colinc <= 0)
                target = col;
            else
            {
                // Next position >= col that is colnum + k*colinc
                int k = (col - colnum + colinc) / colinc;
                target = colnum + k * colinc;
            }
        }
        else if (kind == "SECTION")
        {
            int sectionCol = col - _pprintBlockColumn;
            if (sectionCol < colnum)
                target = _pprintBlockColumn + colnum;
            else if (colinc <= 0)
                target = col;
            else
            {
                int k = (sectionCol - colnum + colinc) / colinc;
                target = _pprintBlockColumn + colnum + k * colinc;
            }
        }
        else if (kind == "LINE-RELATIVE")
        {
            int newcol = col + colnum;
            if (colinc <= 0)
                target = newcol;
            else
            {
                int remainder = newcol % colinc;
                target = remainder == 0 ? newcol : newcol + colinc - remainder;
            }
        }
        else // SECTION-RELATIVE
        {
            int sectionCol = col - _pprintBlockColumn;
            int newSectionCol = sectionCol + colnum;
            if (colinc <= 0)
                target = _pprintBlockColumn + newSectionCol;
            else
            {
                int remainder = newSectionCol % colinc;
                target = _pprintBlockColumn + (remainder == 0 ? newSectionCol : newSectionCol + colinc - remainder);
            }
        }
        int spaces = target - col;
        if (spaces > 0)
        {
            writer.Write(new string(' ', spaces));
            _pprintColumn = target;
        }
    }

    // --- File I/O ---

    /// Get number of bytes per element for binary streams. Returns 1 for standard byte streams.
    private static int GetBinaryByteWidth(LispObject stream) => GetBinaryFormat(stream, out _);

    /// <summary>Bytes per element of a binary stream, and whether its elements are
    /// signed. (unsigned-byte N) and (signed-byte N) both take ceiling(N/8) bytes,
    /// little-endian; a signed element is sign-extended from its top byte. Only
    /// UNSIGNED-BYTE was recognized before, so a (signed-byte 32) stream moved one
    /// byte per element and never produced a negative number.</summary>
    private static int GetBinaryFormat(LispObject stream, out bool signed)
    {
        // Resolve through composite streams to find the underlying file stream's element-type
        if (stream is LispTwoWayStream tw) return GetBinaryFormat(tw.InputStream, out signed);
        if (stream is LispSynonymStream ss) return GetBinaryFormat(ss.Symbol.Value!, out signed);
        if (stream is LispEchoStream es) return GetBinaryFormat(es.InputStream, out signed);
        if (stream is LispConcatenatedStream cs && cs.CurrentIndex < cs.Streams.Length)
            return GetBinaryFormat(cs.Streams[cs.CurrentIndex], out signed);
        if (stream is LispBroadcastStream bs && bs.Streams.Length > 0)
            return GetBinaryFormat(bs.Streams[^1], out signed);
        signed = false;
        LispObject? et = null;
        if (stream is LispFileStream fs) et = fs.ElementType;
        else if (stream is LispStream ls) et = ls.ElementType;
        if (et is Cons c && c.Car is Symbol sym && sym.Name is "UNSIGNED-BYTE" or "SIGNED-BYTE"
            && c.Cdr is Cons c2 && c2.Car is Fixnum bits && bits.Value > 0)
        {
            signed = sym.Name == "SIGNED-BYTE";
            return Math.Max(1, ((int)bits.Value + 7) / 8);
        }
        return 1;
    }

    /// <summary>Read one element of WIDTH bytes (little-endian) from a binary
    /// stream. Null at end of file; a partial last element is completed with zero
    /// bytes, as before.</summary>
    private static LispObject? ReadBinaryElement(LispObject stream, int width, bool signed)
    {
        if (width == 1)
        {
            int b1 = ReadStreamByte(stream);
            if (b1 == -1) return null;
            return Fixnum.Make(signed ? (sbyte)(byte)b1 : b1);
        }
        byte[] bytes = new byte[width];
        int first = ReadStreamByte(stream);
        if (first == -1) return null;
        bytes[0] = (byte)first;
        for (int j = 1; j < width; j++)
        {
            int b = ReadStreamByte(stream);
            if (b == -1) break;
            bytes[j] = (byte)b;
        }
        if (width <= 8)
        {
            ulong u = 0;
            for (int j = width - 1; j >= 0; j--)
                u = (u << 8) | bytes[j];
            if (signed)
            {
                int shift = 64 - width * 8;
                return Fixnum.Make((long)(u << shift) >> shift);
            }
            if (u <= long.MaxValue) return Fixnum.Make((long)u);
            return Bignum.MakeInteger(new BigInteger(u));
        }
        var bigVal = Compat.MakeBigInteger(bytes, isUnsigned: !signed, isBigEndian: false);
        return Bignum.MakeInteger(bigVal);
    }

    /// <summary>Write one integer element as WIDTH bytes, little-endian two's
    /// complement (the low WIDTH bytes of the value).</summary>
    /// <summary>Signal a TYPE-ERROR unless ELEM fits an element of WIDTH bytes
    /// (signed or not), the size the stream stores. Without it an out-of-range
    /// integer lost its high bits and a non-integer was written as 0. The expected
    /// type names the stored size, as SBCL names the upgraded element type:
    /// (unsigned-byte 7) is stored in a byte and reported as (unsigned-byte 8).</summary>
    private static void CheckBinaryElement(LispObject elem, int width, bool signed)
    {
        int bits = width * 8;
        bool ok = elem switch
        {
            Fixnum f => signed
                ? bits >= 64 || (f.Value >= -(1L << (bits - 1)) && f.Value < (1L << (bits - 1)))
                : f.Value >= 0 && (bits >= 63 || f.Value < (1L << bits)),
            Bignum b => signed
                ? b.Value >= -(System.Numerics.BigInteger.One << (bits - 1)) && b.Value < (System.Numerics.BigInteger.One << (bits - 1))
                : b.Value.Sign >= 0 && b.Value < (System.Numerics.BigInteger.One << bits),
            _ => false
        };
        if (!ok)
            throw new LispErrorException(new LispTypeError(
                $"{elem} is not of type ({(signed ? "SIGNED-BYTE" : "UNSIGNED-BYTE")} {bits})", elem,
                new Cons(Startup.Sym(signed ? "SIGNED-BYTE" : "UNSIGNED-BYTE"), new Cons(Fixnum.Make(bits), Nil.Instance))));
    }

    private static void WriteBinaryElement(LispObject stream, LispObject elem, int width, bool signed)
    {
        CheckBinaryElement(elem, width, signed);
        if (width == 1)
        {
            WriteStreamByte(stream, elem is Fixnum f1 ? (int)f1.Value & 0xFF : 0);
            return;
        }
        byte[] bytes = new byte[width];
        if (elem is Fixnum fi)
        {
            long val = fi.Value;
            for (int j = 0; j < width; j++) { bytes[j] = (byte)(val & 0xFF); val >>= 8; }
        }
        else if (elem is Bignum bi)
        {
            var big = bi.Value;
            var bigBytes = big.ToByteArray();              // two's complement, little-endian
            byte fill = big.Sign < 0 ? (byte)0xFF : (byte)0;
            for (int j = 0; j < width; j++) bytes[j] = j < bigBytes.Length ? bigBytes[j] : fill;
        }
        for (int j = 0; j < width; j++) WriteStreamByte(stream, bytes[j]);
    }

    /// <summary>True when the stream reads characters rather than bytes. Only there
    /// does the reader's decoded byte count mean anything: a binary stream never
    /// goes through the decoder (READ-BYTE takes the bytes straight off BaseStream),
    /// so its position has to keep coming from BaseStream as it always did.</summary>
    private static bool IsCharacterFileStream(LispFileStream fs)
    {
        var et = fs.ElementType;
        if (et is Cons) return false;                       // (unsigned-byte N) etc.
        if (et is Symbol s)
            return s.Name == "CHARACTER" || s.Name == "BASE-CHAR" || s.Name == "T";
        return true;                                        // default element-type
    }

    // Stream-argument predicates for composite-stream constructors. Accept both
    // native LispStream instances and Gray CLOS streams (LispInstance), matching
    // the INPUT-STREAM-P / OUTPUT-STREAM-P generic: so MAKE-TWO-WAY-STREAM etc.
    // agree with the stream protocol instead of testing the C# LispStream type.
    internal static bool IsInputStreamArg(LispObject o)
        => (o is LispStream s && s.IsInput)
           || (o is LispInstance gi && IsGrayStream(gi)
               && IsTruthy(Funcall(Startup.Sym("INPUT-STREAM-P").Function!, gi)));

    internal static bool IsOutputStreamArg(LispObject o)
        => (o is LispStream s && s.IsOutput)
           || (o is LispInstance gi && IsGrayStream(gi)
               && IsTruthy(Funcall(Startup.Sym("OUTPUT-STREAM-P").Function!, gi)));

    // STREAMP: any native or Gray stream (used only to shape the type-error report).
    internal static bool IsStreamArg(LispObject o)
        => o is LispStream
           || (o is LispInstance gi && IsGrayStream(gi));

    /// <summary>Run a stream I/O operation, converting a CLR I/O failure into a
    /// STREAM-ERROR carrying the stream (CLHS: an I/O failure on a stream is a
    /// stream-error, and the portable peer-disconnect idiom is
    /// (handler-case (read-char s) (stream-error ...))). Without this the raw
    /// IOException surfaced as PROGRAM-ERROR: wrong type, no stream slot. The
    /// original exception rides along for dotnet:exception-object (a stream
    /// timeout is an IOException whose InnerException holds the SocketException
    /// with the error code).</summary>
    internal static LispObject GuardStreamIO(LispObject stream, System.Func<LispObject> io)
    {
        try { return io(); }
        catch (System.IO.IOException ex) { throw StreamIOError(stream, ex); }
        catch (System.ObjectDisposedException ex) { throw StreamIOError(stream, ex); }
        catch (System.Net.Sockets.SocketException ex) { throw StreamIOError(stream, ex); }
    }

    // Allocation-free variants of the guard above. The closure form costs a
    // display object plus a delegate on every call -- paid per character on
    // WRITE-CHAR, per string on WRITE-STRING -- because the lambda captures the
    // arguments. Passing those arguments as explicit state lets the lambda be
    // `static`, which the C# compiler caches in a singleton field: one delegate
    // per call site for the life of the process, none per call.
    internal static LispObject GuardStreamIO<T1>(LispObject stream, T1 a1, System.Func<T1, LispObject> io)
    {
        try { return io(a1); }
        catch (System.IO.IOException ex) { throw StreamIOError(stream, ex); }
        catch (System.ObjectDisposedException ex) { throw StreamIOError(stream, ex); }
        catch (System.Net.Sockets.SocketException ex) { throw StreamIOError(stream, ex); }
    }

    internal static LispObject GuardStreamIO<T1, T2>(LispObject stream, T1 a1, T2 a2,
                                                     System.Func<T1, T2, LispObject> io)
    {
        try { return io(a1, a2); }
        catch (System.IO.IOException ex) { throw StreamIOError(stream, ex); }
        catch (System.ObjectDisposedException ex) { throw StreamIOError(stream, ex); }
        catch (System.Net.Sockets.SocketException ex) { throw StreamIOError(stream, ex); }
    }

    internal static LispObject GuardStreamIO<T1, T2, T3>(LispObject stream, T1 a1, T2 a2, T3 a3,
                                                         System.Func<T1, T2, T3, LispObject> io)
    {
        try { return io(a1, a2, a3); }
        catch (System.IO.IOException ex) { throw StreamIOError(stream, ex); }
        catch (System.ObjectDisposedException ex) { throw StreamIOError(stream, ex); }
        catch (System.Net.Sockets.SocketException ex) { throw StreamIOError(stream, ex); }
    }

    internal static LispObject GuardStreamIO<T1, T2, T3, T4>(LispObject stream, T1 a1, T2 a2, T3 a3, T4 a4,
                                                             System.Func<T1, T2, T3, T4, LispObject> io)
    {
        try { return io(a1, a2, a3, a4); }
        catch (System.IO.IOException ex) { throw StreamIOError(stream, ex); }
        catch (System.ObjectDisposedException ex) { throw StreamIOError(stream, ex); }
        catch (System.Net.Sockets.SocketException ex) { throw StreamIOError(stream, ex); }
    }

    internal static LispObject GuardStreamIO<T1, T2, T3, T4, T5, T6>(LispObject stream, T1 a1, T2 a2, T3 a3, T4 a4, T5 a5, T6 a6,
                                                                     System.Func<T1, T2, T3, T4, T5, T6, LispObject> io)
    {
        try { return io(a1, a2, a3, a4, a5, a6); }
        catch (System.IO.IOException ex) { throw StreamIOError(stream, ex); }
        catch (System.ObjectDisposedException ex) { throw StreamIOError(stream, ex); }
        catch (System.Net.Sockets.SocketException ex) { throw StreamIOError(stream, ex); }
    }

    // The CLR wraps a socket timeout in an IOException around a SocketException;
    // use the contrib's typed condition when that class is loaded.
    private static bool IsSocketTimeout(Exception ex)
    {
        for (var e = ex; e != null; e = e.InnerException)
            if (e is System.Net.Sockets.SocketException se
                && (se.SocketErrorCode == System.Net.Sockets.SocketError.TimedOut
                    || se.SocketErrorCode == System.Net.Sockets.SocketError.WouldBlock))
                return true;
        return false;
    }

    private static LispCondition? SocketTimeoutCondition(LispObject stream, Exception ex)
    {
        var pkg = Package.FindPackage("DOTCL-BSD-SOCKETS");
        if (pkg is null) return null;
        var (sym, status) = pkg.FindSymbol("SOCKET-TIMEOUT");
        if (status == SymbolStatus.None) return null;
        if (Runtime.FindClassOrNil(sym) is not LispClass cls || cls.IsBuiltIn) return null;
        var inst = new LispInstance(cls);
        if (cls.SlotIndex.TryGetValue("STREAM", out var idx))
            inst.Slots[idx] = stream;
        return new LispInstanceCondition(inst)
        {
            StreamErrorStreamRef = stream,
            ClrExceptionType = ex.GetType(),
            ClrException = ex
        };
    }

    private static LispErrorException StreamIOError(LispObject stream, Exception ex)
    {
        var timeout = IsSocketTimeout(ex) ? SocketTimeoutCondition(stream, ex) : null;
        if (timeout != null) return new LispErrorException(timeout);
        return new LispErrorException(new LispError(ex.Message)
        {
            ConditionTypeName = "STREAM-ERROR",
            StreamErrorStreamRef = stream,
            ClrExceptionType = ex.GetType(),
            ClrException = ex
        });
    }

    /// <summary>Map a CL external-format designator to a .NET Encoding. Returns null
    /// for :default, so the stream keeps the implementation default (UTF-8) and its
    /// existing BOM handling. An unrecognised name is an error: silently encoding as
    /// UTF-8 made (with-open-file ... :external-format :latin-1) look like it took
    /// effect while writing 1.5x the bytes, which breaks the faithful-octet-I/O idiom
    /// that libraries like rfc2388 rely on.
    ///
    /// Accepted designators:
    /// - a name (keyword or string), optionally as the car of a list whose rest is
    ///   options, e.g. (:utf-8 :replacement #\?). The options are accepted and ignored,
    ///   except the line end (:newline / :eol-style), which file streams honour.
    /// - the SBCL names in CodePageNames (Shift_JIS, EUC-JP, GBK, KOI8-R, ISO-8859-N,
    ///   CPnnnn, ...), served by the code-page encodings of CodePagesEncodingProvider.
    /// - any other name .NET's Encoding.GetEncoding knows ("x-mac-japanese",
    ///   :windows-1251, ...), as an escape hatch for encodings not in the table.
    /// - (:code-page N): the .NET / Windows code page numbered N.
    ///
    /// :shift_jis, :sjis and :cp932 all mean code page 932 (Microsoft's Shift_JIS),
    /// not strict JIS X 0208 Shift_JIS: files written on Japanese Windows use the
    /// cp932 extensions (circled digits, NEC/IBM kanji), and 932 round-trips them.
    ///
    /// Characters a code-page encoding cannot represent are written as "?", and bytes
    /// it cannot decode read as U+FFFD, like the UTF-8 path; nothing signals. The
    /// best-fit mapping .NET uses by default (e.g. writing "a" for an a-umlaut) is
    /// turned off so a character is never silently replaced by a look-alike.
    /// Encodings are fetched by code page rather than the Encoding.Latin1 property so
    /// the netstandard2.0 target builds too.</summary>
    // dotcl:string-to-octets / dotcl:octets-to-string, as in sb-ext: encode a
    // string to a fresh (simple-array (unsigned-byte 8) (*)) and back, in any
    // external format OPEN accepts (UTF-8 when omitted, NIL or :DEFAULT). An
    // unencodable character or a malformed byte sequence becomes the format's
    // replacement (? or U+FFFD), as .NET's encoders do.

    /// <summary>The value of the first keyword KEY in the plist ARGS[FROM..], or null.
    /// The plist was checked on entry (WithKeyArgs).</summary>
    private static LispObject? OctetsKeyArg(LispObject[] args, int from, string key)
    {
        for (int i = from; i + 1 < args.Length; i += 2)
            if (args[i] is Symbol k && k.HomePackage == Startup.KeywordPkg && k.Name == key)
                return args[i + 1];
        return null;
    }

    private static System.Text.Encoding OctetsEncoding(LispObject? spec, string who)
        => (spec == null || spec is Nil ? null : ParseExternalFormat(spec, who))
           ?? new System.Text.UTF8Encoding(false);

    private static (int start, int end) OctetsBounds(LispObject? startArg, LispObject? endArg,
                                                     int length, string who)
    {
        int start = startArg is Fixnum sf ? Runtime.ClampIndex(sf.Value)
            : startArg == null || startArg is Nil ? 0
            : throw new LispErrorException(new LispTypeError($"{who}: :START is not an index", startArg, Startup.Sym("FIXNUM")));
        int end = endArg is Fixnum ef ? Runtime.ClampIndex(ef.Value)
            : endArg == null || endArg is Nil ? length
            : throw new LispErrorException(new LispTypeError($"{who}: :END is not an index", endArg, Startup.Sym("FIXNUM")));
        if (start < 0 || end > length || start > end)
            throw new LispErrorException(new LispError(
                $"{who}: bounds :START {start} :END {end} are not valid for a sequence of length {length}"));
        return (start, end);
    }


    /// <summary>(dotcl:string-to-octets string &amp;key external-format start end null-terminate)</summary>
    public static LispObject StringToOctets(LispObject[] args)
    {
        const string who = "STRING-TO-OCTETS";
        if (args.Length < 1)
            throw new LispErrorException(new LispProgramError($"{who}: requires a string"));
        string text = args[0] switch
        {
            LispString ls => ls.Value,
            LispVector v when v.IsCharVector => v.ToCharString(),
            _ => throw new LispErrorException(new LispTypeError($"{who}: not a string", args[0], Startup.Sym("STRING")))
        };
        var enc = OctetsEncoding(OctetsKeyArg(args, 1, "EXTERNAL-FORMAT"), who);
        var (start, end) = OctetsBounds(OctetsKeyArg(args, 1, "START"),
                                        OctetsKeyArg(args, 1, "END"), text.Length, who);
        var nt = OctetsKeyArg(args, 1, "NULL-TERMINATE");
        byte[] bytes = enc.GetBytes(text.ToCharArray(start, end - start));
        // NULL-TERMINATE appends the encoding of a NUL character (one byte in
        // UTF-8, two in UTF-16), as SBCL does.
        byte[] nul = nt != null && nt is not Nil ? enc.GetBytes("\0") : Array.Empty<byte>();
        var result = MakeOctetVector(bytes.Length + nul.Length);
        var raw = OctetVectorBytes(result);
        Buffer.BlockCopy(bytes, 0, raw, 0, bytes.Length);
        Buffer.BlockCopy(nul, 0, raw, bytes.Length, nul.Length);
        return result;
    }

    /// <summary>(dotcl:octets-to-string vector &amp;key external-format start end)</summary>
    public static LispObject OctetsToString(LispObject[] args)
    {
        const string who = "OCTETS-TO-STRING";
        if (args.Length < 1)
            throw new LispErrorException(new LispProgramError($"{who}: requires a vector of octets"));
        var octetType = Runtime.List(Startup.Sym("VECTOR"),
                                     Runtime.List(Startup.Sym("UNSIGNED-BYTE"), Fixnum.Make(8)));
        if (args[0] is not LispVector vec || vec.Rank != 1)
            throw new LispErrorException(new LispTypeError($"{who}: not a vector of octets", args[0], octetType));
        var enc = OctetsEncoding(OctetsKeyArg(args, 1, "EXTERNAL-FORMAT"), who);
        var (start, end) = OctetsBounds(OctetsKeyArg(args, 1, "START"),
                                        OctetsKeyArg(args, 1, "END"), vec.Length, who);
        if (vec._numKind == 1 && vec._displacedTo == null && vec._numData is byte[] raw)
            return new LispString(enc.GetString(raw, start, end - start));
        var bytes = new byte[end - start];
        for (int i = start; i < end; i++)
        {
            var e = vec.GetElement(i);
            if (e is not Fixnum f || f.Value < 0 || f.Value > 255)
                throw new LispErrorException(new LispTypeError($"{who}: not an octet", e,
                    Runtime.List(Startup.Sym("UNSIGNED-BYTE"), Fixnum.Make(8))));
            bytes[i - start] = (byte)f.Value;
        }
        return new LispString(enc.GetString(bytes));
    }

    /// <summary>The text of a Lisp source file for LOAD / COMPILE-FILE, read as the given
    /// :EXTERNAL-FORMAT (the default, UTF-8 with a byte order mark honoured, when none is
    /// given). An unsupported format is an error, as for OPEN.</summary>
    internal static string ReadSourceText(string path, LispObject? externalFormat, string who)
    {
        string text;
        if (externalFormat == null || externalFormat is Nil) text = File.ReadAllText(path);
        else
        {
            var enc = ParseExternalFormat(externalFormat, who);
            text = enc == null ? File.ReadAllText(path) : File.ReadAllText(path, enc);
        }
        return BlankShebangLine(text);
    }

    /// <summary>A source file whose first line starts with "#!" is a script (`#!/usr/bin/env dotcl`): the
    /// line is blanked, so LOAD, COMPILE-FILE and `dotcl --load` read it as they read the same file
    /// run as a script. Only the characters up to the line end are replaced, by spaces: line numbers and
    /// file positions stay what they were.</summary>
    internal static string BlankShebangLine(string text)
    {
        if (text.Length < 2 || text[0] != '#' || text[1] != '!') return text;
        int end = 0;
        while (end < text.Length && text[end] != '\n' && text[end] != '\r') end++;
        return new string(' ', end) + text.Substring(end);
    }

    internal static System.Text.Encoding? ParseExternalFormat(LispObject spec, string who = "OPEN")
    {
        var enc = ParseExternalFormat(spec, out var newline, who);
        // Only file streams translate line ends; a process pipe would silently
        // keep LF, so asking for anything else there is an error.
        if (newline != NewlineStyle.Lf)
            throw new LispErrorException(new LispError(
                $"{who}: a line end other than :LF is not supported here: {spec}"));
        return enc;
    }

    /// <summary>ParseExternalFormat that also reports the line end the designator
    /// asks for. A list designator may carry :NEWLINE (SBCL) or :EOL-STYLE
    /// (LispWorks, ABCL, flexi-streams) with :LF, :CRLF or :CR among its options,
    /// e.g. (:latin-1 :newline :crlf). Without one, the line end is :LF: #\Newline
    /// is the single LF byte it has always been, on every OS.</summary>
    internal static System.Text.Encoding? ParseExternalFormat(LispObject spec, out NewlineStyle newline,
                                                              string who = "OPEN")
    {
        var enc = ParseExternalFormatCore(spec, out newline, who);
        // (name :replacement #\? ...) says what an undecodable byte and an
        // unencodable character become, in place of the encoding's own default.
        if (enc != null && spec is Cons opts)
            for (var rest = opts.Cdr; rest is Cons k && k.Cdr is Cons v; rest = v.Cdr)
                if (k.Car is Symbol ks && ks.Name == "REPLACEMENT" && v.Car is LispChar rc)
                {
                    var repl = rc.Value.ToString();
                    var copy = (System.Text.Encoding)enc.Clone();
                    copy.EncoderFallback = new System.Text.EncoderReplacementFallback(repl);
                    copy.DecoderFallback = new System.Text.DecoderReplacementFallback(repl);
                    return copy;
                }
        return enc;
    }

    private static System.Text.Encoding? ParseExternalFormatCore(LispObject spec, out NewlineStyle newline,
                                                                 string who)
    {
        newline = NewlineStyle.Lf;
        if (spec is Cons opts)
        {
            // Options follow the name: (name . plist), or (:code-page N . plist).
            LispObject rest = opts.Cdr;
            if (opts.Car is Symbol os && os.Name == "CODE-PAGE" && rest is Cons rc) rest = rc.Cdr;
            for (; rest is Cons k && k.Cdr is Cons v; rest = v.Cdr)
            {
                if (k.Car is not Symbol ks || (ks.Name != "NEWLINE" && ks.Name != "EOL-STYLE"))
                    continue;
                newline = v.Car is Symbol vs ? vs.Name switch
                {
                    "LF" => NewlineStyle.Lf,
                    "CRLF" => NewlineStyle.Crlf,
                    "CR" => NewlineStyle.Cr,
                    _ => throw BadNewline(spec, who)
                } : throw BadNewline(spec, who);
            }
        }
        // (:code-page N) names a code page by number.
        if (spec is Cons cp && cp.Car is Symbol cps && cps.Name == "CODE-PAGE")
        {
            if (cp.Cdr is Cons cpn && cpn.Car is Fixnum n && n.Value > 0 && n.Value <= 65535)
                return CodePageEncoding((int)n.Value, $"(:CODE-PAGE {n.Value})", who);
            throw new LispErrorException(new LispError(
                $"{who}: (:CODE-PAGE N) needs a code page number, got {spec}"));
        }
        // A list designator carries options after the name, e.g. (:utf-8 :replacement #\?).
        if (spec is Cons c) spec = c.Car;
        string name = spec switch
        {
            Symbol s => s.Name,
            LispString ls => ls.Value.ToUpperInvariant(),
            _ => spec.ToString()?.ToUpperInvariant() ?? ""
        };
        switch (name)
        {
            case "DEFAULT": return null;
            case "UTF-8": case "UTF8": return new System.Text.UTF8Encoding(false);
            case "LATIN-1": case "LATIN1": case "ISO-8859-1": case "ISO8859-1":
                return System.Text.Encoding.GetEncoding(28591);
            case "ASCII": case "US-ASCII": return System.Text.Encoding.ASCII;
            case "UTF-16": case "UTF16": case "UCS-2": case "UCS2":
                return System.Text.Encoding.Unicode;
            case "UTF-16BE": case "UTF16BE":
                return new System.Text.UnicodeEncoding(bigEndian: true, byteOrderMark: false);
            case "UTF-16LE": case "UTF16LE":
                return new System.Text.UnicodeEncoding(bigEndian: false, byteOrderMark: false);
            case "UTF-32": case "UTF32": case "UCS-4": case "UCS4":
                return System.Text.Encoding.UTF32;
            case "UTF-32LE": case "UTF32LE":
                return new System.Text.UTF32Encoding(bigEndian: false, byteOrderMark: false);
            case "UTF-32BE": case "UTF32BE":
                return new System.Text.UTF32Encoding(bigEndian: true, byteOrderMark: false);
        }
        if (CodePageOfName(name) is int page)
            return CodePageEncoding(page, name, who);
        // Escape hatch: a name .NET itself knows (IANA / Windows names).
        EnsureCodePages();
        try
        {
            var enc = System.Text.Encoding.GetEncoding(name);
            return CodePageEncoding(enc.CodePage, name, who);
        }
        catch (ArgumentException) { }
        catch (NotSupportedException) { }
        throw new LispErrorException(new LispError(
            $"{who}: unsupported external format: {name}"));
    }

    private static LispErrorException BadNewline(LispObject spec, string who) =>
        new(new LispError($"{who}: the line end must be :LF, :CRLF or :CR: {spec}"));

    /// <summary>SBCL's external-format names (plus common aliases) and the code page
    /// each one means. CPnnnn and WINDOWS-nnnn are read as the number itself.</summary>
    private static readonly Dictionary<string, int> CodePageNames = new()
    {
        ["SHIFT_JIS"] = 932, ["SHIFT-JIS"] = 932, ["SJIS"] = 932,
        ["WINDOWS-31J"] = 932, ["MS932"] = 932,
        ["EUC-JP"] = 51932, ["EUCJP"] = 51932,
        ["ISO-2022-JP"] = 50220,
        ["GBK"] = 936,
        ["BIG5"] = 950,
        ["EUC-KR"] = 51949, ["EUCKR"] = 51949,
        ["KOI8-R"] = 20866, ["KOI8R"] = 20866,
        ["KOI8-U"] = 21866, ["KOI8U"] = 21866,
        ["LATIN-2"] = 28592, ["LATIN2"] = 28592,
        ["LATIN-3"] = 28593, ["LATIN3"] = 28593,
        ["LATIN-4"] = 28594, ["LATIN4"] = 28594,
        ["LATIN-5"] = 28599, ["LATIN5"] = 28599,
        ["LATIN-7"] = 28603, ["LATIN7"] = 28603,
        ["LATIN-9"] = 28605, ["LATIN9"] = 28605,
    };

    private static int? CodePageOfName(string name)
    {
        if (CodePageNames.TryGetValue(name, out int page)) return page;
        string? digits =
            name.StartsWith("CP", StringComparison.Ordinal) ? name.Substring(2)
            : name.StartsWith("WINDOWS-", StringComparison.Ordinal) ? name.Substring(8)
            : null;
        if (digits != null && digits.Length > 0 && digits.Length <= 5
            && digits.All(char.IsDigit))
            return int.Parse(digits, System.Globalization.CultureInfo.InvariantCulture);
        // ISO-8859-N / ISO8859-N: .NET provides N = 2..9, 13 and 15 as 28590 + N
        // (13 and 15 are 28603 and 28605).
        string? iso =
            name.StartsWith("ISO-8859-", StringComparison.Ordinal) ? name.Substring(9)
            : name.StartsWith("ISO8859-", StringComparison.Ordinal) ? name.Substring(8)
            : null;
        if (iso != null && int.TryParse(iso, System.Globalization.NumberStyles.None,
                                        System.Globalization.CultureInfo.InvariantCulture,
                                        out int part))
        {
            if (part >= 1 && part <= 9) return 28590 + part;
            if (part == 13) return 28603;
            if (part == 15) return 28605;
        }
        return null;
    }

    /// <summary>The encoding for code page <paramref name="page"/>, with replacement
    /// fallbacks instead of best-fit (see ParseExternalFormat).</summary>
    private static System.Text.Encoding CodePageEncoding(int page, string label, string who)
    {
        // 65001 through GetEncoding carries a BOM preamble that StreamWriter would
        // write; :utf-8 never does.
        if (page == 65001) return new System.Text.UTF8Encoding(false);
        EnsureCodePages();
        try
        {
            return System.Text.Encoding.GetEncoding(page,
                new System.Text.EncoderReplacementFallback("?"),
                new System.Text.DecoderReplacementFallback("\uFFFD"));
        }
        catch (Exception ex) when (ex is ArgumentException || ex is NotSupportedException)
        {
            throw new LispErrorException(new LispError(
                $"{who}: unsupported external format: {label} (code page {page} is not available)"));
        }
    }

    /// <summary>Makes the legacy code pages (932, 936, 1251, ...) visible to
    /// Encoding.GetEncoding. Done on first use rather than at startup so a process
    /// that never asks for one (including an application embedding the runtime) keeps
    /// the framework's encoding set; registering changes what Console picks for a
    /// non-UTF-8 console code page.</summary>
    private static void EnsureCodePages() => _ = CodePagesRegistration.Done;

    private static class CodePagesRegistration
    {
        internal static readonly bool Done = Register();
        private static bool Register()
        {
            System.Text.Encoding.RegisterProvider(System.Text.CodePagesEncodingProvider.Instance);
            return true;
        }
    }

    // Character file input goes through ByteTrackingReader so FILE-POSITION can
    // report the byte offset of the next character. A StreamReader cannot: its
    // BaseStream.Position is where the buffer was filled to, which is the whole
    // file after one READ-CHAR.
    //
    // With an explicit encoding, BOM sniffing must be off: a latin-1 file whose
    // first bytes happen to look like a BOM would otherwise be decoded as UTF-8.
    // Without one, StreamReader's default sniffed the mark, so the same sniffing
    // happens here rather than silently losing it.
    //
    // A binary stream has no text and so no byte order mark: its leading bytes
    // are data, and READ-BYTE / READ-SEQUENCE / FILE-POSITION must see all of
    // them. Only a character stream sniffs and skips the mark.
    private static ByteTrackingReader MakeReader(System.IO.Stream s, System.Text.Encoding? enc,
                                                 bool binary, NewlineStyle newline)
    {
        if (binary)
            return new ByteTrackingReader(s, enc ?? new System.Text.UTF8Encoding(false),
                                          skipPreamble: false);
        var r = enc == null ? new ByteTrackingReader(s, SniffEncoding(s), skipPreamble: true)
                            // An encoding that writes a byte order mark (:UTF-16, :UTF-32 without an
                            // endianness) has it consumed on reading too; the others have none to skip.
                            : new ByteTrackingReader(s, enc, skipPreamble: enc.GetPreamble().Length > 0);
        r.Newline = newline;
        return r;
    }

    /// <summary>True when an OPEN :ELEMENT-TYPE names a binary (non-character)
    /// stream. Null is the default, CHARACTER. Matches IsBinaryStream.</summary>
    private static bool IsBinaryElementType(LispObject? elementType)
    {
        if (elementType == null) return false;
        if (elementType is Symbol sym)
            return sym.Name is not ("CHARACTER" or "BASE-CHAR" or "STANDARD-CHAR");
        return true;
    }

    /// <summary>The encoding a byte order mark names, or UTF-8 when there is none --
    /// what StreamReader's default constructor decides. The mark itself is left in
    /// place; the reader consumes it, so that its byte count starts after it.</summary>
    private static System.Text.Encoding SniffEncoding(System.IO.Stream s)
    {
        if (!s.CanSeek) return new System.Text.UTF8Encoding(false);
        long at = s.Position;
        var head = new byte[4];
        int n = s.Read(head, 0, 4);
        s.Position = at;
        if (n >= 4 && head[0] == 0xFF && head[1] == 0xFE && head[2] == 0 && head[3] == 0)
            return new System.Text.UTF32Encoding(bigEndian: false, byteOrderMark: true);
        if (n >= 4 && head[0] == 0 && head[1] == 0 && head[2] == 0xFE && head[3] == 0xFF)
            return new System.Text.UTF32Encoding(bigEndian: true, byteOrderMark: true);
        if (n >= 3 && head[0] == 0xEF && head[1] == 0xBB && head[2] == 0xBF)
            return new System.Text.UTF8Encoding(encoderShouldEmitUTF8Identifier: true);
        if (n >= 2 && head[0] == 0xFF && head[1] == 0xFE)
            return new System.Text.UnicodeEncoding(bigEndian: false, byteOrderMark: true);
        if (n >= 2 && head[0] == 0xFE && head[1] == 0xFF)
            return new System.Text.UnicodeEncoding(bigEndian: true, byteOrderMark: true);
        return new System.Text.UTF8Encoding(false);
    }

    private static StreamWriter MakeWriter(System.IO.Stream s, System.Text.Encoding? enc,
                                           NewlineStyle newline)
    {
        var w = enc == null ? new ColumnStreamWriter(s) : new ColumnStreamWriter(s, enc);
        w.Newline = newline;
        return w;
    }

    private static readonly string[] s_ifExistsValues =
        { "NIL", "ERROR", "NEW-VERSION", "RENAME", "RENAME-AND-DELETE", "OVERWRITE", "APPEND", "SUPERSEDE", "DEFAULT" };
    private static readonly string[] s_ifDoesNotExistValues = { "NIL", "ERROR", "CREATE", "DEFAULT" };

    /// <summary>OPEN accepts only the values CLHS lists for :IF-EXISTS and :IF-DOES-NOT-EXIST.</summary>
    private static void CheckOpenOption(string name, LispObject value, string[] allowed)
    {
        if (Array.IndexOf(allowed, name) >= 0) return;
        var members = new List<LispObject> { Startup.Sym("MEMBER") };
        foreach (var a in allowed)
            if (a != "DEFAULT") members.Add(a == "NIL" ? Nil.Instance : Startup.Keyword(a));
        throw new LispErrorException(new LispTypeError("OPEN: invalid option value", value, List(members.ToArray())));
    }

    /// <summary>The byte stream under an :IF-EXISTS :APPEND output stream. Where
    /// the OS offers it, every write lands at the then-current end of file even
    /// with other appenders (see AppendFileStream). Elsewhere, seek to the end
    /// once, which is right only while this is the sole writer.</summary>
    private static System.IO.Stream OpenForAppend(string filePath, bool create)
    {
        var s = AppendFileStream.TryOpen(filePath, create);
        if (s != null) return s;
        var fs = new FileStream(filePath, create ? FileMode.OpenOrCreate : FileMode.Open,
                                FileAccess.Write, FileShare.ReadWrite);
        fs.Seek(0, SeekOrigin.End);
        return fs;
    }

    public static LispObject OpenFile(LispObject path, LispObject[] options)
    {
        try
        {
            return OpenFileCore(path, options);
        }
        catch (Exception ex) when (ex is System.IO.IOException or UnauthorizedAccessException
                                   or ArgumentException or NotSupportedException)
        {
            // The file system refused (missing directory, permission, too many
            // open files, a name the host cannot hold ...): OPEN signals
            // FILE-ERROR for these, not a generic error, so that handlers for
            // FILE-ERROR see them.
            var failedPath = path is LispPathname ? path
                : path is LispFileStream pfs ? LispPathname.FromString(pfs.FilePath)
                : LispPathname.FromString(ResolvePhysicalPath(path));
            var err = new LispError($"OPEN: unable to open {FormatObject(failedPath, true)}: {FsFailureReason(ex)}");
            err.ConditionTypeName = "FILE-ERROR";
            err.FileErrorPathnameRef = failedPath;
            throw new LispErrorException(err);
        }
    }

    // A short Lisp-side reason for a refused file system call, instead of the
    // host library's message text.
    internal static string FsFailureReason(Exception ex) => ex switch
    {
        FileNotFoundException or DirectoryNotFoundException => "no such file or directory",
        UnauthorizedAccessException => "permission denied",
        PathTooLongException => "file name too long",
        ArgumentException or NotSupportedException => "invalid file name",
        IOException => StripHostPathSuffix(ex.Message),
        _ => ex.Message,
    };

    // The host's strerror-style text without its trailing " : '/host/path'" part,
    // in lower case like the other reasons ("Read-only file system : '/x'" ->
    // "read-only file system").
    private static string StripHostPathSuffix(string msg)
    {
        int i = msg.IndexOf(" : '", StringComparison.Ordinal);
        if (i >= 0) msg = msg.Substring(0, i);
        msg = msg.TrimEnd(' ', '.');
        return msg.Length > 1 && char.IsUpper(msg[0]) && char.IsLower(msg[1])
            ? char.ToLowerInvariant(msg[0]) + msg.Substring(1) : msg;
    }

    private static readonly string[] OpenKeys =
        { "DIRECTION", "ELEMENT-TYPE", "IF-EXISTS", "IF-DOES-NOT-EXIST", "EXTERNAL-FORMAT" };

    private static LispObject OpenFileCore(LispObject path, LispObject[] options)
    {
        // Checked here, not on the function object: compiled calls to OPEN come
        // straight to OpenFile.
        CheckNoUnknownKeys("OPEN", options, 0, OpenKeys);
        // A wild pathname names no single file: FILE-ERROR (the quoted spelling,
        // "star\\*name", is the literal file).
        if (path is LispPathname wildPn ? HasWildComponent(wildPn)
            : path is LispString wildStr && !IsLogicalPathnameString(wildStr.Value)
              && HasWildComponent(LispPathname.FromString(wildStr.Value)))
        {
            var wildPath = path as LispPathname ?? LispPathname.FromString(((LispString)path).Value);
            var wildErr = new LispError($"OPEN: wild pathname not allowed: {wildPath.ToNamestring()}");
            wildErr.ConditionTypeName = "FILE-ERROR";
            wildErr.FileErrorPathnameRef = wildPath;
            throw new LispErrorException(wildErr);
        }
        string filePath = ResolvePhysicalPath(path);

        // Resolve the original pathname object for storing on the stream
        LispPathname? originalPathname = null;
        if (path is LispPathname pn) originalPathname = pn;
        else if (path is LispString ps) originalPathname = FromNamestring(ps.Value);
        else if (path is LispVector pv && pv.IsCharVector)
            originalPathname = FromNamestring(pv.ToCharString());
        else if (path is LispFileStream pfs)
            originalPathname = pfs.OriginalPathname ?? LispPathname.FromString(pfs.FilePath);

        string direction = "INPUT";
        LispObject directionDatum = Nil.Instance;
        bool bivalent = false;   // :element-type :default: bytes and characters
        string ifExists = "DEFAULT";
        string ifDoesNotExist = "DEFAULT";
        LispObject? elementType = null; // null means CHARACTER
        LispObject? externalFormat = null; // null means :default
        System.Text.Encoding? encoding = null;
        NewlineStyle newline = NewlineStyle.Lf;
        var seenKeys = new HashSet<string>(StringComparer.Ordinal);

        for (int j = 0; j < options.Length - 1; j += 2)
        {
            string key = options[j] switch
            {
                Symbol s => s.Name,
                _ => options[j].ToString()
            };
            if (!seenKeys.Add(key)) continue;
            if (key == "ELEMENT-TYPE")
            {
                var etVal = options[j + 1];
                // :element-type DEFAULT means CHARACTER per CLHS
                if (etVal is Symbol etSym && etSym.Name == "DEFAULT")
                { elementType = null; bivalent = true; }
                else
                {
                    if (etVal is Symbol etUnknown && IsUnknownTypeSymbol(etUnknown)) throw UnknownTypeSpecifier(etVal);
                    elementType = etVal;
                }
                continue;
            }
            if (key == "EXTERNAL-FORMAT")
            {
                var efVal = options[j + 1];
                encoding = ParseExternalFormat(efVal, out newline);
                // A bare :DEFAULT reports as :DEFAULT; a list keeps its options
                // (the line end) even with the default encoding.
                externalFormat = encoding == null && efVal is not Cons ? null : efVal;
                continue;
            }
            string val = options[j + 1] switch
            {
                Symbol s => s.Name,
                Nil => "NIL",
                _ => options[j + 1].ToString()
            };
            switch (key)
            {
                case "DIRECTION": direction = val; directionDatum = options[j + 1]; break;
                case "IF-EXISTS":
                    CheckOpenOption(val, options[j + 1], s_ifExistsValues);
                    ifExists = val; break;
                case "IF-DOES-NOT-EXIST":
                    CheckOpenOption(val, options[j + 1], s_ifDoesNotExistValues);
                    ifDoesNotExist = val; break;
            }
        }

        // CLHS: :NEW-VERSION for a :NEWEST version, :ERROR for any other version.
        if (ifExists == "DEFAULT")
        {
            bool newest = originalPathname?.Version is Symbol vs
                && vs.Name == "NEWEST" && vs.HomePackage?.Name == "KEYWORD";
            if (direction == "OUTPUT" || direction == "IO")
                ifExists = newest ? "NEW-VERSION" : "ERROR";
            else
                ifExists = "ERROR"; // not used for input/probe, but set a safe value
        }

        // Resolve default if-does-not-exist based on direction and if-exists
        if (ifDoesNotExist == "DEFAULT")
        {
            if (direction == "INPUT")
                ifDoesNotExist = "ERROR";
            else if (direction == "OUTPUT" || direction == "IO")
            {
                if (ifExists == "OVERWRITE" || ifExists == "APPEND")
                    ifDoesNotExist = "ERROR";
                else
                    ifDoesNotExist = "CREATE";
            }
            else // PROBE
                ifDoesNotExist = "NIL";
        }

        bool binaryElement = IsBinaryElementType(elementType);
        switch (direction)
        {
            case "INPUT":
            {
                if (!File.Exists(filePath) && ifDoesNotExist != "CREATE")
                {
                    if (ifDoesNotExist == "NIL") return Nil.Instance;
                    var err = new LispError(Directory.Exists(filePath)
                        ? $"Cannot open a directory for input: {filePath}"
                        : $"File not found: {filePath}");
                    err.ConditionTypeName = "FILE-ERROR";
                    err.FileErrorPathnameRef = path is LispPathname ? path : (LispObject)LispPathname.FromString(filePath);
                    throw new LispErrorException(err);
                }
                // CLHS: :IF-DOES-NOT-EXIST :CREATE makes an empty file and goes on
                // as if it had existed; :IF-EXISTS does not apply to :INPUT.
                var inMode = ifDoesNotExist == "CREATE" ? FileMode.OpenOrCreate : FileMode.Open;
                var netFsIn = new FileStream(filePath, inMode, FileAccess.Read, FileShare.ReadWrite);
                var reader = MakeReader(netFsIn, encoding, binaryElement, newline);
                var fs = new LispFileStream(reader, filePath);
                fs.ElementType = elementType; fs.Bivalent = bivalent;
                fs.ExternalFormat = externalFormat;
                fs.OriginalPathname = originalPathname;
                return fs;
            }
            case "OUTPUT":
            {
                bool fileExisted = File.Exists(filePath);
                string? backupPath = null;
                string? abortDeletePath = null;
                bool keepBackup = false;
                if (fileExisted)
                {
                    switch (ifExists)
                    {
                        case "SUPERSEDE":
                        case "NEW-VERSION":
                        case "RENAME-AND-DELETE":
                            CheckNotReadOnly(filePath);
                            backupPath = SupersedeBackupPath(filePath);
                            Compat.MoveFile(filePath, backupPath, overwrite: true);
                            abortDeletePath = filePath;
                            break;
                        case "RENAME":
                            backupPath = RenameBackupPath(filePath);
                            Compat.MoveFile(filePath, backupPath, overwrite: true);
                            abortDeletePath = filePath;
                            keepBackup = true;
                            break;
                        case "OVERWRITE":
                        {
                            var netFs = new FileStream(filePath, FileMode.Open, FileAccess.Write, FileShare.ReadWrite);
                            var writer = MakeWriter(netFs, encoding, newline);
                            var ofs = new LispFileStream(writer, filePath);
                            ofs.ElementType = elementType; ofs.Bivalent = bivalent;
                            ofs.ExternalFormat = externalFormat;
                            ofs.OriginalPathname = originalPathname;
                            return ofs;
                        }
                        case "APPEND":
                        {
                            long appendBase0 = new FileInfo(filePath).Length;
                            var writer = MakeWriter(OpenForAppend(filePath, create: false), encoding, newline);
                            var ofs = new LispFileStream(writer, filePath);
                            ofs.ElementType = elementType; ofs.Bivalent = bivalent;
                            ofs.ExternalFormat = externalFormat;
                            ofs.OriginalPathname = originalPathname;
                            ofs.AbortTruncateLength = appendBase0;
                            return ofs;
                        }
                        case "NIL": return Nil.Instance;
                        case "ERROR":
                        {
                            var err = new LispError($"File already exists: {filePath}");
                            err.ConditionTypeName = "FILE-ERROR";
                            err.FileErrorPathnameRef = path is LispPathname ? path : (LispObject)LispPathname.FromString(filePath);
                            throw new LispErrorException(err);
                        }
                        default: break;
                    }
                }
                else
                {
                    if (ifDoesNotExist == "NIL")
                        return Nil.Instance;
                    else if (ifDoesNotExist == "ERROR")
                    {
                        var err = new LispError($"File does not exist: {filePath}");
                        err.ConditionTypeName = "FILE-ERROR";
                        err.FileErrorPathnameRef = path is LispPathname ? path : (LispObject)LispPathname.FromString(filePath);
                        throw new LispErrorException(err);
                    }
                }
                {
                    // :IF-EXISTS :APPEND with a missing file: another appender may
                    // create it between the check above and here, and FileMode.Create
                    // would then truncate what it wrote. Open appending, creating.
                    long appendBase = ifExists == "APPEND" && File.Exists(filePath) ? new FileInfo(filePath).Length : -1;
                    System.IO.Stream netFsOut = ifExists == "APPEND"
                        ? OpenForAppend(filePath, create: true)
                        : CreateForOutput(filePath);
                    var writer = MakeWriter(netFsOut, encoding, newline);
                    var fs = new LispFileStream(writer, filePath);
                    fs.ElementType = elementType; fs.Bivalent = bivalent;
                    fs.ExternalFormat = externalFormat;
                    fs.OriginalPathname = originalPathname;
                    fs.AbortDeletePath = abortDeletePath ?? (fileExisted ? null : filePath);
                    fs.BackupPath = backupPath;
                    fs.KeepBackup = keepBackup;
                    if (ifExists == "APPEND") fs.AbortTruncateLength = appendBase;
                    return fs;
                }
            }
            case "IO":
            {
                bool fileExists = File.Exists(filePath);
                string? backupPath = null;
                string? abortDeletePath = null;
                bool keepBackup = false;
                if (fileExists)
                {
                    switch (ifExists)
                    {
                        case "NIL": return Nil.Instance;
                        case "ERROR":
                        {
                            var err = new LispError($"File already exists: {filePath}");
                            err.ConditionTypeName = "FILE-ERROR";
                            err.FileErrorPathnameRef = path is LispPathname ? path : (LispObject)LispPathname.FromString(filePath);
                            throw new LispErrorException(err);
                        }
                        case "SUPERSEDE":
                        case "NEW-VERSION":
                        case "RENAME-AND-DELETE":
                        case "RENAME":
                        {
                            if (ifExists == "RENAME")
                            {
                                backupPath = RenameBackupPath(filePath);
                                keepBackup = true;
                            }
                            else
                            {
                                CheckNotReadOnly(filePath);
                                backupPath = SupersedeBackupPath(filePath);
                            }
                            Compat.MoveFile(filePath, backupPath, overwrite: true);
                            abortDeletePath = filePath;
                            var netFsTrunc = CreateForOutput(filePath, FileAccess.ReadWrite);
                            var readerTrunc = MakeReader(netFsTrunc, encoding, binaryElement, newline);
                            var writerTrunc = MakeWriter(netFsTrunc, encoding, newline); writerTrunc.AutoFlush = true;
                            var fsTrunc = new LispFileStream(readerTrunc, writerTrunc, filePath);
                            fsTrunc.ElementType = elementType; fsTrunc.Bivalent = bivalent;
                            fsTrunc.ExternalFormat = externalFormat;
                            fsTrunc.OriginalPathname = originalPathname;
                            fsTrunc.AbortDeletePath = abortDeletePath;
                            fsTrunc.BackupPath = backupPath;
                            fsTrunc.KeepBackup = keepBackup;
                            return fsTrunc;
                        }
                        case "OVERWRITE":
                            break; // Open existing, don't truncate
                        case "APPEND":
                        {
                            // Open for append + read
                            var netFs = new FileStream(filePath, FileMode.Open, FileAccess.ReadWrite, FileShare.ReadWrite, FileBufferSize);
                            netFs.Seek(0, SeekOrigin.End); // Position at end for append
                            var reader = MakeReader(netFs, encoding, binaryElement, newline);
                            var writer = MakeWriter(netFs, encoding, newline); writer.AutoFlush = true;
                            var afs = new LispFileStream(reader, writer, filePath);
                            afs.ElementType = elementType; afs.Bivalent = bivalent;
                            afs.ExternalFormat = externalFormat;
                            afs.OriginalPathname = originalPathname;
                            return afs;
                        }
                        default: break;
                    }
                }
                else
                {
                    switch (ifDoesNotExist)
                    {
                        case "NIL": return Nil.Instance;
                        case "ERROR":
                        {
                            var err = new LispError($"File does not exist: {filePath}");
                            err.ConditionTypeName = "FILE-ERROR";
                            err.FileErrorPathnameRef = path is LispPathname ? path : (LispObject)LispPathname.FromString(filePath);
                            throw new LispErrorException(err);
                        }
                        default: break; // CREATE - fall through
                    }
                }
                {
                    var netFs = new FileStream(filePath, FileMode.OpenOrCreate, FileAccess.ReadWrite, FileShare.ReadWrite, FileBufferSize);
                    var reader = MakeReader(netFs, encoding, binaryElement, newline);
                    var writer = MakeWriter(netFs, encoding, newline); writer.AutoFlush = true;
                    var fs = new LispFileStream(reader, writer, filePath);
                    fs.ElementType = elementType; fs.Bivalent = bivalent;
                    fs.ExternalFormat = externalFormat;
                    fs.OriginalPathname = originalPathname;
                    fs.AbortDeletePath = fileExists ? null : filePath;
                    return fs;
                }
            }
            case "PROBE":
            {
                if (!File.Exists(filePath))
                {
                    switch (ifDoesNotExist)
                    {
                        case "NIL": return Nil.Instance;
                        case "ERROR":
                        {
                            var err = new LispError($"File does not exist: {filePath}");
                            err.ConditionTypeName = "FILE-ERROR";
                            err.FileErrorPathnameRef = path is LispPathname ? path : (LispObject)LispPathname.FromString(filePath);
                            throw new LispErrorException(err);
                        }
                        case "CREATE":
                        {
                            // Create the file
                            File.Create(filePath).Close();
                            break;
                        }
                        default: return Nil.Instance;
                    }
                }
                var probeStream = new LispFileStream(filePath);
                probeStream.IsClosed = true;
                probeStream.ElementType = elementType; probeStream.Bivalent = bivalent;
                probeStream.OriginalPathname = originalPathname;
                return probeStream;
            }
            default:
                throw new LispErrorException(new LispTypeError($"OPEN: invalid direction {direction}", directionDatum,
                    List(Startup.Sym("MEMBER"), Startup.Keyword("INPUT"), Startup.Keyword("OUTPUT"), Startup.Keyword("IO"), Startup.Keyword("PROBE"))));
        }
    }

    public static LispObject CloseStream(LispObject stream) => CloseStreamWithAbort(stream, abort: false);

    /// <summary>(CLOSE stream) with no keyword: what the compiler calls, with no argument array.</summary>
    public static LispObject CloseStream1(LispObject stream)
    {
        // A program that defined methods on CLOSE (Gray streams: :BEFORE, :AFTER, its own method) has made it a
        // generic function; the call goes through that, as the named call it replaces did.
        if ((_closeSym ??= Startup.Sym("CLOSE")).Function is GenericFunction gf)
        {
            var r = gf.Invoke1(stream);
            return r;
        }
        return CloseStreamWithAbort(stream, false);
    }
    private static Symbol? _closeSym;

    public static LispObject CloseStreamWithAbort(LispObject stream, bool abort)
    {
        if (stream is LispStream ls && ls.IsClosed) return T.Instance;

        if (stream is LispFileStream fs)
        {
            fs.Close();
            if (abort) AbortFileStream(fs);
            else CommitFileStream(fs);
            return T.Instance;
        }
        if (stream is LispInputStream ins) { ins.IsClosed = true; try { ins.Reader.Close(); } catch (ObjectDisposedException) { } return T.Instance; }
        if (stream is LispOutputStream outs) { outs.IsClosed = true; try { outs.Writer.Close(); } catch (ObjectDisposedException) { } return T.Instance; }
        if (stream is LispBidirectionalStream bidi)
        {
            bidi.IsClosed = true;
            // Writer first: both halves may sit on one .NET stream, and closing
            // the reader first would dispose it under unflushed output.
            try { bidi.Writer.Close(); } catch (ObjectDisposedException) { } catch (IOException) { }
            try { bidi.Reader.Close(); } catch (ObjectDisposedException) { }
            return T.Instance;
        }
        if (stream is LispBinaryStream bin)
        {
            bin.IsClosed = true;
            try { if (bin.BaseStream.CanWrite) bin.BaseStream.Flush(); }
            catch (ObjectDisposedException) { } catch (IOException) { }
            bin.BaseStream.Dispose();
            return T.Instance;
        }
        if (stream is LispStream ls2) ls2.IsClosed = true;
        else if (stream is LispInstance gi && IsGrayStream(gi)) MarkGrayClosed(gi);
        else throw new LispErrorException(new LispTypeError("CLOSE: not a stream", stream, Startup.Sym("STREAM")));
        return T.Instance;
    }

    public static LispObject OpenStreamP(LispObject stream)
    {
        if (stream is LispStream ls)
            return ls.IsClosed ? Nil.Instance : T.Instance;
        if (stream is LispInstance gi && GrayKinds(gi.Class) != 0)
            return IsGrayClosed(gi) ? Nil.Instance : T.Instance;
        throw new LispErrorException(new LispTypeError("OPEN-STREAM-P: not a stream", stream, Startup.Sym("STREAM")));
    }

    public static LispObject ReadCharNoHang(LispObject streamObj, LispObject eofErrorP, LispObject eofValue)
        => GuardStreamIO(streamObj, streamObj, eofErrorP, eofValue,
                         static (st, ee, ev) => ReadCharNoHangUnguarded(st, ee, ev));

    private static LispObject ReadCharNoHangUnguarded(LispObject streamObj, LispObject eofErrorP, LispObject eofValue)
    {
        // A Gray stream answers through STREAM-READ-CHAR-NO-HANG: a character,
        // NIL when none is ready, :EOF at the end. ResolveLispStream would read
        // standard input instead.
        if (streamObj is LispInstance grIn && IsGrayStream(grIn))
        {
            var fn = GrayStreamLookup.GrayOrCl("STREAM-READ-CHAR-NO-HANG")
                ?? throw new LispErrorException(new LispError("Gray stream: STREAM-READ-CHAR-NO-HANG not defined"));
            var r = CallForPrimary(fn, grIn);
            if (r is Symbol es && es.Name == "EOF")
            {
                if (IsTruthy(eofErrorP)) throw new LispErrorException(MakeEndOfFileError(streamObj));
                return eofValue;
            }
            return r;
        }
        if (streamObj is LispSynonymStream) RequireInputDirection(streamObj, "READ-CHAR-NO-HANG");
        CheckCharacterInput(streamObj);
        var lispStream = ResolveLispStream(streamObj);
        if (lispStream.UnreadCharValue != -1)
        {
            char ch = (char)lispStream.UnreadCharValue;
            lispStream.UnreadCharValue = -1;
            return LispChar.Make(ch);
        }
        TextReader reader = GetTextReader(streamObj);
        // Nothing has arrived on a socket yet: no character, and not end of file.
        // Peek would wait for the peer (see LISTEN).
        if (reader is BivalentStreamReader bsr && bsr.DataReady() == false)
            return Nil.Instance;
        if (StdinNotReady(reader))
            return Nil.Instance;
        // For string streams and most .NET streams, Peek tells us if data is available
        int p = reader.Peek();
        if (p == -1)
        {
            if (eofErrorP is not Nil)
                throw new LispErrorException(MakeEndOfFileError(streamObj));
            return eofValue;
        }
        int c = reader.Read();
        return LispChar.Make((char)c);
    }

    /// <summary>Set by the host that owns standard input: false when reading it now
    /// would wait for the user or the writer end of a pipe, true when a character
    /// or the end of input is available, null when it cannot tell.</summary>
    public static Func<bool?>? StdinDataReady;
    /// <summary>READ-BYTE on the process's standard input, installed by the CLI (null elsewhere).</summary>
    public static Func<int>? StdinReadByte;

    private static bool StdinNotReady(TextReader reader)
    {
        var ready = StdinDataReady;
        if (ready == null) return false;
        if (reader is EchoingTextReader er) reader = er.Inner;
        return reader == Console.In && ready() == false;
    }

    public static LispObject Listen(LispObject stream)
        => GuardStreamIO(stream, stream, static st => ListenUnguarded(st));

    /// <summary>The Gray stream an operation on STREAM lands on, following synonym,
    /// two-way and echo streams to their input (INPUT true) or output side; null
    /// when that side is not a Gray stream. Two-way streams of Gray streams are
    /// what connected-stream libraries build (cl-octet-streams), and LISTEN,
    /// CLEAR-INPUT, WRITE-BYTE and CLEAR-OUTPUT on them have to reach the
    /// components' generics as on SBCL.</summary>
    internal static LispInstance? GrayComponent(LispObject stream, bool input)
    {
        for (int depth = 0; depth < 64; depth++)
        {
            switch (stream)
            {
                case LispSynonymStream syn:
                    stream = DynamicBindings.Get(syn.Symbol);
                    continue;
                case LispTwoWayStream tw:
                    stream = input ? tw.InputStream : tw.OutputStream;
                    continue;
                case LispEchoStream es:
                    stream = input ? es.InputStream : es.OutputStream;
                    continue;
                case LispInstance gi:
                    return IsGrayStream(gi) ? gi : null;
                default:
                    return null;
            }
        }
        return null;
    }

    private static LispObject ListenUnguarded(LispObject stream)
    {
        // A Gray stream answers through STREAM-LISTEN (CLHS LISTEN, Gray protocol),
        // also as the input side of a two-way, echo or synonym stream. A character
        // already read back into the adapter a composite stream reads through
        // counts first.
        if (GrayComponent(stream, true) is LispInstance gli)
        {
            if (stream is LispTwoWayStream { ResolvedInputCache.UnreadCharValue: not -1 }
                || stream is LispEchoStream { ResolvedInputCache.UnreadCharValue: not -1 })
                return T.Instance;
            var listenFn = GrayStreamLookup.GrayOrCl("STREAM-LISTEN");
            if (listenFn != null)
                return IsTruthy(CallForPrimary(listenFn, gli)) ? T.Instance : Nil.Instance;
        }
        // Resolve stream designators
        var resolved = stream;
        if (resolved is LispSynonymStream syn)
            resolved = DynamicBindings.TryGet(syn.Symbol, out var val) ? val : syn.Symbol.Value;
        if (resolved is LispTwoWayStream tw)
            resolved = tw.InputStream;
        if (resolved is LispEchoStream echo)
            resolved = echo.InputStream;
        if (resolved is LispFileStream notInput && !notInput.IsInput)   // SBCL answers NIL for a string output stream
            throw new LispErrorException(new LispTypeError(
                "LISTEN: not an input stream", resolved, Startup.Sym("STREAM")));
        // Check unread-char buffer first
        if (resolved is LispStream ls && ls.UnreadCharValue != -1)
            return T.Instance;
        // Check concatenated stream: advance past exhausted component streams
        if (resolved is LispConcatenatedStream cs)
        {
            while (cs.CurrentIndex < cs.Streams.Length)
            {
                var result = Listen(cs.Streams[cs.CurrentIndex]);
                if (result is not Nil) return result;
                cs.CurrentIndex++;
            }
            return Nil.Instance;
        }
        // resolved is null only when a synonym stream names an unbound symbol,
        // which used to reach GetTextReader and fail as a raw .NET exception.
        if (resolved is null)
            throw new LispErrorException(new LispError(
                "LISTEN: synonym stream symbol has no value"));
        if (IsBinaryStream(resolved))
            return ListenBinary(resolved);
        TextReader reader = GetTextReader(resolved);
        // A socket has nothing to read yet more often than it is at end of file,
        // and Peek would wait for the peer: ask the socket instead. Code that
        // reads "what has arrived so far" loops on LISTEN (AllegroServe's
        // buffered streams do), and hung on the first request.
        if (reader is BivalentStreamReader bsr && bsr.DataReady() == false)
            return Nil.Instance;
        if (StdinNotReady(reader))
            return Nil.Instance;
        int p = reader.Peek();
        return p == -1 ? Nil.Instance : T.Instance;
    }

    /// <summary>LISTEN on a binary stream, which must not consume a byte to peek.</summary>
    private static LispObject ListenBinary(LispObject stream)
    {
        switch (stream)
        {
            case LispFileStream fs when fs.IsInput:
                if (fs.IsClosed) throw new LispErrorException(MakeStreamError(stream, "LISTEN"));
                return fs.InputReader is ByteTrackingReader btr && btr.HasReadableData()
                    ? T.Instance : Nil.Instance;
            case LispBinaryStream bin:
                if (bin.IsClosed) throw new LispErrorException(MakeStreamError(stream, "LISTEN"));
#if !NETSTANDARD2_0
                // A socket: input is ready when the operating system has some. Answering T for
                // every stream that cannot seek made a select loop built on LISTEN (usocket's
                // WAIT-FOR-INPUT, Lem's message-waiting-p) read forever from an idle connection.
                if ((bin.BaseStream is WriteBufferedStream wbs ? wbs.Inner : bin.BaseStream)
                    is InterruptibleSocketStream sock)
                    return sock.DataAvailable ? T.Instance : Nil.Instance;
#endif
                if (!bin.BaseStream.CanSeek) return T.Instance;
                return bin.BaseStream.Position < bin.BaseStream.Length ? T.Instance : Nil.Instance;
            case LispTwoWayStream tw: return ListenBinary(tw.InputStream);
            case LispEchoStream es: return ListenBinary(es.InputStream);
            case LispSynonymStream ss: return ListenBinary(DynamicBindings.Get(ss.Symbol));
            case LispConcatenatedStream cs:
                while (cs.CurrentIndex < cs.Streams.Length)
                {
                    var r = ListenBinary(cs.Streams[cs.CurrentIndex]);
                    if (r is not Nil) return r;
                    cs.CurrentIndex++;
                }
                return Nil.Instance;
            default:
                return T.Instance;
        }
    }

    public static LispObject ClearInput(LispObject stream)
    {
        // Gray input stream: trampoline to the stream-clear-input generic (which
        // has a default method), so a streamp=T instance is accepted rather than
        // rejected as "not a stream" (input-stream-p already answers T for it).
        // Binary gray streams included, for the same reason as force-output.
        if (GrayComponent(stream, true) is LispInstance gi)
        {
            CallForPrimary(GrayStreamLookup.GrayOrCl("STREAM-CLEAR-INPUT"), gi);
            return Nil.Instance;
        }
        // Validate: must be a stream designator (stream, nil, or t)
        if (stream is not (LispStream or Nil or T))
            throw new LispErrorException(new LispTypeError("CLEAR-INPUT: not a stream designator", stream, Startup.Sym("STREAM")));
        RequireOpen(ResolveInputWrappers(stream), "CLEAR-INPUT");
        // For most streams, this is a no-op in our implementation
        return Nil.Instance;
    }

    private static bool IsIntegerElementType(LispObject? et)
    {
        if (et == null) return false;
        // Quick path: standard binary element types
        if (et is Symbol s2 && (s2.Name is "UNSIGNED-BYTE" or "SIGNED-BYTE" or "BIT" or "INTEGER")) return true;
        if (et is Cons c && c.Car is Symbol sym &&
            (sym.Name is "UNSIGNED-BYTE" or "SIGNED-BYTE" or "INTEGER" or "MOD")) return true;
        // General: subtype of INTEGER but not CHARACTER
        if (et is Nil || et is T) return false;
        try { return Runtime.SubtypepClean(et, Startup.Sym("INTEGER")) is not Nil; } catch { return false; }
    }

    private static bool IsBinaryOutputStream(LispObject s) => s switch {
        LispBinaryStream => true,
        // A bivalent stream (BivalentStreamWriter) accepts both write-char and write-byte.
        LispBidirectionalStream bv => bv.Writer is BivalentStreamWriter,
        LispFileStream fs => fs.IsOutput && (fs.Bivalent || IsIntegerElementType(fs.ElementType)),
        LispBroadcastStream bs => bs.Streams.Length > 0 && IsBinaryOutputStream(bs.Streams[^1]),
        LispTwoWayStream tw => IsBinaryOutputStream(tw.OutputStream),
        LispEchoStream es => IsBinaryOutputStream(es.OutputStream),
        LispSynonymStream ss => IsBinaryOutputStream(DynamicBindings.Get(ss.Symbol)),
        _ => false
    };

    /// <summary>WRITE-BYTE calls the octet-file fast path answered (tests read it).</summary>
    [ThreadStatic] public static long WriteByteFastHits;

    public static LispObject WriteByte(LispObject byteObj, LispObject stream)
    {
        // An octet in range to a binary file stream of octets, the usual WRITE-BYTE: the byte to the .NET stream,
        // without the tests for each kind of stream the general path makes (each a call to the cast helper).
        if (byteObj is Fixnum fx && (ulong)fx.Value <= 255 && stream is LispFileStream fs && !fs.IsClosed && !fs.Bivalent
            && fs.OutputWriter is StreamWriter sw && fs.IsPlainU8())
        {
            try { sw.BaseStream.WriteByte((byte)fx.Value); }
            catch (System.IO.IOException ex) { throw StreamIOError(stream, ex); }
            catch (System.ObjectDisposedException ex) { throw StreamIOError(stream, ex); }
            fs.WriteByteHits++;
            return byteObj;
        }
        return GuardStreamIO(stream, byteObj, stream, static (b, st) => WriteByteUnguarded(b, st));
    }

    private static LispObject WriteByteUnguarded(LispObject byteObj, LispObject stream)
    {
        // Gray binary output stream: dispatch to the stream-write-byte generic,
        // also when it is the output side of a two-way, echo or synonym stream.
        if (GrayComponent(stream, false) is LispInstance gbo && IsGrayStream(gbo))
        {
            if (byteObj is not (Fixnum or Bignum))
                throw new LispErrorException(new LispTypeError("WRITE-BYTE: not an integer", byteObj));
            var fn = GrayStreamLookup.StreamWriteByte.Get()
                ?? throw new LispErrorException(new LispError("Gray stream: STREAM-WRITE-BYTE not defined"));
            CallForPrimary(fn, gbo, byteObj);
            return byteObj;
        }

        if (stream is not LispStream)
            throw new LispErrorException(new LispTypeError("WRITE-BYTE: not a stream", stream, Startup.Sym("STREAM")));
        if (!IsBinaryOutputStream(stream))
            throw new LispErrorException(new LispTypeError("WRITE-BYTE: not a binary output stream", stream, Startup.Sym("STREAM")));
        int width = GetBinaryFormat(stream, out bool signedElems);
        WriteBinaryElement(stream, byteObj, width, signedElems);
        return byteObj;
    }

    public static LispObject ReadByte(LispObject[] args)
    {
        if (args.Length < 1)
            throw new LispErrorException(new LispProgramError("READ-BYTE: requires at least 1 argument"));
        if (args.Length > 3) throw new LispErrorException(new LispProgramError($"READ-BYTE: wrong number of arguments: {args.Length} (expected 1-3)"));
        return ReadByteCore(args[0], args.Length < 2 || IsTruthy(args[1]),
                            args.Length >= 3 ? args[2] : Nil.Instance);
    }

    /// <summary>(READ-BYTE stream eof-error-p eof-value) for a call the compiler sees with
    /// its three arguments (the missing ones filled in): no argument array.</summary>
    /// <summary>Multi-byte UTF-8 characters read through the whole-sequence paths of a file reader (tests read them).</summary>
    [ThreadStatic] public static long Utf8DirectSequences;
    [ThreadStatic] public static long Utf16DirectUnits;
    [ThreadStatic] public static long InitialElementBlockFills;
    [ThreadStatic] public static long InitialContentsListFast;
    [ThreadStatic] public static long Utf16BlockChars;
    [ThreadStatic] public static long Utf8BlockChars;

    /// <summary>READ-BYTE calls the octet-file fast path answered (tests read it).</summary>
    [ThreadStatic] public static long ReadByteFastHits;

    public static LispObject ReadByteDirect(LispObject stream, LispObject eofErrorP, LispObject eofValue)
    {
        // A binary file stream of octets, the usual READ-BYTE: the byte of the .NET stream, with none of the
        // tests for each kind of stream that the general path makes (each a call to the cast helper).
        if (stream is LispFileStream fs && !fs.IsClosed && !fs.Bivalent && fs.InputReader is ByteTrackingReader btr
            && fs.IsPlainU8())
        {
            int b;
            try { b = btr.BaseStream.ReadByte(); }
            catch (System.IO.IOException ex) { throw StreamIOError(stream, ex); }
            catch (System.ObjectDisposedException ex) { throw StreamIOError(stream, ex); }
            ReadByteFastHits++;
            if (b >= 0) return Fixnum.Make(b);
            if (IsTruthy(eofErrorP)) throw new LispErrorException(MakeEndOfFileError(stream));
            return eofValue;
        }
        return GuardStreamIO(stream, stream, eofErrorP, eofValue,
                             static (st, ee, ev) => ReadByteCore(st, IsTruthy(ee), ev));
    }

    private static LispObject ReadByteCore(LispObject stream, bool eofErrorP, LispObject eofValue)
    {
        // Gray binary input stream: dispatch to the stream-read-byte generic.
        if (stream is LispInstance gbi && IsGrayStream(gbi))
        {
            var fn = GrayStreamLookup.StreamReadByte.Get()
                ?? throw new LispErrorException(new LispError("Gray stream: STREAM-READ-BYTE not defined"));
            var r = CallForPrimary(fn, gbi);
            if (r is Symbol es && es.Name == "EOF")
            {
                if (eofErrorP) throw new LispErrorException(MakeEndOfFileError(stream));
                return eofValue;
            }
            return r;
        }

        if (stream is not LispStream ls)
            throw new LispErrorException(new LispTypeError("READ-BYTE: not a stream", stream, Startup.Sym("STREAM")));
        if (!ls.IsInput)
            throw new LispErrorException(new LispTypeError(
                $"READ-BYTE: {ls} is not an input stream", stream, Startup.Sym("STREAM")));

        CheckBinaryInput(stream);
        int byteWidth = GetBinaryFormat(stream, out bool signedElems);
        var elem = ReadBinaryElement(stream, byteWidth, signedElems);
        if (elem == null)
        {
            if (eofErrorP)
                throw new LispErrorException(MakeEndOfFileError(stream));
            return eofValue;
        }
        return elem;
    }

    public static LispObject FindAllSymbols(LispObject name)
    {
        string symName;
        if (name is LispString s) symName = s.Value;
        else if (name is Symbol sym) symName = sym.Name;
        else if (name is LispChar ch) symName = ch.Value.ToString();
        else if (name is LispVector v && v.IsCharVector) symName = v.ToCharString();
        else symName = AsStringDesignator(name, "FIND-ALL-SYMBOLS");

        LispObject result = Nil.Instance;
        var seen = new HashSet<Symbol>();
        foreach (var pkg in Package.AllPackages)
        {
            var (found, status) = pkg.FindSymbol(symName);
            if (status == SymbolStatus.Internal || status == SymbolStatus.External)
            {
                if (seen.Add(found))
                {
                    LispObject canonical = ReferenceEquals(found, Startup.NIL_SYM) ? Nil.Instance
                                         : ReferenceEquals(found, Startup.T_SYM) ? (LispObject)T.Instance
                                         : found;
                    result = new Cons(canonical, result);
                }
            }
        }
        return result;
    }

    public static LispObject UpgradedComplexPartType(LispObject[] args)
    {
        // (upgraded-complex-part-type typespec &optional environment)
        // Rational parts upgrade to RATIONAL; float parts do not upgrade (see
        // Runtime.ComplexPartMask): INTEGER -> RATIONAL, FLOAT -> FLOAT,
        // (FLOAT 0.0 1.0) -> (FLOAT 0.0 1.0).
        CheckArityMin("UPGRADED-COMPLEX-PART-TYPE", args, 1);
        CheckArityMax("UPGRADED-COMPLEX-PART-TYPE", args, 2);
        // The environment argument (args[1]) is ignored.
        int mask = ComplexPartMask(args[0], out bool exact);
        if (!exact) return ComplexPartTypeSpec(mask);
        return (mask & ComplexRationalParts) != 0
            ? List(Startup.Sym("OR"), args[0], Startup.Sym("RATIONAL"))
            : args[0];
    }

    private static Symbol? s_readtableSym;
    private static Symbol ReadtableSym => s_readtableSym ??= Startup.Sym("*READTABLE*");

    /// <summary>IsBinaryStream for a stream that is not a composite: the answer
    /// that function gives for a LispStream.</summary>
    private static bool IsBinaryPlain(LispStream ls)
    {
        var et = ls.ElementType;
        if (et == null) return false;
        if (et is Symbol sym)
            return sym.Name is not ("CHARACTER" or "BASE-CHAR" or "STANDARD-CHAR");
        return true;
    }

    /// <summary>The stream itself when it is a file or string input stream of exactly
    /// the usual classes, open for input and with a character element type: nothing to
    /// look through, no echo to feed, no Gray dispatch. Else null, and the caller takes
    /// the general path. An exact-type test costs one compare; the general path's
    /// chain of class tests is most of what a PEEK-CHAR or READ-CHAR spent.</summary>
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    private static LispStream? PlainCharInput(LispObject o)
    {
        var t = o.GetType();
        if (t == typeof(LispStringInputStream) || t == typeof(LispFileStream) || t == typeof(LispInputStream))
        {
            var ls = System.Runtime.CompilerServices.Unsafe.As<LispStream>(o);
            if ((ls.IsInput || !ls.IsOutput) && !IsBinaryPlain(ls)) return ls;
        }
        return null;
    }

    /// <summary>Check if a stream has binary element type (not character).</summary>
    private static bool IsBinaryStream(LispObject stream)
    {
        // Resolve through composite streams
        if (stream is LispTwoWayStream tw) return IsBinaryStream(tw.InputStream);
        if (stream is LispEchoStream es) return IsBinaryStream(es.InputStream);
        if (stream is LispSynonymStream ss) return IsBinaryStream(ss.Symbol.Value!);
        if (stream is LispConcatenatedStream cs && cs.CurrentIndex < cs.Streams.Length)
            return IsBinaryStream(cs.Streams[cs.CurrentIndex]);
        if (stream is LispStream ls && ls.ElementType != null)
        {
            // ElementType is a LispObject; CHARACTER/BASE-CHAR/STANDARD-CHAR are character streams
            if (ls.ElementType is Symbol sym)
                return sym.Name is not ("CHARACTER" or "BASE-CHAR" or "STANDARD-CHAR");
            // Compound type like (UNSIGNED-BYTE 8) is binary
            return true;
        }
        // Gray binary stream (CLOS instance): read/write-byte dispatch one byte
        // at a time through the stream-read-byte/stream-write-byte generics.
        if (stream is LispInstance gi && IsGrayStream(gi))
            return true;
        return false;
    }

    /// <summary>Read a byte from a stream's underlying byte stream. Returns -1 on EOF.</summary>
    private static int ReadStreamByte(LispObject stream)
    {
        if (stream is LispInstance gi && IsGrayStream(gi))
        {
            var fn = GrayStreamLookup.StreamReadByte.Get()
                ?? throw new LispErrorException(new LispError("Gray stream: STREAM-READ-BYTE not defined"));
            var r = CallForPrimary(fn, gi);
            if (r is Symbol s && s.Name == "EOF") return -1;
            if (r is Fixnum f) return (int)f.Value & 0xFF;
            return -1;
        }
        if (stream is LispBinaryStream bs)
            return bs.BaseStream.ReadByte();
        if (StdinReadByte is { } readStdinByte && ReferenceEquals(stream, Startup.StandardInput))
            return readStdinByte();
        // Bivalent stream: read-byte draws from the same byte source as read-char.
        if (stream is LispBidirectionalStream bvi && bvi.Reader is BivalentStreamReader bsr)
            return bsr.ReadRawByte();
        if (stream is LispFileStream fs && fs.InputReader is ByteTrackingReader sr)
            return sr.BaseStream.ReadByte();
        if (stream is LispConcatenatedStream cs)
        {
            while (cs.CurrentIndex < cs.Streams.Length)
            {
                int b = ReadStreamByte(cs.Streams[cs.CurrentIndex]);
                if (b >= 0) return b;
                cs.CurrentIndex++;
            }
            return -1;
        }
        if (stream is LispEchoStream es)
        {
            int b = ReadStreamByte(es.InputStream);
            if (b >= 0) WriteStreamByte(es.OutputStream, b);
            return b;
        }
        if (stream is LispSynonymStream ss)
            return ReadStreamByte(ss.Symbol.Value!);
        if (stream is LispTwoWayStream tw)
            return ReadStreamByte(tw.InputStream);
        return -1;
    }

    /// <summary>Write a byte to a stream's underlying byte stream.</summary>
    private static void WriteStreamByte(LispObject stream, int b)
    {
        if (stream is LispInstance gi && IsGrayStream(gi))
        {
            var fn = GrayStreamLookup.StreamWriteByte.Get()
                ?? throw new LispErrorException(new LispError("Gray stream: STREAM-WRITE-BYTE not defined"));
            CallForPrimary(fn, gi, Fixnum.Make(b & 0xFF));
            return;
        }
        if (stream is LispBinaryStream bin)
        {
            bin.BaseStream.WriteByte((byte)b);
            return;
        }
        // Bivalent stream: write-byte goes to the same sink as write-char.
        if (stream is LispBidirectionalStream bvo && bvo.Writer is BivalentStreamWriter bsw)
        {
            bsw.WriteRawByte(b);
            return;
        }
        // No Flush per byte: the FileStream buffers like the character side
        // does, and FINISH-OUTPUT / FORCE-OUTPUT / CLOSE / FILE-LENGTH flush it.
        if (stream is LispFileStream fs && fs.OutputWriter is StreamWriter sw)
        {
            // Characters written before are still in the encoder's buffer: send them first so a
            // stream that takes both (:element-type :default) keeps them in order.
            if (fs.Bivalent) sw.Flush();
            sw.BaseStream.WriteByte((byte)b);
        }
        else if (stream is LispBroadcastStream bs)
        {
            foreach (var s in bs.Streams) WriteStreamByte(s, b);
        }
        else if (stream is LispEchoStream es)
            WriteStreamByte(es.OutputStream, b);
        else if (stream is LispSynonymStream ss)
            WriteStreamByte(ss.Symbol.Value!, b);
        else if (stream is LispTwoWayStream tw)
            WriteStreamByte(tw.OutputStream, b);
    }

    /// <summary>READ-SEQUENCE into an (unsigned-byte 8) vector held in a byte[]: read
    /// straight into the array instead of one boxed element per byte. POS advances
    /// by the number of bytes read; the loop stops at end of file, as the
    /// per-element loop does. Returns false when the vector or the stream is not one
    /// this handles.</summary>
    private static bool TryReadRawBytes(LispObject stream, LispVector vec, ref int pos, int end)
    {
        if (vec._numKind != 1 || vec._displacedTo != null || vec._numData is not byte[] raw) return false;
        if (pos < 0 || end < pos || end > raw.Length) return false;
        System.IO.Stream? src = null;
        if (stream is LispFileStream fs && fs.InputReader is ByteTrackingReader sr) src = sr.BaseStream;
        else if (stream is LispBinaryStream bin) src = bin.BaseStream;
        if (src == null) return false;
        while (pos < end)
        {
            int got = src.Read(raw, pos, end - pos);
            if (got <= 0) break;
            pos += got;
        }
        return true;
    }

    /// <summary>Bulk path of WRITE-SEQUENCE for an octet vector going to a
    /// one-byte-per-element native stream: one Stream.Write for the whole range
    /// instead of WriteStreamByte per element. Like WRITE-BYTE it leaves the
    /// bytes in the FileStream buffer. Returns false when the vector or the
    /// stream is not one this handles; the caller then takes the per-element loop.</summary>
    private static bool TryWriteRawBytes(LispObject stream, LispVector vec, int start, int end)
    {
        if (vec._numKind != 1 || vec._displacedTo != null || vec._numData is not byte[] raw) return false;
        if (start < 0 || end < start || end > raw.Length) return false;
        if (stream is LispFileStream fs && fs.OutputWriter is StreamWriter sw)
        {
            sw.BaseStream.Write(raw, start, end - start);
            return true;
        }
        if (stream is LispBinaryStream bin)
        {
            bin.BaseStream.Write(raw, start, end - start);
            return true;
        }
        return false;
    }

    /// <summary>WRITE-SEQUENCE of a vector or list to a bivalent stream. An octet
    /// vector goes out in one copy; otherwise integers are gathered into a chunk
    /// and sent together, and a character flushes the chunk and is encoded in
    /// place, so the output keeps the element order.</summary>
    private static void WriteSequenceBivalent(LispObject seq, BivalentStreamWriter w, int start, int end)
    {
        if (seq is LispVector vec)
        {
            if (end < 0) end = vec.Length;
            if (vec._numKind == 1 && vec._displacedTo == null && vec._numData is byte[] raw
                && start >= 0 && end >= start && end <= raw.Length)
            {
                w.WriteRawBytes(raw, start, end - start);
                return;
            }
            var chunk = new BivalentChunk(w, end - start);
            for (int i = start; i < end; i++) chunk.Add(vec.GetElement(i));
            chunk.Flush();
            return;
        }
        if (seq is Cons)
        {
            var cell = seq;
            for (int i = 0; i < start && cell is Cons c; i++) cell = c.Cdr;
            var chunk = new BivalentChunk(w, 64);
            for (int i = start; (end < 0 || i < end) && cell is Cons cc; i++)
            {
                chunk.Add(cc.Car);
                cell = cc.Cdr;
            }
            chunk.Flush();
        }
    }

    private struct BivalentChunk
    {
        private readonly BivalentStreamWriter _w;
        private readonly byte[] _buf;
        private int _n;

        public BivalentChunk(BivalentStreamWriter w, int hint)
        {
            _w = w;
            _buf = new byte[Math.Max(1, Math.Min(hint, 8192))];
            _n = 0;
        }

        public void Add(LispObject elem)
        {
            if (elem is Fixnum f && f.Value is >= 0 and <= 255)
            {
                if (_n == _buf.Length) Flush();
                _buf[_n++] = (byte)f.Value;
                return;
            }
            if (elem is LispChar lc)
            {
                Flush();
                _w.Write(lc.Value);
                return;
            }
            Flush();
            var expected = elem is Fixnum or Bignum
                ? (LispObject)new Cons(Startup.Sym("UNSIGNED-BYTE"), new Cons(Fixnum.Make(8), Nil.Instance))
                : Startup.Sym("CHARACTER");
            throw new LispErrorException(new LispTypeError(
                $"WRITE-SEQUENCE: {elem} can not be written to a bivalent stream", elem, expected));
        }

        public void Flush()
        {
            if (_n == 0) return;
            _w.WriteRawBytes(_buf, 0, _n);
            _n = 0;
        }
    }

    private static void ValidateSequenceKeywords(string funcName, LispObject[] args, int kwStart, ref int start, ref int end)
    {
        int kwCount = args.Length - kwStart;
        if (kwCount % 2 != 0)
            throw new LispErrorException(new LispProgramError($"{funcName}: odd number of keyword arguments"));
        bool allowOtherKeys = false;
        bool hasUnknownKeys = false;
        string? unknownKeyShown = null;
        // First pass: check for :allow-other-keys (first occurrence wins)
        for (int i = kwStart; i < args.Length; i += 2)
        {
            string key = args[i] is Symbol ks ? ks.Name : args[i].ToString();
            if (key == "ALLOW-OTHER-KEYS")
            {
                allowOtherKeys = args[i + 1] is not Nil;
                break;
            }
        }
        // Second pass: validate all keywords (first occurrence wins per CL spec)
        bool startSeen = false, endSeen = false;
        for (int i = kwStart; i < args.Length; i += 2)
        {
            string key = args[i] is Symbol ks ? ks.Name : args[i].ToString();
            if (key == "START")
            {
                if (!startSeen)
                {
                    var val = args[i + 1];
                    if (val is not Fixnum fi || fi.Value < 0)
                        throw new LispErrorException(new LispTypeError($"{funcName}: invalid :START value", val, Startup.Sym("UNSIGNED-BYTE")));
                    start = Runtime.ClampIndex(fi.Value);
                    startSeen = true;
                }
            }
            else if (key == "END")
            {
                if (!endSeen)
                {
                    var val = args[i + 1];
                    if (val is Nil) { /* nil is ok, keep end = -1 */ }
                    else if (val is Fixnum fi && fi.Value >= 0) end = Runtime.ClampIndex(fi.Value);
                    else throw new LispErrorException(new LispTypeError($"{funcName}: invalid :END value", val, Startup.Sym("UNSIGNED-BYTE")));
                    endSeen = true;
                }
            }
            else if (key == "ALLOW-OTHER-KEYS") { /* already handled */ }
            else { hasUnknownKeys = true; unknownKeyShown ??= FormatTop(args[i], true); }
        }
        if (hasUnknownKeys && !allowOtherKeys)
            throw new LispErrorException(new LispProgramError($"{funcName}: unrecognized keyword argument {unknownKeyShown}"));
    }

    // Length of a sequence for resolving a defaulted :end when dispatching
    // read-sequence / write-sequence to a Gray stream's bulk generic.
    /// <summary>START and END (-1: the end) must be bounding indices of SEQ: 0 &lt;= START &lt;= END &lt;= length.</summary>
    private static void CheckSequenceBounds(string funcName, LispObject seq, int start, int end)
    {
        if (seq is not (LispString or LispVector or Cons or Nil)) return;
        int len = GraySeqLength(seq);
        if (start > len)
            throw new LispErrorException(new LispTypeError(
                $"{funcName}: :START {start} is past the end of the sequence (length {len})", Fixnum.Make(start),
                Runtime.List(Startup.Sym("INTEGER"), Fixnum.Make(0), Fixnum.Make(len))));
        if (end >= 0 && (end > len || end < start))
            throw new LispErrorException(new LispTypeError(
                $"{funcName}: :END {end} is not between :START {start} and the length {len}", Fixnum.Make(end),
                Runtime.List(Startup.Sym("INTEGER"), Fixnum.Make(start), Fixnum.Make(len))));
    }

    private static int GraySeqLength(LispObject seq)
    {
        switch (seq)
        {
            case LispString s: return s.Length;
            case LispVector v: return v.Length;
            case Nil: return 0;
            case Cons: { int n = 0; LispObject t = seq; while (t is Cons c) { n++; t = c.Cdr; } return n; }
            default: return 0;
        }
    }

    /// <summary>The character UNREAD-CHAR left pending on STREAM, or -1. Bulk readers that read the
    /// text reader directly have to take it first, or the character is skipped.</summary>
    private static int TakePendingUnread(LispObject stream)
    {
        var resolved = ResolveLispStream(stream);
        int ch = resolved.UnreadCharValue;
        if (ch != -1) resolved.UnreadCharValue = -1;
        return ch;
    }

    public static LispObject ReadSequence(LispObject[] args)
    {
        if (args.Length < 2)
            throw new LispErrorException(new LispProgramError("READ-SEQUENCE: requires at least 2 arguments"));
        var seq = args[0];
        var stream = args[1];
        if (stream is LispStream rsls && !rsls.IsInput)
            throw new LispErrorException(new LispTypeError(
                $"READ-SEQUENCE: {rsls} is not an input stream", stream, Startup.Sym("STREAM")));
        // Validate sequence type
        if (seq is not (LispString or LispVector or Cons or Nil))
            throw new LispErrorException(new LispTypeError("READ-SEQUENCE: not a proper sequence", seq, Startup.Sym("VECTOR")));
        if (seq is Cons seqConsR)
        {
            // Check for improper list (dotted pair)
            var tail = seqConsR;
            while (tail.Cdr is Cons next) tail = next;
            if (tail.Cdr is not Nil)
                throw new LispErrorException(new LispTypeError("READ-SEQUENCE: not a proper sequence", seq, Startup.Sym("VECTOR")));
        }
        int start = 0;
        int end = -1;
        // Validate keyword args
        ValidateSequenceKeywords("READ-SEQUENCE", args, 2, ref start, ref end);
        CheckSequenceBounds("READ-SEQUENCE", seq, start, end);

        // Gray stream (Gray protocol): dispatch to the stream-read-sequence
        // generic so a subclass can bulk-fill the sequence (e.g. flexi-streams
        // decoding a whole octet buffer). The dotcl-gray default method loops
        // stream-read-char / stream-read-byte, matching the per-element behavior
        // used for streams that only implement the single-element generics.
        if (stream is LispInstance grIn && IsGrayStream(grIn))
        {
            var rsFn = GrayStreamLookup.StreamReadSequence.Get();
            if (rsFn != null)
            {
                int gEnd = end < 0 ? GraySeqLength(seq) : end;
                return rsFn.Invoke(new LispObject[] { grIn, seq, Fixnum.Make(start), Fixnum.Make(gEnd) });
            }
        }

        bool binary = IsBinaryStream(stream);
        // A bivalent stream serves byte vs char by the destination element-type: a
        // numeric (byte) vector reads bytes; a string / char / T vector reads chars.
        if (!binary && stream is LispBidirectionalStream rsbi && rsbi.Reader is BivalentStreamReader
            && seq is LispVector rsv && !rsv.IsCharVector && !rsv.IsBitVector && rsv.ElementTypeName != "T")
            binary = true;
        if (seq is LispString ls)
        {
            if (end < 0) end = ls.Length;
            if (start < end) CheckCharacterInput(stream);
            TextReader reader = GetTextReader(stream);
            int pos = start;
            int pend = pos < end ? TakePendingUnread(stream) : -1;
            // Read a block at a time into the string's own array. A reader may return fewer
            // characters than asked for before the end, so loop until the block is full or
            // it returns 0 (end of input). An echo stream's reader echoes what it returns.
            if (pos < end)
            {
                var target = ls.RawChars;
                // A character UNREAD-CHAR left pending comes first (and is not echoed again).
                if (pend != -1) { target[pos++] = (char)pend; pend = -1; }
                while (pos < end)
                {
                    int got = reader.Read(target, pos, end - pos);
                    if (got <= 0) break;
                    pos += got;
                }
            }
            return Fixnum.Make(pos);
        }
        if (seq is LispVector vec)
        {
            if (end < 0) end = vec.Length;
            int pos = start;
            if (binary)
            {
                int byteWidth = GetBinaryFormat(stream, out bool signedElems);
                if (byteWidth == 1 && !signedElems && TryReadRawBytes(stream, vec, ref pos, end)) return Fixnum.Make(pos);
                while (pos < end)
                {
                    var elem = ReadBinaryElement(stream, byteWidth, signedElems);
                    if (elem == null) break;
                    vec.SetElement(pos++, elem);
                }
            }
            else
            {
                TextReader reader = GetTextReader(stream);
                int pend = pos < end ? TakePendingUnread(stream) : -1;
                while (pos < end)
                {
                    int ch = pend != -1 ? pend : reader.Read();
                    pend = -1;
                    if (ch == -1) break;
                    vec.SetElement(pos++, LispChar.Make((char)ch));
                }
            }
            return Fixnum.Make(pos);
        }
        // For cons lists
        if (seq is Cons)
        {
            if (end < 0)
            {
                end = 0;
                var tmp = seq;
                while (tmp is Cons) { end++; tmp = ((Cons)tmp).Cdr; }
            }
            var cell = seq;
            for (int i = 0; i < start && cell is Cons c; i++) cell = c.Cdr;
            int pos = start;
            if (binary)
            {
                // A binary stream reads bytes/integers into the list, same as the
                // vector branch above (the list branch previously always read chars).
                int byteWidth = GetBinaryFormat(stream, out bool signedElems);
                while (pos < end && cell is Cons cc)
                {
                    var elem = ReadBinaryElement(stream, byteWidth, signedElems);
                    if (elem == null) break;
                    cc.Car = elem;
                    cell = cc.Cdr;
                    pos++;
                }
            }
            else
            {
                TextReader consReader = GetTextReader(stream);
                int pend = pos < end && cell is Cons ? TakePendingUnread(stream) : -1;
                while (pos < end && cell is Cons cc)
                {
                    int ch = pend != -1 ? pend : consReader.Read();
                    pend = -1;
                    if (ch == -1) break;
                    cc.Car = LispChar.Make((char)ch);
                    cell = cc.Cdr;
                    pos++;
                }
            }
            return Fixnum.Make(pos);
        }
        return Fixnum.Make(start);
    }

    public static LispObject WriteSequence(LispObject[] args)
    {
        if (args.Length < 2)
            throw new LispErrorException(new LispProgramError("WRITE-SEQUENCE: requires at least 2 arguments"));
        int start = 0;
        int end = -1;
        // Validate keyword args
        ValidateSequenceKeywords("WRITE-SEQUENCE", args, 2, ref start, ref end);
        CheckSequenceBounds("WRITE-SEQUENCE", args[0], start, end);
        return WriteSequenceCore(args[0], args[1], start, end);
    }

    /// <summary>Two-argument WRITE-SEQUENCE. Registered as the function's direct
    /// binary entry so a compiled (write-sequence seq stream) does not build an
    /// argument array per call -- cl-bench string-concat makes 10^8 of those
    /// calls, and the array was ~40 bytes of the ~90 the call allocated.</summary>
    public static LispObject WriteSequence2(LispObject seq, LispObject stream)
        => WriteSequenceCore(seq, stream, 0, -1);

    /// <summary>WRITE-SEQUENCE with one or both of :START and :END, each once, with an integer (or NIL for :END)
    /// value: the keyword shapes of the string builders, without the argument array and the keyword scan. Anything
    /// else takes the variadic entry, so the checks and the messages stay in one place.</summary>
    private static bool TrySequenceBounds(LispObject k, LispObject v, ref int start, ref int end, ref bool seenStart, ref bool seenEnd)
    {
        if (k is not Symbol kw) return false;
        if (kw.Name == "START")
        {
            if (seenStart || v is not Fixnum fs || fs.Value < 0) return false;
            start = Runtime.ClampIndex(fs.Value);
            seenStart = true;
            return true;
        }
        if (kw.Name == "END")
        {
            if (seenEnd) return false;
            if (v is Nil) { seenEnd = true; return true; }
            if (v is not Fixnum fe || fe.Value < 0) return false;
            end = Runtime.ClampIndex(fe.Value);
            seenEnd = true;
            return true;
        }
        return false;
    }

    public static LispObject WriteSequence4(LispObject seq, LispObject stream, LispObject k1, LispObject v1)
    {
        int start = 0, end = -1;
        bool seenStart = false, seenEnd = false;
        if (!TrySequenceBounds(k1, v1, ref start, ref end, ref seenStart, ref seenEnd))
            return WriteSequence(new[] { seq, stream, k1, v1 });
        CheckSequenceBounds("WRITE-SEQUENCE", seq, start, end);
        return WriteSequenceCore(seq, stream, start, end);
    }

    public static LispObject WriteSequence6(LispObject seq, LispObject stream, LispObject k1, LispObject v1,
                                            LispObject k2, LispObject v2)
    {
        int start = 0, end = -1;
        bool seenStart = false, seenEnd = false;
        if (!TrySequenceBounds(k1, v1, ref start, ref end, ref seenStart, ref seenEnd)
            || !TrySequenceBounds(k2, v2, ref start, ref end, ref seenStart, ref seenEnd))
            return WriteSequence(new[] { seq, stream, k1, v1, k2, v2 });
        CheckSequenceBounds("WRITE-SEQUENCE", seq, start, end);
        return WriteSequenceCore(seq, stream, start, end);
    }

    private static LispObject WriteSequenceCore(LispObject seq, LispObject stream, int start, int end)
    {
#if !NETSTANDARD2_0
        // A string to a plain string output stream: its characters straight into the stream's writer.
        if (seq is LispString fls && stream.GetType() == typeof(LispStringOutputStream))
        {
            var fos = System.Runtime.CompilerServices.Unsafe.As<LispStringOutputStream>(stream);
            if (!fos.IsClosed && fos.Writer.GetType() == typeof(System.IO.StringWriter) && !_pprintActive)
            {
                var all = fls.Chars;
                int e = end < 0 ? all.Length : end;
                if (start >= 0 && start <= e && e <= all.Length)
                {
                    var piece = all.Slice(start, e - start);
                    fos.Writer.Write(piece);
                    if (piece.Length > 0) fos.AtLineStart = piece[piece.Length - 1] == '\n';
                    return seq;
                }
            }
        }
#endif
        // Validate sequence type
        if (seq is not (LispString or LispVector or Cons or Nil))
            throw new LispErrorException(new LispTypeError("WRITE-SEQUENCE: not a proper sequence", seq, Startup.Sym("VECTOR")));
        if (seq is Cons seqConsW)
        {
            var tail = seqConsW;
            while (tail.Cdr is Cons next) tail = next;
            if (tail.Cdr is not Nil)
                throw new LispErrorException(new LispTypeError("WRITE-SEQUENCE: not a proper sequence", seq, Startup.Sym("VECTOR")));
        }

        // NIL and T name the current *STANDARD-OUTPUT* / *TERMINAL-IO*, like every other output function.
        if (stream is Nil) return WriteSequenceCore(seq, DynamicBindings.Get(Startup.Sym("*STANDARD-OUTPUT*")), start, end);
        if (stream is T) return WriteSequenceCore(seq, DynamicBindings.Get(Startup.Sym("*TERMINAL-IO*")), start, end);
        // Resolve composite streams
        if (stream is LispTwoWayStream tws) return WriteSequenceCore(seq, tws.OutputStream, start, end);
        if (stream is LispSynonymStream syn) return WriteSequenceCore(seq, DynamicBindings.Get(syn.Symbol), start, end);
        if (stream is LispEchoStream echoWs) return WriteSequenceCore(seq, echoWs.OutputStream, start, end);
        if (stream is LispBroadcastStream bs)
        {
            foreach (var s in bs.Streams) WriteSequenceCore(seq, s, start, end);
            return seq;
        }

        // Gray stream (Gray protocol): dispatch to the stream-write-sequence
        // generic so a subclass can bulk-encode (e.g. flexi-streams). The
        // dotcl-gray default method loops stream-write-char / stream-write-byte.
        if (stream is LispInstance grOut && IsGrayStream(grOut))
        {
            var wsFn = GrayStreamLookup.StreamWriteSequence.Get();
            if (wsFn != null)
            {
                int gEnd = end < 0 ? GraySeqLength(seq) : end;
                CallForPrimary(wsFn, grOut, seq, Fixnum.Make(start), Fixnum.Make(gEnd));
                return seq;
            }
        }

        if (stream is LispStream notOut && !notOut.IsOutput)
            throw new LispErrorException(new LispTypeError(
                "WRITE-SEQUENCE: not an output stream", stream, Startup.Sym("STREAM")));

        // A bivalent stream takes each element as what it is, as SBCL's do: a
        // character is written as a character (UTF-8), an integer as one octet.
        // Its element type is CHARACTER, so the character path below would turn
        // every octet of a byte vector into a character and encode it.
        if (seq is not LispString && stream is LispBidirectionalStream bvs
            && bvs.Writer is BivalentStreamWriter bvw)
        {
            WriteSequenceBivalent(seq, bvw, start, end);
            return seq;
        }

        bool binary = IsBinaryStream(stream);

        if (binary)
        {
            if (seq is LispString)
                throw new LispErrorException(new LispTypeError(
                    "WRITE-SEQUENCE: a string is not written to a byte stream", seq, Startup.Sym("VECTOR")));
            int byteWidth = GetBinaryFormat(stream, out bool signedElems);
            // Binary write via BaseStream
            if (seq is LispVector vec)
            {
                if (end < 0) end = vec.Length;
                if (byteWidth == 1 && !signedElems && TryWriteRawBytes(stream, vec, start, end)) return seq;
                for (int i = start; i < end; i++)
                    WriteBinaryElement(stream, vec.GetElement(i), byteWidth, signedElems);
            }
            else if (seq is Cons)
            {
                if (end < 0) { end = 0; var tmp = seq; while (tmp is Cons) { end++; tmp = ((Cons)tmp).Cdr; } }
                var cell = seq;
                for (int i = 0; i < start && cell is Cons c; i++) cell = c.Cdr;
                for (int i = start; i < end && cell is Cons cc; i++)
                {
                    WriteBinaryElement(stream, cc.Car, byteWidth, signedElems);
                    cell = cc.Cdr;
                }
            }
            return seq;
        }

        TextWriter writer;
        if (stream is LispOutputStream outs) writer = outs.Writer;
        else if (stream is LispFileStream fs && fs.IsOutput) writer = fs.OutputWriter!;
        else if (stream is LispBidirectionalStream bidi) writer = bidi.Writer;
        else writer = GetTextWriter(stream);

        // The last character written decides whether the stream is at the start of a line (~& and FRESH-LINE).
        int lastWritten = -1;
        if (seq is LispString ls)
        {
#if NETSTANDARD2_0
            if (end < 0) end = ls.Value.Length;
            var piece = ls.Value.Substring(start, end - start);
            writer.Write(piece);
            if (piece.Length > 0) lastWritten = piece[piece.Length - 1];
#else
            // The range as a span of the string's own characters: no copy of the whole string (a string
            // held as a character array made one on every .Value) and no substring.
            var chars = ls.Chars;
            if (end < 0) end = chars.Length;
            var piece = chars.Slice(start, end - start);
            writer.Write(piece);
            if (piece.Length > 0) lastWritten = piece[piece.Length - 1];
#endif
        }
        else if (seq is LispVector vecCh)
        {
            if (end < 0) end = vecCh.Length;
            for (int i = start; i < end; i++)
            {
                var elem = vecCh.GetElement(i);
                if (elem is LispChar lc) { writer.Write(lc.Value); lastWritten = lc.Value; }
                else throw new LispErrorException(new LispTypeError(
                    $"WRITE-SEQUENCE: {elem} can not be written to a character stream",
                    elem, Startup.Sym("CHARACTER")));
            }
        }
        else if (seq is Cons)
        {
            if (end < 0)
            {
                end = 0;
                var tmp = seq;
                while (tmp is Cons) { end++; tmp = ((Cons)tmp).Cdr; }
            }
            var cell = seq;
            for (int i = 0; i < start && cell is Cons c; i++) cell = c.Cdr;
            for (int i = start; i < end && cell is Cons cc; i++)
            {
                if (cc.Car is LispChar lc) { writer.Write(lc.Value); lastWritten = lc.Value; }
                else throw new LispErrorException(new LispTypeError(
                    $"WRITE-SEQUENCE: {cc.Car} can not be written to a character stream",
                    cc.Car, Startup.Sym("CHARACTER")));
                cell = cc.Cdr;
            }
        }
        if (lastWritten >= 0) UpdateAtLineStart(stream, (char)lastWritten);
        return seq;
    }

    public static LispObject ReadPreservingWhitespace(LispObject stream, LispObject eofErrorP, LispObject eofValue)
        => ReadPreservingWhitespaceRecursive(stream, eofErrorP, eofValue, false);

    public static LispObject ReadPreservingWhitespaceRecursive(LispObject stream, LispObject eofErrorP,
                                                               LispObject eofValue, bool recursiveP)
        => GuardStreamIO(stream, stream, eofErrorP, eofValue, recursiveP,
                         static (st, ee, ev, rp) => ReadPreservingWhitespaceUnguarded(st, ee, ev, rp));

    /// <summary>The TextReader a Lisp READer should consume for STREAM. Same as
    /// GetTextReader, except that reading through an echo-stream echoes; the Lisp
    /// reader works on the TextReader underneath the wrapper, so without this it
    /// bypasses the echo entirely.</summary>
    internal static TextReader GetReaderTextReader(LispObject stream)
        => GetTextReader(stream);   // an echo stream's reader echoes by itself

    private static LispObject ReadPreservingWhitespaceUnguarded(LispObject stream, LispObject eofErrorP,
                                                                 LispObject eofValue, bool recursiveP)
    {
        Reader lispReader;
        if (stream is LispStream ls2 && ls2.CachedReader != null)
        {
            lispReader = ls2.CachedReader;
        }
        else
        {
            TextReader reader = GetReaderTextReader(stream);
            lispReader = new Reader(reader) { LispStreamRef = stream };
            if (stream is LispStream ls3)
            {
                ls3.CachedReader = lispReader;
                lispReader.AdoptStreamShareTables(ls3);
            }
        }
        // Transfer any unread char from the LispStream to the Reader's pushback
        if (stream is LispStream ls && ls.UnreadCharValue != -1)
        {
            lispReader.UnreadChar(ls.UnreadCharValue);
            ls.UnreadCharValue = -1;
        }
        using var shareScope = !recursiveP && lispReader.InRead ? lispReader.PushShareScope() : null;
        if (lispReader.TryRead(out var result))
        {
            // The delimiter stays in the stream: the Reader pushes back the
            // character that ended the token, and the pushback travels with the
            // stream, so this holds for file and concatenated streams as well as
            // string ones (test/regression/read-preserving-whitespace.lisp pins
            // all three). The note that used to sit here called it best-effort
            // and string-stream-only, which is no longer what it does.
            lispReader.ReturnLookaheadToStream(stream);
            return result;
        }
        // As in READ: eof-error-p covers only an end of file before any form
        // began. Mid-object EOF signals END-OF-FILE from the reader regardless.
        if (eofErrorP is not Nil)
            { var eof = new LispError("READ-PRESERVING-WHITESPACE: end of file"); eof.ConditionTypeName = "END-OF-FILE"; eof.StreamErrorStreamRef = stream; throw new LispErrorException(eof); }
        return eofValue;
    }

    public static LispObject ReadLine(LispObject stream, LispObject eofErrorP, LispObject eofValue)
        => GuardStreamIO(stream, stream, eofErrorP, eofValue,
                         static (st, ee, ev) => ReadLineUnguarded(st, ee, ev));

    public static LispObject ReadLineMv(LispObject stream, LispObject eofErrorP, LispObject eofValue)
        => MultipleValues.Boxed(ReadLine(stream, eofErrorP, eofValue));
    public static LispObject ReadLinePrimary(LispObject stream, LispObject eofErrorP, LispObject eofValue)
        => MultipleValues.Alone(ReadLine(stream, eofErrorP, eofValue));
    /// <summary>READ-LINE at the tail of a body whose caller passed a value mode.</summary>
    public static LispObject ReadLineMode(LispObject stream, LispObject eofErrorP, LispObject eofValue, int mode) =>
        mode == MultipleValues.ModePrimary ? ReadLinePrimary(stream, eofErrorP, eofValue)
                                           : MultipleValues.PairMode(ReadLine(stream, eofErrorP, eofValue), mode);

    // The builder one READ-LINE collects its characters in. A line of any length was growing a
    // fresh builder chunk by chunk (about 500 bytes for 60 characters); one per thread keeps
    // its capacity. It is taken out of the field while in use, so a stream that reads another
    // line from inside this one (a Gray stream behind an echo or two-way stream) gets its own.
    /// <summary>How many READ-LINE calls read their line one character at a time (a line that is not
    /// wholly in the byte buffer of a character file, or that is not well-formed UTF-8, or any
    /// other kind of stream). A diagnostic for tests; not exact when threads read lines at once.</summary>
    public static long ReadLineCharPathCount;
    [ThreadStatic] private static System.Text.StringBuilder? t_lineBuilder;
    private static System.Text.StringBuilder TakeLineBuilder()
    {
        var sb = t_lineBuilder;
        if (sb == null) return new System.Text.StringBuilder(128);
        t_lineBuilder = null;
        return sb;
    }
    private static void ReturnLineBuilder(System.Text.StringBuilder sb)
    {
        // A very long line is not worth keeping the memory of.
        if (sb.Capacity > 8192) return;
        sb.Clear();
        t_lineBuilder = sb;
    }

    private static LispObject ReadLineUnguarded(LispObject stream, LispObject eofErrorP, LispObject eofValue)
    {
        if (stream is LispInstance gli && IsGrayStream(gli)
            && GrayStreamLookup.GrayOrCl("STREAM-READ-LINE") is LispFunction rlFn)
        {
            var vals = MultipleValuesList1(rlFn.Invoke(new LispObject[] { gli }));
            var line = vals is Cons v0 ? v0.Car : Nil.Instance;
            var missing = vals is Cons { Cdr: Cons v1 } && IsTruthy(v1.Car);
            if (missing && Length(line) is Fixnum { Value: 0 })
            {
                if (IsTruthy(eofErrorP))
                    throw new LispErrorException(MakeEndOfFileError(stream));
                MultipleValues.SetPair(eofValue, T.Instance);
                return eofValue;
            }
            MultipleValues.SetPair(line, missing ? T.Instance : Nil.Instance);
            return line;
        }
        CheckCharacterInput(stream);
        // A character file whose line is wholly in the buffer: the line comes out of the byte buffer, decoded
        // straight into the characters of the result.
        string? fastLine = null;
        char[]? fastChars = null;
        bool fastNl = false;
        if (stream is LispFileStream plainFile && plainFile.IsInput
            && !plainFile.IsClosed && plainFile.UnreadCharValue == -1
            && plainFile.InputReader is ByteTrackingReader bytesIn
            && (bytesIn.TryReadLineChars(out fastChars, out fastNl)
                || bytesIn.TryReadLineInBuffer(out fastLine, out fastNl)))
        {
            var fastResult = fastLine != null ? new LispString(fastLine) : new LispString(fastChars!);
            MultipleValues.SetPair(fastResult, fastNl ? Nil.Instance : T.Instance);
            return fastResult;
        }

        // Read character by character to handle concatenated streams crossing boundaries
        ReadLineCharPathCount++;
        var sb = TakeLineBuilder();
        bool foundNewline = false;
        bool gotAny = false;
        int pendingChar = TakePendingUnread(stream);
        // One reader for the whole line (an echo stream's reader is made per call); it is
        // fetched again only after a concatenated stream has moved to its next component.
        TextReader reader = GetTextReader(stream);
        bool spanDone = false;
        // A long ASCII line on a character file: take it from the bytes a block at a time.
        if (pendingChar == -1 && stream is LispFileStream spanFile && spanFile.IsInput
            && !spanFile.IsClosed && spanFile.UnreadCharValue == -1
            && spanFile.InputReader is ByteTrackingReader spanReader)
        {
            switch (spanReader.ReadAsciiLineInto(sb, out bool spanNl))
            {
                case ByteTrackingReader.SpanStatus.Complete:
                    foundNewline = spanNl;
                    gotAny = true;
                    spanDone = true;
                    break;
                case ByteTrackingReader.SpanStatus.Eof:
                    gotAny = sb.Length > 0;
                    spanDone = true;
                    break;
                case ByteTrackingReader.SpanStatus.PrefixOnly:
                    gotAny = sb.Length > 0;
                    break;
            }
        }
        while (!spanDone)
        {
            int ch = pendingChar != -1 ? pendingChar : reader.Read();
            pendingChar = -1;
            if (ch == -1)
            {
                // For concatenated streams, advance to next component
                if (stream is LispConcatenatedStream cs && cs.CurrentIndex < cs.Streams.Length - 1)
                {
                    cs.CurrentIndex++;
                    reader = GetTextReader(stream);
                    continue;
                }
                // Also check if the original stream wraps a concatenated stream
                var resolved = stream;
                while (resolved is LispSynonymStream syn) resolved = DynamicBindings.Get(syn.Symbol);
                while (resolved is LispTwoWayStream tw) resolved = tw.InputStream;
                while (resolved is LispEchoStream es) resolved = es.InputStream;
                if (resolved is LispConcatenatedStream cs2 && cs2.CurrentIndex < cs2.Streams.Length - 1)
                {
                    cs2.CurrentIndex++;
                    reader = GetTextReader(stream);
                    continue;
                }
                break; // True EOF
            }
            gotAny = true;
            if (ch == '\n')
            {
                foundNewline = true;
                break;
            }
            sb.Append((char)ch);
        }

        if (!gotAny)
        {
            ReturnLineBuilder(sb);
            if (IsTruthy(eofErrorP))
                throw new LispErrorException(MakeEndOfFileError(stream));
            MultipleValues.SetPair(eofValue, T.Instance);
            return eofValue;
        }

        var result = new LispString(sb.ToString());
        ReturnLineBuilder(sb);
        var missingNewlineP = foundNewline ? (LispObject)Nil.Instance : T.Instance;
        MultipleValues.SetPair(result, missingNewlineP);
        return result;
    }

    /// <summary>Resolve a stream designator to its underlying LispStream, following synonym/two-way/echo chains.</summary>
    internal static LispStream ResolveLispStreamForReader(LispObject streamObj) => ResolveLispStream(streamObj);

    private static LispStream ResolveLispStream(LispObject streamObj)
    {
        while (true)
        {
            switch (streamObj)
            {
                case LispSynonymStream syn:
                    streamObj = DynamicBindings.Get(syn.Symbol);
                    continue;
                case LispTwoWayStream tw:
                    if (tw.InputStream is LispStream) { streamObj = tw.InputStream; continue; }
                    // Gray input component: read through a cached native adapter.
                    return tw.ResolvedInputCache ??= new LispInputStream(new GrayStreamTextReader((LispInstance)tw.InputStream));
                case LispEchoStream es:
                    if (es.InputStream is LispStream) { streamObj = es.InputStream; continue; }
                    return es.ResolvedInputCache ??= new LispInputStream(new GrayStreamTextReader((LispInstance)es.InputStream));
                case LispStream ls:
                    if (!ls.IsInput && ls.IsOutput)
                        throw new LispErrorException(new LispTypeError(
                            $"{ls} is not an input stream", ls, Startup.Sym("STREAM")));
                    return ls;
                case T:
                    streamObj = DynamicBindings.Get(Startup.Sym("*TERMINAL-IO*"));
                    continue;
                case Nil:
                    streamObj = DynamicBindings.Get(Startup.Sym("*STANDARD-INPUT*"));
                    continue;
                case LispInstance:
                    return Startup.StandardInput;
                default:
                    // A string, number, etc. is not an input stream designator.
                    throw new LispErrorException(NotInputStreamDesignator(streamObj));
            }
        }
    }

    // TYPE-ERROR for an object that is not an input stream designator (a stream,
    // T or NIL), as SBCL signals for (read-char "abc").
    /// <summary>READ-BYTE takes a binary input stream (CLHS: "should signal an error of
    /// type error if stream is not a binary input stream"; SBCL a type-error). A file
    /// stream opened for characters and a string input stream are not; a stream
    /// opened with :ELEMENT-TYPE :DEFAULT is bivalent, and the console, socket and
    /// Gray streams decide for themselves.</summary>
    private static void CheckBinaryInput(LispObject streamObj)
    {
        var leaf = streamObj;
        for (int guard = 0; guard < 32; guard++)
        {
            if (leaf is LispTwoWayStream tw) leaf = tw.InputStream;
            else if (leaf is LispEchoStream es) leaf = es.InputStream;
            else if (leaf is LispSynonymStream ss && ss.Symbol.Value is { } sv) leaf = sv;
            else if (leaf is LispConcatenatedStream cs && cs.CurrentIndex < cs.Streams.Length) leaf = cs.Streams[cs.CurrentIndex];
            else break;
        }
        bool characterOnly = leaf is LispStringInputStream
            || (leaf is LispFileStream fs && fs.IsInput && !fs.Bivalent
                && (fs.ElementType == null
                    || (fs.ElementType is Symbol sym && sym.Name is "CHARACTER" or "BASE-CHAR" or "STANDARD-CHAR")));
        if (characterOnly)
            throw new LispErrorException(new LispTypeError(
                "READ-BYTE: not a binary input stream: the stream's element type is a character type",
                streamObj, Startup.Sym("STREAM")));
    }

    internal static LispTypeError NotInputStreamDesignator(LispObject obj)
        => new LispTypeError($"{obj} is not an input stream designator", obj,
            Runtime.List(Startup.Sym("OR"), Startup.Sym("STREAM"),
                Runtime.List(Startup.Sym("MEMBER"), T.Instance, Nil.Instance)));

    private static LispError MakeEndOfFileError(LispObject stream)
    {
        var err = new LispError($"unexpected end of file on {stream}");
        err.ConditionTypeName = "END-OF-FILE";
        err.StreamErrorStreamRef = stream;
        return err;
    }

    // The compiler emits direct (:call "Runtime.ReadChar") etc. for the common
    // stream builtins, bypassing the registered LispFunction wrappers; so the
    // stream-error guard must live on the methods themselves.
    /// <summary>READ-CHAR, PEEK-CHAR and READ-LINE take a character input stream
    /// (CLHS); an (unsigned-byte 8) stream is a type-error, as in SBCL and ECL.
    /// A Gray stream decides for itself, and a bivalent stream is a character
    /// stream.</summary>
    private static void CheckCharacterInput(LispObject streamObj)
    {
        // Look through the composite streams to the stream that is read; a Gray
        // stream decides for itself.
        var leaf = streamObj;
        for (int guard = 0; guard < 32; guard++)
        {
            if (leaf is LispTwoWayStream tw) leaf = tw.InputStream;
            else if (leaf is LispEchoStream es) leaf = es.InputStream;
            else if (leaf is LispSynonymStream ss && ss.Symbol.Value is { } sv) leaf = sv;
            else if (leaf is LispConcatenatedStream cs && cs.CurrentIndex < cs.Streams.Length) leaf = cs.Streams[cs.CurrentIndex];
            else break;
        }
        if (leaf is LispInstance) return;
        if (IsBinaryStream(leaf))
            throw new LispErrorException(new LispTypeError(
                "Not a character input stream: the stream's element type is not a character type",
                streamObj, Startup.Sym("STREAM")));
    }

    [ThreadStatic] public static long StringUnreadFastHits;

    /// <summary>READ-CHAR. The one case that matters most, an ASCII byte next on a character file stream, is all
    /// this method holds, with no call on any path of it, so it needs no stack frame; the rest is in ReadCharMore.</summary>
    public static LispObject ReadChar(LispObject streamObj, LispObject eofErrorP, LispObject eofValue)
    {
        if (streamObj.GetType() == typeof(LispFileStream))
        {
            var fs = System.Runtime.CompilerServices.Unsafe.As<LispFileStream>(streamObj);
            if (!fs.IsClosed && fs.IsCharacterElementKnown && fs.InputReader is ByteTrackingReader btr
                && fs.UnreadCharValue == -1)
            {
                if (btr.TryReadAscii(out char ac)) return LispChar.Ascii(ac);
                return ReadCharMultibyte(btr, streamObj, eofErrorP, eofValue);
            }
        }
        // A string input stream with nothing unread, open: the next character from its reader. The end of input
        // and everything else take the long way.
        if (streamObj.GetType() == typeof(LispStringInputStream))
        {
            var sis = System.Runtime.CompilerServices.Unsafe.As<LispStringInputStream>(streamObj);
            if (sis.UnreadCharValue == -1 && !sis.IsClosed && sis.Reader is StringPositionReader spr)
            {
                int c = spr.Read();
                if (c != -1) return LispChar.Make((char)c);
            }
        }
        return ReadCharMore(streamObj, eofErrorP, eofValue);
    }

    /// <summary>READ-CHAR on a character file stream whose next byte is not ASCII (and nothing is unread).</summary>
    private static LispObject ReadCharMultibyte(ByteTrackingReader btr, LispObject streamObj, LispObject eofErrorP, LispObject eofValue)
    {
        if (btr.TryReadMultibyte(out char mc)) return LispChar.MakeHot(mc);
        return ReadCharMore(streamObj, eofErrorP, eofValue);
    }

    private static LispObject ReadCharMore(LispObject streamObj, LispObject eofErrorP, LispObject eofValue)
    {
        // A character file stream between characters with an ASCII byte next in its buffer: that byte (or
        // the character UNREAD-CHAR put back). Anything else, or a stream of another class, takes the long way.
        if (streamObj.GetType() == typeof(LispFileStream))
        {
            var fs = System.Runtime.CompilerServices.Unsafe.As<LispFileStream>(streamObj);
            if (!fs.IsClosed && fs.IsCharacterElement && fs.InputReader is ByteTrackingReader btr)
            {
                int u = fs.UnreadCharValue;
                if (u == -1)
                {
                    if (btr.TryReadAscii(out char fc)) return LispChar.Make(fc);
                    if (btr.TryReadMultibyte(out fc)) return LispChar.MakeHot(fc);
                }
                else
                {
                    fs.UnreadCharValue = -1;
                    return LispChar.Make((char)u);
                }
            }
        }
        // A string input stream with nothing unread: the character straight from its reader (no
        // I/O error can come from a string). End of input, or anything else, takes the long way.
        if (streamObj.GetType() == typeof(LispStringInputStream))
        {
            var sis = System.Runtime.CompilerServices.Unsafe.As<LispStringInputStream>(streamObj);
            if (sis.UnreadCharValue == -1 && !sis.IsClosed && sis.Reader is StringPositionReader spr)
            {
                int c = spr.Read();
                if (c != -1) return LispChar.Make((char)c);
            }
            else if (!sis.IsClosed)
            {
                // The character UNREAD-CHAR put back is the next one: the same answer the long way gives.
                int u = sis.UnreadCharValue;
                if (u != -1)
                {
                    sis.UnreadCharValue = -1;
                    StringUnreadFastHits++;
                    return LispChar.Make((char)u);
                }
            }
        }
        return ReadCharGuarded(streamObj, eofErrorP, eofValue);
    }

    private static LispObject ReadCharGuarded(LispObject streamObj, LispObject eofErrorP, LispObject eofValue)
        => GuardStreamIO(streamObj, streamObj, eofErrorP, eofValue,
                         static (st, ee, ev) => ReadCharUnguarded(st, ee, ev));

    private static LispObject ReadCharUnguarded(LispObject streamObj, LispObject eofErrorP, LispObject eofValue)
    {
        var plainIn = PlainCharInput(streamObj);
        if (plainIn != null && plainIn.UnreadCharValue == -1)
        {
            int pc0 = GetTextReader(streamObj).Read();
            if (pc0 == -1)
            {
                if (IsTruthy(eofErrorP))
                    throw new LispErrorException(MakeEndOfFileError(streamObj));
                return eofValue;
            }
            return LispChar.Make((char)pc0);
        }
        // Gray input stream: dispatch to the stream-read-char generic.
        // ResolveLispStream would otherwise drop the CLOS instance to
        // *standard-input* (its default: branch), so read-char read stdin.
        // A binary Gray stream too: SBCL sends READ-CHAR to STREAM-READ-CHAR
        // whatever the class, and a bivalent stream defines it there
        // (circular-streams).
        if (streamObj is LispInstance grIn && IsGrayStream(grIn))
        {
            var rcFn = GrayStreamLookup.StreamReadChar.Get();
            if (rcFn != null)
            {
                var r = CallForPrimary(rcFn, grIn);
                if (r is LispChar lcg) return lcg;
                if (IsTruthy(eofErrorP)) throw new LispErrorException(MakeEndOfFileError(streamObj));
                return eofValue;
            }
        }
        // A file or string input stream itself (not a composite or a synonym): nothing to
        // look through, no echo to feed, and the stream is its own resolved stream.
        if ((streamObj is LispFileStream || streamObj is LispInputStream)
            && ((LispStream)streamObj).IsInput
            && ((LispStream)streamObj).UnreadCharValue == -1 && !IsBinaryStream(streamObj))
        {
            int pc = GetTextReader(streamObj).Read();
            if (pc == -1)
            {
                if (IsTruthy(eofErrorP))
                    throw new LispErrorException(MakeEndOfFileError(streamObj));
                return eofValue;
            }
            return LispChar.Make((char)pc);
        }
        CheckCharacterInput(streamObj);
        var stream = ResolveLispStream(streamObj);
        if (stream.UnreadCharValue != -1)
        {
            char ch = (char)stream.UnreadCharValue;
            stream.UnreadCharValue = -1;
            // Don't echo unread characters (CLHS: unread-char reverses the echo)
            return LispChar.Make(ch);
        }
        // The reader of the designator itself, not of the stream it resolves to: an echo
        // stream's reader echoes what it reads.
        TextReader reader = GetTextReader(streamObj);
        int c = reader.Read();
        if (c == -1)
        {
            if (IsTruthy(eofErrorP))
                throw new LispErrorException(MakeEndOfFileError(streamObj));
            return eofValue;
        }
        return LispChar.Make((char)c);
    }

    /// <summary>Read the next character from a stream, advancing through concatenated streams if needed. Returns -1 on true EOF.</summary>
    private static int ReadCharFromStream(LispObject stream)
    {
        TextReader reader = GetTextReader(stream);
        int ch = reader.Read();
        if (ch != -1) return ch;
        // For concatenated streams, GetTextReader already advances CurrentIndex on Peek/Read,
        // but if the reader returned -1, try re-resolving
        reader = GetTextReader(stream);
        return reader.Read();
    }

    /// <summary>Peek at the next character from a stream, advancing through concatenated streams if needed. Returns -1 on true EOF.</summary>
    private static int PeekCharFromStream(LispObject stream)
    {
        TextReader reader = GetTextReader(stream);
        int ch = reader.Peek();
        if (ch != -1) return ch;
        // Re-resolve in case GetTextReader advanced the concatenated stream
        reader = GetTextReader(stream);
        return reader.Peek();
    }

    // Peek at a gray character input stream via the stream-peek-char /
    // stream-read-char generics, honoring the three peek-type modes. Kept
    // separate so PeekChar's LispStream path (which relies on UnreadCharValue)
    // is not entangled with gray dispatch.
    private static LispObject PeekCharGray(LispObject peekType, LispInstance gs, LispObject eofErrorP, LispObject eofValue)
    {
        var peekFn = GrayStreamLookup.StreamPeekChar.Get()
            ?? throw new LispErrorException(new LispError("Gray stream: STREAM-PEEK-CHAR not defined"));
        var readFn = GrayStreamLookup.StreamReadChar.Get()
            ?? throw new LispErrorException(new LispError("Gray stream: STREAM-READ-CHAR not defined"));
        static bool IsEof(LispObject r) => r is Symbol s && s.Name == "EOF";
        LispObject Eof()
        {
            if (IsTruthy(eofErrorP)) throw new LispErrorException(MakeEndOfFileError(gs));
            return eofValue;
        }
        // A character or T as the peek-type: read characters until the one that matches, then
        // put that one back with a single STREAM-UNREAD-CHAR, as SBCL does.
        if (peekType is LispChar || peekType is T)
        {
            var unreadFn = GrayStreamLookup.StreamUnreadChar.Get()
                ?? throw new LispErrorException(new LispError("Gray stream: STREAM-UNREAD-CHAR not defined"));
            LispReadtable? readtable = null;
            if (peekType is T)
            {
                var rtObj = DynamicBindings.Get(ReadtableSym);
                readtable = rtObj is LispReadtable lrt ? lrt : Startup.StandardReadtable;
            }
            while (true)
            {
                var p = CallForPrimary(readFn, gs);
                if (IsEof(p)) return Eof();
                if (p is not LispChar pc) return Eof();
                bool match = peekType is LispChar targetChar
                    ? pc.Value == targetChar.Value
                    : readtable!.GetSyntaxType(pc.Value) != SyntaxType.Whitespace;
                if (match)
                {
                    CallForPrimary(unreadFn, gs, pc);
                    return pc;
                }
            }
        }
        // NIL peek-type: peek at the next character.
        var r = CallForPrimary(peekFn, gs);
        return IsEof(r) ? Eof() : r;
    }

    [ThreadStatic] public static long PeekCharSkipHits;

    public static LispObject PeekChar(LispObject peekType, LispObject streamObj, LispObject eofErrorP, LispObject eofValue)
    {
        if (peekType == Nil.Instance && streamObj.GetType() == typeof(LispFileStream))
        {
            var fs = System.Runtime.CompilerServices.Unsafe.As<LispFileStream>(streamObj);
            if (!fs.IsClosed && fs.IsCharacterElementKnown && fs.InputReader is ByteTrackingReader btr
                && fs.UnreadCharValue == -1 && btr.TryPeekAscii(out char ac))
                return LispChar.Ascii(ac);
        }
        // The plain PEEK-CHAR NIL on a string input stream with nothing unread, open: the next character from its reader.
        if (peekType == Nil.Instance && streamObj.GetType() == typeof(LispStringInputStream))
        {
            var sis = System.Runtime.CompilerServices.Unsafe.As<LispStringInputStream>(streamObj);
            if (sis.UnreadCharValue == -1 && !sis.IsClosed && sis.Reader is StringPositionReader spr)
            {
                int c = spr.Peek();
                if (c != -1) return LispChar.Make((char)c);
            }
        }
        return PeekCharMore(peekType, streamObj, eofErrorP, eofValue);
    }

    private static LispObject PeekCharMore(LispObject peekType, LispObject streamObj, LispObject eofErrorP, LispObject eofValue)
    {
        if (peekType is not Nil && peekType is not T && peekType is not LispChar)
            throw new LispErrorException(new LispTypeError("PEEK-CHAR: peek-type is not NIL, T or a character", peekType,
                List(Startup.Sym("OR"), List(Startup.Sym("MEMBER"), Nil.Instance, T.Instance), Startup.Sym("CHARACTER"))));
        // A character file stream between characters with an ASCII byte next: the plain PEEK-CHAR NIL.
        if (peekType is Nil && streamObj.GetType() == typeof(LispFileStream))
        {
            var fs = System.Runtime.CompilerServices.Unsafe.As<LispFileStream>(streamObj);
            if (!fs.IsClosed && fs.IsCharacterElement && fs.InputReader is ByteTrackingReader btr)
            {
                int u = fs.UnreadCharValue;
                if (u != -1) return LispChar.Make((char)u);
                if (btr.TryPeekAscii(out char fc)) return LispChar.Make(fc);
            }
        }
        // The next character of a string input stream with nothing unread, the plain PEEK-CHAR NIL.
        if (peekType is Nil && streamObj.GetType() == typeof(LispStringInputStream))
        {
            var sis = System.Runtime.CompilerServices.Unsafe.As<LispStringInputStream>(streamObj);
            if (sis.UnreadCharValue == -1 && !sis.IsClosed && sis.Reader is StringPositionReader spr)
            {
                int c = spr.Peek();
                if (c != -1) return LispChar.Make((char)c);
            }
            else if (!sis.IsClosed && sis.UnreadCharValue != -1)
            {
                StringUnreadFastHits++;
                return LispChar.Make((char)sis.UnreadCharValue);
            }
        }
        // PEEK-CHAR T on a string input stream: the whitespace in front of the next character is consumed
        // from the reader where it is, and the next character is answered; reaching the end takes the
        // long way, which reports it.
        if (peekType is T && streamObj.GetType() == typeof(LispStringInputStream))
        {
            var sis = System.Runtime.CompilerServices.Unsafe.As<LispStringInputStream>(streamObj);
            if (!sis.IsClosed && sis.Reader is StringPositionReader spr)
            {
                var rtObj = DynamicBindings.Get(ReadtableSym);
                var readtable = rtObj is LispReadtable lrt ? lrt : Startup.StandardReadtable;
                int u = sis.UnreadCharValue;
                if (u != -1)
                {
                    if (readtable.GetSyntaxType((char)u) != SyntaxType.Whitespace)
                    {
                        PeekCharSkipHits++;
                        return LispChar.Make((char)u);
                    }
                    sis.UnreadCharValue = -1;
                }
                int c;
                while ((c = spr.Peek()) != -1)
                {
                    if (readtable.GetSyntaxType((char)c) != SyntaxType.Whitespace)
                    {
                        PeekCharSkipHits++;
                        return LispChar.Make((char)c);
                    }
                    spr.Read();
                }
            }
        }
        return PeekCharGuarded(peekType, streamObj, eofErrorP, eofValue);
    }

    private static LispObject PeekCharGuarded(LispObject peekType, LispObject streamObj, LispObject eofErrorP, LispObject eofValue)
        => GuardStreamIO(streamObj, peekType, streamObj, eofErrorP, eofValue,
                         static (pt, st, ee, ev) => PeekCharUnguarded(pt, st, ee, ev));

    private static LispObject PeekCharUnguarded(LispObject peekType, LispObject streamObj, LispObject eofErrorP, LispObject eofValue)
    {
        // Gray character input stream: dispatch to the stream-peek-char /
        // stream-read-char generics (ResolveLispStream would drop the instance
        // to *standard-input*, and the LispStream path below assumes a
        // resolvable stream with an UnreadCharValue slot).
        LispStream stream;
        var plainIn = PlainCharInput(streamObj);
        if (plainIn != null)
        {
            stream = plainIn;
        }
        else
        {
            if (streamObj is LispInstance grIn && IsGrayStream(grIn))
                return PeekCharGray(peekType, grIn, eofErrorP, eofValue);

            CheckCharacterInput(streamObj);
            stream = ResolveLispStream(streamObj);
        }
        // PEEK-CHAR echoes only the characters it passes over (they are consumed, by the
        // echo stream's own reader); the character it stops at is not consumed and is
        // echoed when it is read. CLHS does not say whether a peeked character is echoed;
        // SBCL echoes it at the peek, CLISP at the read, and this follows CLISP.

        if (peekType is LispChar targetChar)
        {
            // peek-type is a character: skip until that character is found
            // But first check unread char
            if (stream.UnreadCharValue != -1)
            {
                if ((char)stream.UnreadCharValue == targetChar.Value)
                    return LispChar.Make((char)stream.UnreadCharValue);
                // Consume unread char (doesn't match). Per CLHS, unread chars are assumed
                // already echoed: don't echo again.
                stream.UnreadCharValue = -1;
            }
            int ch;
            while ((ch = PeekCharFromStream(streamObj)) != -1 && (char)ch != targetChar.Value)
            {
                ReadCharFromStream(streamObj);
            }
            if (ch == -1)
            {
                if (IsTruthy(eofErrorP))
                    throw new LispErrorException(MakeEndOfFileError(streamObj));
                return eofValue;
            }
            return LispChar.Make((char)ch);
        }
        else if (peekType is T)
        {
            // Skip characters with whitespace[2] syntax type in the current readtable
            var rtObj = DynamicBindings.Get(ReadtableSym);
            var readtable = rtObj is LispReadtable lrt ? lrt : Startup.StandardReadtable;
            // Check unread char first
            if (stream.UnreadCharValue != -1)
            {
                if (readtable.GetSyntaxType((char)stream.UnreadCharValue) != SyntaxType.Whitespace)
                    return LispChar.Make((char)stream.UnreadCharValue);
                // Consume whitespace unread char. Per CLHS, unread chars are assumed
                // already echoed: don't echo again.
                stream.UnreadCharValue = -1;
            }
            int ch;
            while ((ch = PeekCharFromStream(streamObj)) != -1 && readtable.GetSyntaxType((char)ch) == SyntaxType.Whitespace)
            {
                ReadCharFromStream(streamObj);
            }
            if (ch == -1)
            {
                if (IsTruthy(eofErrorP))
                    throw new LispErrorException(MakeEndOfFileError(streamObj));
                return eofValue;
            }
            return LispChar.Make((char)ch);
        }
        else
        {
            // NIL peek-type: just peek at next character (no echo for peek)
            if (stream.UnreadCharValue != -1)
                return LispChar.Make((char)stream.UnreadCharValue);
            int c = PeekCharFromStream(streamObj);
            if (c == -1)
            {
                if (IsTruthy(eofErrorP))
                    throw new LispErrorException(MakeEndOfFileError(streamObj));
                return eofValue;
            }
            return LispChar.Make((char)c);
        }
    }

    public static LispObject UnreadChar(LispObject ch, LispObject streamObj)
    {
        if (ch is not LispChar lc)
            throw new LispErrorException(new LispTypeError("UNREAD-CHAR: not a character", ch));
        // Gray character input stream: dispatch to the stream-unread-char
        // generic. ResolveLispStream would otherwise drop the CLOS instance to
        // *standard-input* (its default: branch), silently unreading onto stdin
        // while the gray stream lost the character.
        if (streamObj is LispInstance grIn && IsGrayStream(grIn))
        {
            var fn = GrayStreamLookup.StreamUnreadChar.Get();
            if (fn != null)
            {
                CallForPrimary(fn, grIn, lc);
                return Nil.Instance;
            }
        }
        // A file or string input stream of the usual classes is its own resolved stream.
        var st0 = streamObj.GetType();
        if (st0 == typeof(LispFileStream) || st0 == typeof(LispStringInputStream))
        {
            var ls0 = System.Runtime.CompilerServices.Unsafe.As<LispStream>(streamObj);
            if (ls0.IsInput) { ls0.UnreadCharValue = lc.Value; return Nil.Instance; }
        }
        var stream = ResolveLispStream(streamObj);
        stream.UnreadCharValue = lc.Value;
        return Nil.Instance;
    }

    public static LispObject FilePosition(LispObject[] args)
    {
        if (args.Length < 1)
            throw new LispErrorException(new LispProgramError("FILE-POSITION: wrong number of arguments"));
        if (args.Length > 2) throw new LispErrorException(new LispProgramError($"FILE-POSITION: wrong number of arguments: {args.Length} (expected 1-2)"));
        if (args[0] is not LispStream && !(args[0] is LispInstance grStream && IsGrayStream(grStream)))
            throw new LispErrorException(new LispTypeError(
                $"FILE-POSITION: not a stream: {FormatObject(args[0], true)}", args[0], Startup.Sym("STREAM")));
        // A closed stream is a stream-error here, as it already is for read/write.
        // FILE-LENGTH deliberately does not check: SBCL answers it on a closed
        // stream too, and matching that keeps portable code working.
        if (args[0] is LispStream closed && closed.IsClosed)
            throw new LispErrorException(MakeStreamError(args[0], "FILE-POSITION"));
        // CLHS: the position is :START, :END or a non-negative integer.
        if (args.Length == 2)
        {
            bool valid = args[1] is Fixnum pf ? pf.Value >= 0
                       : args[1] is Bignum pb ? pb.Value.Sign >= 0
                       : args[1] is Symbol ps && ps.HomePackage?.Name == "KEYWORD"
                         && (ps.Name == "START" || ps.Name == "END");
            if (!valid)
                throw new LispErrorException(new LispTypeError(
                    "FILE-POSITION: position must be :START, :END or a non-negative integer", args[1],
                    List(Startup.Sym("OR"),
                         List(Startup.Sym("MEMBER"), Startup.Keyword("START"), Startup.Keyword("END")),
                         List(Startup.Sym("INTEGER"), Fixnum.Make(0), Startup.Sym("*")))));
        }
        // Synonym stream: the query is about the stream in the symbol's value.
        if (args[0] is LispSynonymStream syn)
        {
            args[0] = DynamicBindings.Get(syn.Symbol);
            return FilePosition(args);
        }
        // Broadcast stream: return file-position of last component, or 0 if empty
        if (args[0] is LispBroadcastStream bs)
        {
            if (bs.Streams.Length == 0)
                return args.Length == 1 ? Fixnum.Make(0) : T.Instance;
            args[0] = bs.Streams[^1];
            return FilePosition(args);
        }
        // String input streams track position via PositionTrackingReader
        if (args[0] is LispStringInputStream sis)
        {
            if (args.Length == 1)
            {
                // A character pushed back with UNREAD-CHAR has not been consumed:
                // the next READ-CHAR returns it again, so the stream sits one
                // character before what the underlying reader has taken. Reading
                // and unreading a character has to leave the position where it
                // started, which is how code that peeks by read-then-unread --
                // Eclector's whitespace skipping, for one -- reports where a form
                // began.
                var at = sis.Position - (sis.UnreadCharValue != -1 ? 1 : 0);
                return Fixnum.Make(sis.ReportsFileBytes ? sis.FileByteOf(at) : at - sis.Origin);
            }
            // Setf position: reposition the underlying StringReader
            LispObject posArg = args[1];
            if (posArg is Symbol kwPos && kwPos.HomePackage?.Name == "KEYWORD" && !sis.ReportsFileBytes)
            {
                if (kwPos.Name == "START") posArg = Fixnum.Make(0);
                else if (kwPos.Name == "END") posArg = Fixnum.Make(sis.EndOffset - sis.Origin);
            }
            if (posArg is Fixnum pos)
            {
                if (pos.Value < 0) return Nil.Instance;
                long target = pos.Value + sis.Origin;
                if (target > int.MaxValue) return Nil.Instance;
                if (sis.ReportsFileBytes)
                {
                    target = sis.CharAtFileByte(pos.Value);
                    if (target < 0) return Nil.Instance;
                }
                if (sis.SeekToPosition((int)target))
                {
                    // The pushed-back character belonged to the old position.
                    sis.UnreadCharValue = -1;
                    return Fixnum.Make(pos.Value);
                }
            }
            return Nil.Instance;
        }
        // String output streams track position
        if (args[0] is LispStringOutputStream sos)
        {
            if (args.Length == 1)
                return Fixnum.Make(sos.GetString().Length);
            return Nil.Instance;
        }
        // Gray stream: dispatch to stream-file-position / (setf stream-file-position)
        if (args[0] is LispInstance gi && IsGrayStream(gi))
        {
            Symbol? fpSym = null;
            var grayPkg = Package.FindPackage("DOTCL-GRAY");
            if (grayPkg != null)
            {
                var (sym, status) = grayPkg.FindSymbol("STREAM-FILE-POSITION");
                if (status != SymbolStatus.None) fpSym = sym;
            }
            if (fpSym != null)
            {
                if (args.Length == 1)
                {
                    // Getter: (stream-file-position stream)
                    var fn = fpSym.Function as LispFunction;
                    if (fn != null) return fn.Invoke(new LispObject[] { gi });
                }
                else
                {
                    // Setter: ((setf stream-file-position) pos stream)
                    var setfFn = fpSym.SetfFunction as LispFunction;
                    if (setfFn != null)
                        return setfFn.Invoke(new LispObject[] { args[1], gi });
                }
            }
            return Nil.Instance;
        }
        if (args[0] is not LispFileStream fs)
            return Nil.Instance;

        if (args.Length == 1)
        {
            // Query position
            try
            {
                int byteWidth = GetBinaryByteWidth(fs);
                if (fs.InputReader is ByteTrackingReader sr && IsCharacterFileStream(fs))
                {
                    // On an :IO stream the last operation may have been a write,
                    // which the reader has not seen.
                    if (sr.SharesStreamWithWriter)
                    {
                        (fs.OutputWriter as StreamWriter)?.Flush();
                        sr.SyncWithWriter();
                    }
                    // The reader's own count, not BaseStream.Position: the latter is
                    // where the byte buffer was filled to, which is past every
                    // character not yet handed out. That is the whole bug -- one
                    // READ-CHAR of a ten-byte file answered 10.
                    //
                    // A character pushed back with UNREAD-CHAR has not been consumed,
                    // so the stream sits one character before what the reader has
                    // taken. The string input branch above makes the same adjustment.
                    long pos = sr.BytePosition;
                    if (fs.UnreadCharValue != -1)
                        pos -= sr.ByteCountOf((char)fs.UnreadCharValue);
                    if (pos < 0) pos = 0;
                    return Fixnum.Make(byteWidth > 1 ? pos / byteWidth : pos);
                }
                // Binary file stream: the bytes never reach the decoder, since
                // READ-BYTE takes them straight off BaseStream. Its position is
                // exact there, and is what this always answered.
                if (fs.InputReader is ByteTrackingReader bsr)
                {
                    long bpos = bsr.BaseStream.Position;
                    return Fixnum.Make(byteWidth > 1 ? bpos / byteWidth : bpos);
                }
                if (fs.OutputWriter is StreamWriter sw)
                {
                    sw.Flush();
                    long pos = sw.BaseStream.Position;
                    return Fixnum.Make(byteWidth > 1 ? pos / byteWidth : pos);
                }
            }
            catch { }
            return Nil.Instance;
        }
        else
        {
            // Set position
            var posSpec = args[1];
            long newPos;
            bool isEnd = false;
            if (posSpec is Symbol sym && sym.Name == "START")
                newPos = 0;
            else if (posSpec is Symbol sym2 && sym2.Name == "END")
            {
                newPos = -1;
                isEnd = true;
            }
            else if (posSpec is Fixnum fix)
                newPos = fix.Value;
            else if (posSpec is Bignum big)
                newPos = (long)big.Value;
            else
                return Nil.Instance;

            int byteWidth = GetBinaryByteWidth(fs);
            if (byteWidth > 1 && !isEnd && newPos > 0)
                newPos *= byteWidth;

            try
            {
                if (fs.InputReader is ByteTrackingReader sr)
                {
                    if (isEnd)
                        sr.BaseStream.Seek(0, SeekOrigin.End);
                    else
                        sr.BaseStream.Seek(newPos, SeekOrigin.Begin);
                    sr.ResetTo(sr.BaseStream.Position);
                    // The pushed-back character belonged to the old position.
                    fs.UnreadCharValue = -1;
                    return T.Instance;
                }
                if (fs.OutputWriter is StreamWriter sw)
                {
                    sw.Flush();
                    if (isEnd)
                        sw.BaseStream.Seek(0, SeekOrigin.End);
                    else
                        sw.BaseStream.Seek(newPos, SeekOrigin.Begin);
                    return T.Instance;
                }
            }
            catch { }
            return Nil.Instance;
        }
    }

    public static LispObject FileLength(LispObject stream)
    {
        // Broadcast stream: return file-length of last component, or 0 if empty
        if (stream is LispBroadcastStream bs)
        {
            if (bs.Streams.Length == 0) return Fixnum.Make(0);
            return FileLength(bs.Streams[^1]);
        }
        // Synonym stream: delegate to underlying stream
        if (stream is LispSynonymStream syn)
        {
            var resolved = DynamicBindings.TryGet(syn.Symbol, out var val) ? val : syn.Symbol.Value;
            if (resolved is LispStream)
                return FileLength(resolved);
        }
        if (stream is not LispFileStream fs)
            throw new LispErrorException(new LispTypeError("FILE-LENGTH: not a file stream", stream, Startup.Sym("FILE-STREAM")));
        try
        {
            int byteWidth = GetBinaryByteWidth(fs);
            if (fs.InputReader is ByteTrackingReader sr)
                return Fixnum.Make(sr.BaseStream.Length / byteWidth);
            if (fs.OutputWriter is StreamWriter sw)
            {
                sw.Flush();
                return Fixnum.Make(sw.BaseStream.Length / byteWidth);
            }
        }
        catch { }
        return Nil.Instance;
    }

    /// <summary>Resolve a CL stream designator to a TextWriter.
    /// NIL -> *standard-output*, T -> *terminal-io* (output side), stream -> stream's writer.</summary>
    private static TextWriter ResolveOutputStreamDesignator(LispObject stream)
    {
        if (stream is Nil)
            stream = DynamicBindings.Get(Startup.Sym("*STANDARD-OUTPUT*"));
        else if (stream is T)
            stream = DynamicBindings.Get(Startup.Sym("*TERMINAL-IO*"));

        return GetTextWriter(stream);
    }

    /// <summary>The output stream behind echo, two-way and synonym wrappers, in any nesting
    /// (a synonym of an echo stream, an echo stream of a two-way stream).</summary>
    internal static LispObject ResolveOutputWrappers(LispObject stream)
    {
        while (true)
        {
            switch (stream)
            {
                case LispEchoStream es: stream = es.OutputStream; continue;
                case LispTwoWayStream tw: stream = tw.OutputStream; continue;
                case LispSynonymStream syn: stream = DynamicBindings.Get(syn.Symbol); continue;
                default: return stream;
            }
        }
    }

    /// <summary>The input stream behind echo, two-way and synonym wrappers.</summary>
    internal static LispObject ResolveInputWrappers(LispObject stream)
    {
        while (true)
        {
            switch (stream)
            {
                case LispEchoStream es: stream = es.InputStream; continue;
                case LispTwoWayStream tw: stream = tw.InputStream; continue;
                case LispSynonymStream syn: stream = DynamicBindings.Get(syn.Symbol); continue;
                default: return stream;
            }
        }
    }

    /// <summary>An input operation on a stream that is not an input stream (reached through any
    /// wrappers, a synonym of an output-only stream for one) is a TYPE-ERROR.</summary>
    internal static void RequireInputDirection(LispObject stream, string op)
    {
        var resolved = ResolveInputWrappers(stream);
        if (resolved is LispStream ls && !ls.IsInput)
            throw new LispErrorException(new LispTypeError(
                $"{op}: not an input stream", resolved, Startup.Sym("INPUT-STREAM")));
    }

    /// <summary>A stream operation on a closed component of a composite stream signals, as on a closed stream itself.</summary>
    internal static void RequireOpen(LispObject resolved, string op)
    {
        if (resolved is LispStream ls && ls.IsClosed)
            throw new LispErrorException(MakeStreamError(resolved, op));
    }

    /// <summary>Update AtLineStart on the underlying LispStream after writing lastChar.</summary>
    internal static void UpdateAtLineStart(LispObject stream, char lastChar)
    {
        LispObject resolved = stream;
        if (resolved is Nil) resolved = DynamicBindings.Get(Startup.Sym("*STANDARD-OUTPUT*"));
        else if (resolved is T) resolved = DynamicBindings.Get(Startup.Sym("*TERMINAL-IO*"));
        resolved = ResolveOutputWrappers(resolved);
        if (resolved is LispStream ls) ls.AtLineStart = (lastChar == '\n');
    }

    public static LispObject WriteChar(LispObject ch, LispObject stream)
    {
        // A character to an open character file stream, no pretty-printer block active: straight into the
        // stream's column-tracking writer (no type switch, no span, one thread-static read).
        if (ch is LispChar fc && stream.GetType() == typeof(LispFileStream))
        {
            var w = PlainFileCharWriter(stream);
            if (w != null)
            {
                try
                {
                    if (w.TryWriteCharPlain(fc.Value))
                    {
                        System.Runtime.CompilerServices.Unsafe.As<LispFileStream>(stream).AtLineStart = fc.Value == '\n';
                        return ch;
                    }
                }
                catch (System.IO.IOException ex) { throw StreamIOError(stream, ex); }
                catch (System.ObjectDisposedException ex) { throw StreamIOError(stream, ex); }
            }
        }
        // A character to an open host-writer stream (a string output stream, a
        // WITH-OUTPUT-TO-STRING), no pretty-printer block active: the writer is the stream's own
        // and cannot fail the way a file or socket can, so there is no guard to enter either.
        // The plain case of that, straight to the stream's builder (no writer call).
        if (ch.GetType() == typeof(LispChar) && stream.GetType() == typeof(LispStringOutputStream) && !_pprintActive)
        {
            var sso = System.Runtime.CompilerServices.Unsafe.As<LispStringOutputStream>(stream);
            if (sso.PlainBuilder is { } sb && !sso.IsClosed && sso.IsCharacterElementKnown)
            {
                char dc = System.Runtime.CompilerServices.Unsafe.As<LispChar>(ch).Value;
                sb.Append(dc);
                sso.AtLineStart = dc == '\n';
                sso.DirectCharWrites++;
                return ch;
            }
        }
        if (ch is LispChar c && PlainStringStreamWriter(stream) is { } sw)
        {
            sw.Write(c.Value);
            System.Runtime.CompilerServices.Unsafe.As<LispStringOutputStream>(stream).AtLineStart = c.Value == '\n';
            return ch;
        }
        return GuardStreamIO(stream, ch, stream, static (c, st) => WriteCharUnguarded(c, st));
    }

    /// <summary>The column-tracking writer of an open character file stream when nothing but the plain path is
    /// in play (no pretty-printer block open); else null and the caller takes the general path.</summary>
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    internal static ColumnStreamWriter? PlainFileCharWriter(LispObject stream)
    {
        var fs = System.Runtime.CompilerServices.Unsafe.As<LispFileStream>(stream);
        if (fs.IsClosed || !fs.IsCharacterElement || _pprintActive) return null;
        return fs.OutputWriter as ColumnStreamWriter;
    }

    private static LispObject WriteCharUnguarded(LispObject ch, LispObject stream)
    {
        if (ch is not LispChar lc)
            throw new LispErrorException(new LispTypeError("WRITE-CHAR: not a character", ch));
        // A file opened for bytes (not :element-type :default, which takes both) is not a
        // character stream.
        if (stream is LispFileStream bfs && bfs.IsOutput && !bfs.Bivalent && IsIntegerElementType(bfs.ElementType))
            throw new LispErrorException(new LispTypeError("WRITE-CHAR: not a character output stream", stream, Startup.Sym("STREAM")));

        // A file or string output stream itself, with no pretty-printer block open: the
        // writer is the stream's own, there is no pending break or block to track, and
        // the stream's line-start flag is the only state to keep.
        if (!_pprintActive && (stream is LispFileStream || stream is LispOutputStream))
        {
            GetTextWriter(stream).Write(lc.Value);
            ((LispStream)stream).AtLineStart = lc.Value == '\n';
            return ch;
        }
        var writer = ResolveOutputStreamDesignator(stream);
        if (PprintUnrelatedWriter(writer))
        {
            writer.Write(lc.Value);
            UpdateAtLineStart(stream, lc.Value);
            return ch;
        }
        PprintFlushPendingBreak(writer);
        writer.Write(lc.Value);
        PprintTrackWriteChar(lc.Value);
        UpdateAtLineStart(stream, lc.Value);
        if (lc.Value == '\n')
            PprintAfterNewline(writer);
        return ch;
    }

    private static LispErrorException NotAString(string fn, LispObject obj)
        => new LispErrorException(new LispTypeError($"{fn}: not a string: {FormatObject(obj, true)}", obj, Startup.Sym("STRING")));

    private static void CheckStringBounds(string fn, string s, int start, int end)
        => CheckStringBounds(fn, s.Length, start, end);

    private static void CheckStringBounds(string fn, int len, int start, int end)
    {
        if (end > len || start > end)
            throw new LispErrorException(new LispTypeError(
                $"{fn}: bounding indices {start} and {end} are invalid for a string of length {len}",
                Fixnum.Make(start > end ? start : end), Startup.Sym("INTEGER")));
    }

    private static bool TryStringText(LispObject str, out ReadOnlySpan<char> span)
    {
        if (str is LispString ls)
        {
            span = ls.Value.AsSpan();
            return true;
        }
        if (str is LispVector v && (v.IsCharVector || v.ElementTypeName == "NIL"))
        {
            span = v.CharSpan;
            return true;
        }
        span = default;
        return false;
    }

    public static LispObject WriteString(LispObject[] args)
        => GuardStreamIO(args.Length > 1 ? args[1] : Nil.Instance, args,
                         static a => WriteStringUnguarded(a));

    // Keyword-free entry points. (write-string s stream) is the shape that
    // actually runs in output-heavy code, and routing it through the args-array
    // form costs a LispObject[] per call for nothing -- the compiler emits a
    // direct call to these instead (see the WRITE-STRING/WRITE-LINE entries in
    // cil-forms-dispatch.lisp).
    /// <summary>The StringWriter of an open string output stream when nothing but the plain path is in play (no
    /// pretty-printer block open, a character stream): the writer is the stream's own and cannot fail the way a
    /// file or socket can, so the guard and the type switches are not needed. Else null.</summary>
    /// <summary>Writes that took the plain string-stream path. A diagnostic for tests.</summary>
    public static long PlainStringStreamWrites;

    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    private static System.IO.StringWriter? PlainStringStreamWriter(LispObject stream)
    {
        if (stream.GetType() == typeof(LispStringOutputStream) && !_pprintActive)
        {
            var sso = System.Runtime.CompilerServices.Unsafe.As<LispStringOutputStream>(stream);
            if (!sso.IsClosed && sso.IsCharacterElement && sso.Writer.GetType() == typeof(System.IO.StringWriter))
            {
                PlainStringStreamWrites++;
                return System.Runtime.CompilerServices.Unsafe.As<System.IO.StringWriter>(sso.Writer);
            }
        }
        return null;
    }

    public static LispObject WriteString2(LispObject str, LispObject stream)
    {
        if (str is LispString pls && PlainStringStreamWriter(stream) is { } pw)
        {
            var s = pls.Value;
            pw.Write(s);
            if (s.Length > 0) System.Runtime.CompilerServices.Unsafe.As<LispStringOutputStream>(stream).AtLineStart = s[s.Length - 1] == '\n';
            return str;
        }
        return GuardStreamIO(stream, str, stream, static (t, st) => WriteStringSimple(t, st, false));
    }

    public static LispObject WriteString1(LispObject str)
        => WriteString2(str, DynamicBindings.Get(Startup.Sym("*STANDARD-OUTPUT*")));

    public static LispObject WriteString4(LispObject str, LispObject stream, LispObject start, LispObject end)
    {
        if (TryStringText(str, out var span)
            && start is Fixnum sf && sf.Value >= 0
            && PlainStringStreamWriter(stream) is { } pw)
        {
            long e = end is Fixnum ef ? ef.Value : end is Nil ? span.Length : -1;
            if (e >= sf.Value && e <= span.Length && sf.Value <= span.Length)
            {
                WriteTextRange(pw, span, (int)sf.Value, (int)e);
                if (e > sf.Value) System.Runtime.CompilerServices.Unsafe.As<LispStringOutputStream>(stream).AtLineStart = span[(int)e - 1] == '\n';
                return str;
            }
        }
        return GuardStreamIO(stream, str, stream, start, end,
                             static (t, st, a, b) => WriteStringRange(t, st, a, b, false));
    }

    public static LispObject WriteLine2(LispObject str, LispObject stream)
    {
        if (str is LispString pls && PlainStringStreamWriter(stream) is { } pw)
        {
            pw.Write(pls.Value);
            pw.Write('\n');
            System.Runtime.CompilerServices.Unsafe.As<LispStringOutputStream>(stream).AtLineStart = true;
            return str;
        }
        return GuardStreamIO(stream, str, stream, static (t, st) => WriteStringSimple(t, st, true));
    }

    public static LispObject WriteLine4(LispObject str, LispObject stream, LispObject start, LispObject end)
        => GuardStreamIO(stream, str, stream, start, end,
                         static (t, st, a, b) => WriteStringRange(t, st, a, b, true));

    public static LispObject WriteLine1(LispObject str)
        => WriteLine2(str, DynamicBindings.Get(Startup.Sym("*STANDARD-OUTPUT*")));

    private static string StringDesignatorText(LispObject str, bool newline)
        => str switch
        {
            LispString ls => ls.Value,
            LispVector vec when vec.IsCharVector || vec.ElementTypeName == "NIL" => vec.ToCharString(),
            _ => throw NotAString(newline ? "WRITE-LINE" : "WRITE-STRING", str)
        };

    private static void WriteTextRange(TextWriter writer, string s, int start, int end)
    {
        if (start == 0 && end == s.Length) { writer.Write(s); return; }
        if (writer.GetType() == typeof(System.IO.StringWriter))
        {
#if NETSTANDARD2_0
            ((System.IO.StringWriter)writer).GetStringBuilder().Append(s, start, end - start);
#else
            ((System.IO.StringWriter)writer).GetStringBuilder().Append(s.AsSpan(start, end - start));
#endif
            return;
        }
#if NETSTANDARD2_0
        writer.Write(s.Substring(start, end - start));
#else
        // The span overload: a writer that takes spans (StreamWriter, StringWriter, ours) copies
        // from the string itself; the base class rents a pooled buffer. No substring is made.
        writer.Write(s.AsSpan(start, end - start));
#endif
    }

    private static void WriteTextRange(TextWriter writer, ReadOnlySpan<char> s, int start, int end)
    {
        if (end <= start) return;
        if (start == 0 && end == s.Length)
        {
            if (writer.GetType() == typeof(System.IO.StringWriter))
            {
#if NETSTANDARD2_0
                ((System.IO.StringWriter)writer).GetStringBuilder().Append(s.ToString());
#else
                ((System.IO.StringWriter)writer).GetStringBuilder().Append(s);
#endif
                return;
            }
#if NETSTANDARD2_0
            writer.Write(s.ToString());
#else
            writer.Write(s);
#endif
            return;
        }
        var slice = s.Slice(start, end - start);
        if (writer.GetType() == typeof(System.IO.StringWriter))
        {
#if NETSTANDARD2_0
            ((System.IO.StringWriter)writer).GetStringBuilder().Append(slice.ToString());
#else
            ((System.IO.StringWriter)writer).GetStringBuilder().Append(slice);
#endif
            return;
        }
#if NETSTANDARD2_0
        writer.Write(slice.ToString());
#else
        writer.Write(slice);
#endif
    }

    private static LispObject WriteStringRange(LispObject str, LispObject stream,
                                               LispObject startArg, LispObject endArg, bool newline)
    {
        string fname = newline ? "WRITE-LINE" : "WRITE-STRING";
        string? lit = null;
        ReadOnlySpan<char> span;
        if (str is LispString ls)
        {
            lit = ls.Value;
            span = lit.AsSpan();
        }
        else if (str is LispVector vec && (vec.IsCharVector || vec.ElementTypeName == "NIL"))
        {
            span = vec.CharSpan;
        }
        else
        {
            throw NotAString(fname, str);
        }
        CheckNotByteStream(stream, fname);
        if (startArg is not Fixnum sf || sf.Value < 0)
            throw new LispErrorException(new LispTypeError(fname + ": invalid :START value", startArg));
        int start = Runtime.ClampIndex(sf.Value);
        int len = span.Length;
        int end = len;
        if (endArg is not Nil)
        {
            if (endArg is not Fixnum ef || ef.Value < 0)
                throw new LispErrorException(new LispTypeError(fname + ": invalid :END value", endArg));
            end = Runtime.ClampIndex(ef.Value);
        }
        CheckStringBounds(fname, len, start, end);
        if (!_pprintActive && (stream is LispFileStream || stream is LispOutputStream))
        {
            var plainWriter = GetTextWriter(stream);
            WriteTextRange(plainWriter, span, start, end);
            if (newline)
            {
                plainWriter.Write('\n');
                ((LispStream)stream).AtLineStart = true;
            }
            else if (end > start)
                ((LispStream)stream).AtLineStart = span[end - 1] == '\n';
            return str;
        }
        var writer = ResolveOutputStreamDesignator(stream);
        bool unrelated = PprintUnrelatedWriter(writer);
        bool partial = start != 0 || end != len;
        string full = lit ?? span.ToString();
        if (newline)
        {
            if (writer is GrayStreamTextWriter grayWriter && partial && (!_pprintActive || unrelated))
            {
                grayWriter.WriteRange(full, start, end);
                writer.Write('\n');
                UpdateAtLineStart(stream, '\n');
                return str;
            }
            WriteLineText(writer, (start == 0 && end == len) ? full : full.Substring(start, end - start));
            UpdateAtLineStart(stream, '\n');
        }
        else
        {
            if (!unrelated) PprintFlushPendingBreak(writer);
            if (writer is GrayStreamTextWriter grayWriter && partial && (!_pprintActive || unrelated))
            {
                grayWriter.WriteRange(full, start, end);
                if (end > start) UpdateAtLineStart(stream, full[end - 1]);
                return str;
            }
            string text = (start == 0 && end == len) ? full : full.Substring(start, end - start);
            if (!unrelated) text = PprintPrefixLiteralNewlines(text);
            writer.Write(text);
            if (!unrelated) PprintTrackWrite(text);
            if (text.Length > 0) UpdateAtLineStart(stream, text[text.Length - 1]);
        }
        return str;
    }

    /// <summary>The output of WRITE-LINE: TEXT and a newline. Inside a logical
    /// block (on its stream) the lines it starts begin with the block's per-line
    /// prefix, as after WRITE-STRING and TERPRI.</summary>
    private static void WriteLineText(TextWriter writer, string text)
    {
        if (!_pprintActive || PprintUnrelatedWriter(writer))
        {
            writer.Write(text);
            writer.Write('\n');
            return;
        }
        PprintFlushPendingBreak(writer);
        var t = PprintPrefixLiteralNewlines(text + "\n");
        writer.Write(t);
        PprintTrackWrite(t);
    }

    // A file opened for bytes (not :element-type :default, which takes both) is not a
    // character stream.
    private static void CheckNotByteStream(LispObject stream, string fname)
    {
        if (stream is LispFileStream bfs && bfs.IsOutput && !bfs.Bivalent && IsIntegerElementType(bfs.ElementType))
            throw new LispErrorException(new LispTypeError(fname + ": not a character output stream", stream, Startup.Sym("STREAM")));
    }

    private static LispObject WriteStringSimple(LispObject str, LispObject stream, bool newline)
    {
        string s = str switch
        {
            LispString ls => ls.Value,
            LispVector vec when vec.IsCharVector || vec.ElementTypeName == "NIL" => vec.ToCharString(),
            _ => throw NotAString(newline ? "WRITE-LINE" : "WRITE-STRING", str)
        };
        CheckNotByteStream(stream, newline ? "WRITE-LINE" : "WRITE-STRING");
        // A file or string output stream itself, with no pretty-printer block open: the
        // text goes to the stream's own writer and only the line-start flag is kept.
        if (!_pprintActive && (stream is LispFileStream || stream is LispOutputStream))
        {
            var plainWriter = GetTextWriter(stream);
            plainWriter.Write(s);
            if (newline)
            {
                plainWriter.Write('\n');
                ((LispStream)stream).AtLineStart = true;
            }
            else if (s.Length > 0)
                ((LispStream)stream).AtLineStart = s[s.Length - 1] == '\n';
            return str;
        }
        var writer = ResolveOutputStreamDesignator(stream);
        if (newline)
        {
            WriteLineText(writer, s);
            UpdateAtLineStart(stream, '\n');
        }
        else if (PprintUnrelatedWriter(writer))
        {
            writer.Write(s);
            if (s.Length > 0) UpdateAtLineStart(stream, s[s.Length - 1]);
        }
        else
        {
            PprintFlushPendingBreak(writer);
            s = PprintPrefixLiteralNewlines(s);
            writer.Write(s);
            PprintTrackWrite(s);
            if (s.Length > 0) UpdateAtLineStart(stream, s[s.Length - 1]);
        }
        return str;
    }

    private static LispObject WriteStringUnguarded(LispObject[] args)
    {
        if (args.Length < 1)
            throw new LispErrorException(new LispProgramError("WRITE-STRING: wrong number of arguments"));
        var str = args[0];
        string s = str switch
        {
            LispString ls => ls.Value,
            LispVector vec when vec.IsCharVector || vec.ElementTypeName == "NIL" => vec.ToCharString(),
            _ => throw NotAString("WRITE-STRING", str)
        };
        var stream = args.Length > 1 ? args[1] : DynamicBindings.Get(Startup.Sym("*STANDARD-OUTPUT*"));
        CheckNotByteStream(stream, "WRITE-STRING");

        int start = 0, end = s.Length;
        int kwCount = args.Length - 2;
        if (kwCount > 0 && kwCount % 2 != 0)
            throw new LispErrorException(new LispProgramError("WRITE-STRING: odd number of keyword arguments"));
        bool allowOtherKeys = false;
        bool startSeen = false, endSeen = false;
        for (int i = 2; i < args.Length; i += 2)
        {
            if (i + 1 >= args.Length) break;
            var key = args[i] is Symbol ks ? ks.Name : args[i].ToString();
            if (key == "ALLOW-OTHER-KEYS")
            {
                allowOtherKeys = IsTruthy(args[i + 1]);
                break;
            }
        }
        for (int i = 2; i < args.Length; i += 2)
        {
            if (i + 1 >= args.Length) break;
            var key = args[i] is Symbol ks ? ks.Name : args[i].ToString();
            if (key == "START")
            {
                if (!startSeen)
                {
                    if (args[i + 1] is not Fixnum fx || fx.Value < 0)
                        throw new LispErrorException(new LispTypeError("WRITE-STRING: invalid :START value", args[i + 1]));
                    start = Runtime.ClampIndex(fx.Value);
                    startSeen = true;
                }
            }
            else if (key == "END")
            {
                if (!endSeen)
                {
                    if (args[i + 1] is not Nil)
                    {
                        if (args[i + 1] is not Fixnum fx2 || fx2.Value < 0)
                            throw new LispErrorException(new LispTypeError("WRITE-STRING: invalid :END value", args[i + 1]));
                        end = Runtime.ClampIndex(fx2.Value);
                    }
                    endSeen = true;
                }
            }
            else if (key != "ALLOW-OTHER-KEYS" && !allowOtherKeys)
                throw new LispErrorException(new LispProgramError($"WRITE-STRING: unknown keyword argument :{key}"));
        }

        CheckStringBounds("WRITE-STRING", s, start, end);
        if (!_pprintActive && (stream is LispFileStream || stream is LispOutputStream))
        {
            var plainWriter = GetTextWriter(stream);
            WriteTextRange(plainWriter, s, start, end);
            if (end > start) ((LispStream)stream).AtLineStart = s[end - 1] == '\n';
            return str;
        }
        var writer = ResolveOutputStreamDesignator(stream);
        bool unrelated = PprintUnrelatedWriter(writer);
        if (!unrelated) PprintFlushPendingBreak(writer);
        // The whole-string case is the common one (no :start/:end), and copying
        // it out only to hand it straight to the writer costs one string per
        // WRITE-STRING call.
        if (writer is GrayStreamTextWriter grayWriter && (start != 0 || end != s.Length) && (!_pprintActive || unrelated))
        {
            grayWriter.WriteRange(s, start, end);
            if (end > start) UpdateAtLineStart(stream, s[end - 1]);
            return str;
        }
        var substr = (start == 0 && end == s.Length) ? s : s.Substring(start, end - start);
        if (!unrelated) substr = PprintPrefixLiteralNewlines(substr);
        writer.Write(substr);
        if (!unrelated) PprintTrackWrite(substr);
        if (substr.Length > 0) UpdateAtLineStart(stream, substr[substr.Length - 1]);
        return str;
    }

    public static LispObject WriteLine(LispObject[] args)
        => GuardStreamIO(args.Length > 1 ? args[1] : Nil.Instance, args,
                         static a => WriteLineUnguarded(a));

    private static LispObject WriteLineUnguarded(LispObject[] args)
    {
        if (args.Length < 1)
            throw new LispErrorException(new LispProgramError("WRITE-LINE: wrong number of arguments"));
        var str = args[0];
        string s = str switch
        {
            LispString ls => ls.Value,
            LispVector vec when vec.IsCharVector || vec.ElementTypeName == "NIL" => vec.ToCharString(),
            _ => throw NotAString("WRITE-LINE", str)
        };
        var stream = args.Length > 1 ? args[1] : DynamicBindings.Get(Startup.Sym("*STANDARD-OUTPUT*"));
        CheckNotByteStream(stream, "WRITE-LINE");

        int start = 0, end = s.Length;
        int kwCount = args.Length - 2;
        if (kwCount > 0 && kwCount % 2 != 0)
            throw new LispErrorException(new LispProgramError("WRITE-LINE: odd number of keyword arguments"));
        bool allowOtherKeys = false;
        bool startSeen = false, endSeen = false;
        for (int i = 2; i < args.Length; i += 2)
        {
            if (i + 1 >= args.Length) break;
            var key = args[i] is Symbol ks ? ks.Name : args[i].ToString();
            if (key == "ALLOW-OTHER-KEYS")
            {
                allowOtherKeys = IsTruthy(args[i + 1]);
                break;
            }
        }
        for (int i = 2; i < args.Length; i += 2)
        {
            if (i + 1 >= args.Length) break;
            var key = args[i] is Symbol ks ? ks.Name : args[i].ToString();
            if (key == "START")
            {
                if (!startSeen)
                {
                    if (args[i + 1] is not Fixnum fx || fx.Value < 0)
                        throw new LispErrorException(new LispTypeError("WRITE-LINE: invalid :START value", args[i + 1]));
                    start = Runtime.ClampIndex(fx.Value);
                    startSeen = true;
                }
            }
            else if (key == "END")
            {
                if (!endSeen)
                {
                    if (args[i + 1] is not Nil)
                    {
                        if (args[i + 1] is not Fixnum fx2 || fx2.Value < 0)
                            throw new LispErrorException(new LispTypeError("WRITE-LINE: invalid :END value", args[i + 1]));
                        end = Runtime.ClampIndex(fx2.Value);
                    }
                    endSeen = true;
                }
            }
            else if (key != "ALLOW-OTHER-KEYS" && !allowOtherKeys)
                throw new LispErrorException(new LispProgramError($"WRITE-LINE: unknown keyword argument :{key}"));
        }

        CheckStringBounds("WRITE-LINE", s, start, end);
        if (!_pprintActive && (stream is LispFileStream || stream is LispOutputStream))
        {
            var plainWriter = GetTextWriter(stream);
            WriteTextRange(plainWriter, s, start, end);
            plainWriter.Write('\n');
            ((LispStream)stream).AtLineStart = true;
            return str;
        }
        var writer = ResolveOutputStreamDesignator(stream);
        if (writer is GrayStreamTextWriter grayWriter && (start != 0 || end != s.Length)
            && (!_pprintActive || PprintUnrelatedWriter(writer)))
        {
            grayWriter.WriteRange(s, start, end);
            writer.Write('\n');
            UpdateAtLineStart(stream, '\n');
            return str;
        }
        WriteLineText(writer, start == 0 && end == s.Length ? s : s.Substring(start, end - start));
        UpdateAtLineStart(stream, '\n');
        return str;
    }

    private static void ValidateDirectoryComponent(LispObject arg)
    {
        LispPathname? pn = arg as LispPathname;
        if (pn == null && arg is LispString ls)
            pn = LispPathname.FromString(ls.Value) as LispPathname;
        else if (pn == null && arg is LispVector vec && vec.IsCharVector)
            pn = LispPathname.FromString(vec.ToCharString()) as LispPathname;
        if (pn != null && pn.DirectoryComponent is Cons dirList)
        {
            // CLHS 19.2.2.4.3: :UP and :BACK may not directly follow :ABSOLUTE (the
            // root has no parent) or :WILD-INFERIORS (it is not one directory). Later
            // in the list they are ordinary: "/tmp/a/../" is (:ABSOLUTE "tmp" "a" :UP).
            string? previous = null;
            var cur = (LispObject)dirList;
            while (cur is Cons cc)
            {
                if (cc.Car is Symbol sym)
                {
                    if ((sym.Name == "UP" || sym.Name == "BACK")
                        && (previous == "ABSOLUTE" || previous == "WILD-INFERIORS"))
                    {
                        var err = new LispError("DIRECTORY: invalid directory component");
                        err.ConditionTypeName = "FILE-ERROR";
                        err.FileErrorPathnameRef = pn;
                        throw new LispErrorException(err);
                    }
                    previous = sym.Name;
                }
                else previous = null;
                cur = cc.Cdr;
            }
        }
    }

    /// <summary>
    /// The directories a :WILD-INFERIORS ("**") segment matches under DIR: DIR
    /// itself (zero levels) and every directory below it. Matching only one
    /// level, as a plain "*" segment does, made "build/**/*.html" miss
    /// build/index.html.
    /// </summary>
    private static IEnumerable<string> WildInferiorsOf(string dir)
    {
        yield return dir;
        string[] below;
        try { below = System.IO.Directory.GetDirectories(dir, "*", SearchOption.AllDirectories); }
        catch { yield break; }
        foreach (var d in below) yield return d;
    }

    /// <summary>Drop repeated paths (two "**" segments reach the same
    /// directory by more than one route), keeping the first occurrence.</summary>
    private static List<string> DistinctInOrder(List<string> paths)
    {
        var seen = new HashSet<string>();
        var result = new List<string>(paths.Count);
        foreach (var p in paths)
            if (seen.Add(p)) result.Add(p);
        return result;
    }

    private static bool IsWildComponent(LispObject? component)
        => component is Symbol sym && sym.Name == "WILD";

    private static bool WildMatch(string pattern, string value, bool ignoreCase)
    {
        // A quoted * ? [ is the character itself: tokenize so each pattern position knows.
        bool[] literal = new bool[pattern.Length];
        if (pattern.IndexOf('\\') >= 0 && !Compat.IsWindows())
        {
            var sb = new System.Text.StringBuilder();
            var lit = new List<bool>();
            for (int i = 0; i < pattern.Length; i++)
            {
                if (pattern[i] == '\\' && i + 1 < pattern.Length && LispPathname.IsQuotable(pattern[i + 1]))
                { i++; sb.Append(pattern[i]); lit.Add(true); }
                else { sb.Append(pattern[i]); lit.Add(false); }
            }
            pattern = sb.ToString();
            literal = lit.ToArray();
        }
        int p = 0, v = 0, star = -1, mark = 0;
        while (v < value.Length)
        {
            if (p < pattern.Length && ((pattern[p] == '?' && !literal[p])
                || (ignoreCase ? char.ToUpperInvariant(pattern[p]) == char.ToUpperInvariant(value[v])
                               : pattern[p] == value[v])))
            {
                p++;
                v++;
            }
            else if (p < pattern.Length && pattern[p] == '*' && !literal[p])
            {
                star = p++;
                mark = v;
            }
            else if (star >= 0)
            {
                p = star + 1;
                v = ++mark;
            }
            else
            {
                return false;
            }
        }
        while (p < pattern.Length && pattern[p] == '*' && !literal[p]) p++;
        return p == pattern.Length;
    }

    /// <summary>Match one pathname component against one filesystem component.</summary>
    private static bool ComponentMatch(LispObject? pattern, LispObject? value, bool ignoreCase)
    {
        if (pattern == null || pattern is Nil) return value == null || value is Nil;
        if (IsWildComponent(pattern)) return true;
        if (pattern is not LispString ps || value is not LispString vs) return false;
        if (LispPathname.HasWildChar(ps.Value))
            return WildMatch(ps.Value, vs.Value, ignoreCase);
        return string.Equals(ps.Value, vs.Value,
            ignoreCase ? StringComparison.OrdinalIgnoreCase : StringComparison.Ordinal);
    }

    /// <summary>True when a directory entry matches the name and type of a pathname.</summary>
    private static bool EntryMatchesPathname(string entry, LispPathname pattern)
    {
        var name = Path.GetFileName(entry);
        if (string.IsNullOrEmpty(name)) return false;
        var candidate = LispPathname.FromString(name);
        return ComponentMatch(pattern.NameComponent, candidate.NameComponent, Compat.IsWindows())
            && ComponentMatch(pattern.TypeComponent, candidate.TypeComponent, Compat.IsWindows());
    }

    /// <summary>
    /// Expand a directory path containing wildcards and find matching files.
    /// E.g. "/foo/*/bar" with pattern "*.txt" matches "/foo/x/bar/*.txt".
    /// </summary>
    private static string[] ExpandWildDirectory(string dirPath, LispPathname filePattern)
    {
        // Split directory path into segments
        var sep = Path.DirectorySeparatorChar;
        var altSep = Path.AltDirectorySeparatorChar;
        var segments = dirPath.Replace(altSep, sep).Split(sep);

        // Find first wild segment
        int firstWild = -1;
        for (int i = 0; i < segments.Length; i++)
        {
            if (LispPathname.HasWildChar(segments[i]))
            {
                firstWild = i;
                break;
            }
        }
        if (firstWild < 0)
            return System.IO.Directory.Exists(dirPath)
                ? System.IO.Directory.GetFileSystemEntries(dirPath).Where(f => EntryMatchesPathname(f, filePattern)).ToArray()
                : Array.Empty<string>();

        // Build the non-wild root
        var root = string.Join(sep.ToString(), segments, 0, firstWild);
        if (string.IsNullOrEmpty(root)) root = sep.ToString();

        if (!System.IO.Directory.Exists(root))
            return Array.Empty<string>();

        // Recursively expand wild segments
        var candidates = new List<string> { root };
        for (int i = firstWild; i < segments.Length; i++)
        {
            var nextCandidates = new List<string>();
            var seg = segments[i];
            foreach (var cand in candidates)
            {
                if (!System.IO.Directory.Exists(cand)) continue;
                try
                {
                    if (seg == "**")
                        nextCandidates.AddRange(WildInferiorsOf(cand));
                    else
                        foreach (var sub in System.IO.Directory.GetDirectories(cand, seg))
                            nextCandidates.Add(sub);
                }
                catch { }
            }
            candidates = DistinctInOrder(nextCandidates);
        }

        // Now find files matching filePattern in each resolved directory
        var result = new List<string>();
        foreach (var d in candidates)
        {
            try
            {
                result.AddRange(System.IO.Directory.GetFileSystemEntries(d)
                    .Where(f => EntryMatchesPathname(f, filePattern)));
            }
            catch { }
        }
        return result.ToArray();
    }

    /// <summary>
    /// Expands a directory path with wildcards (possibly multiple levels) and returns
    /// all matching directory paths. Used by DIRECTORY when searching for subdirectories.
    /// </summary>
    private static string[] ExpandWildDirectories(string dirPath)
    {
        var sep = Path.DirectorySeparatorChar;
        var altSep = Path.AltDirectorySeparatorChar;
        var segments = dirPath.Replace(altSep, sep).Split(sep);

        int firstWild = -1;
        for (int i = 0; i < segments.Length; i++)
        {
            if (LispPathname.HasWildChar(segments[i]))
            {
                firstWild = i;
                break;
            }
        }
        if (firstWild < 0)
            return System.IO.Directory.Exists(dirPath)
                ? new[] { dirPath }
                : Array.Empty<string>();

        var root = string.Join(sep.ToString(), segments, 0, firstWild);
        if (string.IsNullOrEmpty(root)) root = sep.ToString();
        if (!System.IO.Directory.Exists(root)) return Array.Empty<string>();

        var candidates = new List<string> { root };
        for (int i = firstWild; i < segments.Length; i++)
        {
            var nextCandidates = new List<string>();
            var seg = segments[i];
            foreach (var cand in candidates)
            {
                if (!System.IO.Directory.Exists(cand)) continue;
                try
                {
                    if (seg == "**")
                        nextCandidates.AddRange(WildInferiorsOf(cand));
                    else
                        foreach (var sub in System.IO.Directory.GetDirectories(cand, seg))
                            nextCandidates.Add(sub);
                }
                catch { }
            }
            candidates = DistinctInOrder(nextCandidates);
        }
        return candidates.ToArray();
    }

    public static LispObject ProbeFile(LispObject path)
    {
        if (path is LispStream && path is not LispFileStream)
            return Nil.Instance;

        // Convert string to pathname to check for logical/wild
        LispPathname? pn = null;
        if (StringValueOrNull(path) is string str && IsLogicalPathnameString(str))
            pn = LispLogicalPathname.FromLogicalString(str);
        else if (path is LispPathname pp)
            pn = pp;
        else if (StringValueOrNull(path) is string plainStr)
            pn = LispPathname.FromString(plainStr);   // a string with an unquoted * or ? is wild

        if (pn != null && HasWildComponent(pn))
        {
            var err = new LispError($"PROBE-FILE: wild pathname not allowed: {pn.ToNamestring()}");
            err.ConditionTypeName = "FILE-ERROR";
            err.FileErrorPathnameRef = pn;
            throw new LispErrorException(err);
        }

        string filePath = ResolvePhysicalPath(path);

        // Resolve relative path using *default-pathname-defaults*
        if (!Path.IsPathRooted(filePath))
        {
            var defaults = GetDefaultPathnameDefaults();
            if (!string.IsNullOrEmpty(defaults))
                filePath = Path.Combine(defaults, filePath);
        }

        // Both answers are the TRUENAME (CLHS 20.1.3): links along the path are
        // resolved, as TRUENAME does.
        if (File.Exists(filePath))
            return LispPathname.FromString(LispPathname.QuoteLiteral(Path.GetFullPath(Compat.ResolveSymlinks(filePath))));
        if (Directory.Exists(filePath))
        {
            // CLHS 21.4: probe-file answers the TRUENAME. A directory's truename
            // carries its last component in the directory part, so the namestring
            // ends in a separator -- TRUENAME already appends one, and returning
            // the caller's own spelling here left the two disagreeing about the
            // same file. Everything that asks "is this a directory?" by probing
            // and looking at the shape of the answer read a directory as a file:
            // uiop:directory-exists-p said no for "/path/to/dir" written without
            // the slash, and uiop:file-exists-p said yes.
            var full = Path.GetFullPath(Compat.ResolveSymlinks(filePath));
            if (!full.EndsWith('/')) full += "/";
            return LispPathname.FromString(LispPathname.QuoteLiteral(full));
        }
        return Nil.Instance;
    }

    public static LispObject Truename(LispObject path)
    {
        if (path is LispStream && path is not LispFileStream)
        {
            var err = new LispError("TRUENAME: stream has no associated file");
            err.ConditionTypeName = "FILE-ERROR";
            err.FileErrorPathnameRef = path;
            throw new LispErrorException(err);
        }

        // Convert string to pathname to check for logical/wild
        LispPathname? pn = null;
        if (StringValueOrNull(path) is string str && IsLogicalPathnameString(str))
            pn = LispLogicalPathname.FromLogicalString(str);
        else if (path is LispPathname pp)
            pn = pp;
        else if (StringValueOrNull(path) is string plainStr)
            pn = LispPathname.FromString(plainStr);   // a string with an unquoted * or ? is wild

        if (pn != null && HasWildComponent(pn))
        {
            var err = new LispError($"TRUENAME: wild pathname: {pn.ToNamestring()}");
            err.ConditionTypeName = "FILE-ERROR";
            err.FileErrorPathnameRef = pn;
            throw new LispErrorException(err);
        }

        string filePath = ResolvePhysicalPath(path);

        // Resolve relative path using *default-pathname-defaults*
        if (!Path.IsPathRooted(filePath))
        {
            var defaults = GetDefaultPathnameDefaults();
            if (!string.IsNullOrEmpty(defaults))
                filePath = Path.Combine(defaults, filePath);
        }

        if (File.Exists(filePath) || Directory.Exists(filePath))
        {
            // The truename names the file itself: a symbolic link anywhere along
            // the path (macOS /tmp -> /private/tmp) is replaced by its target,
            // as SBCL, CCL and realpath(3) do.
            var fullPath = Path.GetFullPath(Compat.ResolveSymlinks(filePath));
            // For directories, ensure trailing / so last component is in directory, not name
            if (Directory.Exists(fullPath) && !fullPath.EndsWith('/'))
                fullPath += "/";
            return LispPathname.FromString(LispPathname.QuoteLiteral(fullPath));
        }
        var fileErr = new LispError($"TRUENAME: file not found: {filePath}");
        fileErr.ConditionTypeName = "FILE-ERROR";
        fileErr.FileErrorPathnameRef = path is LispPathname ? path : (LispObject)LispPathname.FromString(filePath);
        throw new LispErrorException(fileErr);
    }

    private static string GetDefaultPathnameDefaults()
    {
        try
        {
            var sym = Startup.Sym("*DEFAULT-PATHNAME-DEFAULTS*");
            var val = DynamicBindings.Get(sym);
            if (val is LispPathname p)
            {
                var ns = p.ToNamestring();
                var dir = Path.GetDirectoryName(ns);
                return string.IsNullOrEmpty(dir) ? ns : dir;
            }
        }
        catch { }
        return "";
    }

    /// <summary>*default-pathname-defaults* as a LispPathname, or null if unset.</summary>
    private static LispPathname? GetDefaultPathnameDefaultsPathname()
    {
        try { return DynamicBindings.Get(Startup.Sym("*DEFAULT-PATHNAME-DEFAULTS*")) as LispPathname; }
        catch { return null; }
    }

    /// <summary>True when PN's directory is (:absolute ...): a rooted directory that
    /// needs no merge with *default-pathname-defaults*.</summary>
    private static bool PathnameDirectoryIsAbsolute(LispPathname pn)
        => pn.DirectoryComponent is Cons d && d.Car is Symbol s && s.Name == "ABSOLUTE";

    private static bool IsWildSymbol(LispObject? obj)
    {
        return obj is Symbol sym && (sym.Name == "WILD" || sym.Name == "WILD-INFERIORS");
    }

    private static bool HasWildComponent(LispPathname pn)
    {
        static bool WildPiece(LispObject? o) => IsWildSymbol(o) || (o is LispString ls && LispPathname.HasWildChar(ls.Value));
        if (WildPiece(pn.NameComponent) || WildPiece(pn.TypeComponent) || IsWildSymbol(pn.Version))
            return true;
        if (pn.DirectoryComponent is Cons dir)
        {
            for (var c = dir; c != null; c = c.Cdr as Cons)
            {
                if (WildPiece(c.Car)) return true;
            }
        }
        return false;
    }

    /// <summary>
    /// Resolve a pathname designator to a physical file path string.
    /// Translates logical pathnames to physical paths.
    /// </summary>
    public static string ResolvePhysicalPath(LispObject pathSpec)
        => LispPathname.UnquoteForFileSystem(ResolvePhysicalPathQuoted(pathSpec));

    private static string ResolvePhysicalPathQuoted(LispObject pathSpec)
    {
        // If it's a logical pathname, translate first
        if (pathSpec is LispLogicalPathname lp)
        {
            var translated = TranslateLogicalPathname(lp);
            return ((LispPathname)translated).ToNamestring();
        }
        // If it's a string that looks like a logical pathname, parse and translate
        string raw;
        if (pathSpec is LispString s) raw = s.Value;
        else if (pathSpec is LispPathname p)
        {
            // CLHS: file ops resolve against *default-pathname-defaults*. Merge at the
            // PATHNAME level (merge-pathnames): keeps P's device, merges its directory
            // with DPD's absolute directory. This is what resolves a :relative-directory
            // pathname, whose Windows namestring is the drive-relative "C:scratch"
            // (device set, but no separator, so NOT absolute), against DPD instead of
            // drive C:'s process-global current directory. Absolute dirs need no merge.
            if (PathnameDirectoryIsAbsolute(p)) return p.ToNamestring();
            var dpd = GetDefaultPathnameDefaultsPathname();
            return (dpd != null ? p.MergeWith(dpd) : p).ToNamestring();
        }
        else if (pathSpec is LispFileStream fs) return fs.FilePath;
        else if (pathSpec is LispVector v && v.IsCharVector) raw = v.ToCharString();
        else
            // CLHS: a pathname designator is a pathname, string, or file stream.
            // Falling through to ToString() turned (open nil ...) into a file
            // literally named "NIL": the classic unset-config-variable bug,
            // silently succeeding with a side effect instead of signalling.
            throw new LispErrorException(new LispTypeError(
                $"Not a pathname designator: {FormatObject(pathSpec, true)} (expected pathname, string, or file stream)",
                pathSpec));

        // Expand a leading ~ for STRING/char-vector specs (LispPathname args were
        // already expanded by FromString). Without this, LOAD/OPEN/PROBE-FILE on
        // "~/foo" treated ~ as a relative segment -> cwd/~/foo (#19).
        raw = LispPathname.ExpandHome(raw);

        if (IsLogicalPathnameString(raw))
        {
            var logPn = LispLogicalPathname.FromLogicalString(raw);
            var translated = TranslateLogicalPathname(logPn);
            return ((LispPathname)translated).ToNamestring();
        }
        // CL spec: file operations merge with *default-pathname-defaults*
        if (!string.IsNullOrEmpty(raw) && !Compat.IsPathFullyQualified(raw))
        {
            var defaults = GetDefaultPathnameDefaults();
            if (!string.IsNullOrEmpty(defaults))
            {
                // Strip a drive-relative prefix ("C:foo" -> "foo") so Combine actually
                // merges with DPD; the drive comes from DPD. Win32 would otherwise
                // resolve "C:foo" against drive C:'s process-global current directory,
                // diverging from *default-pathname-defaults* (ENSURE-DIRECTORIES-EXIST.8).
                var rel = raw;
                if (rel.Length >= 2 && rel[1] == ':' && char.IsLetter(rel[0]))
                    rel = rel.Substring(2);
                return Path.Combine(defaults, rel);
            }
        }
        return raw;
    }

    public static LispObject EnsureDirectoriesExist(LispObject[] args)
    {
        if (args.Length < 1) throw new LispErrorException(new LispProgramError("ENSURE-DIRECTORIES-EXIST: wrong number of arguments: 0 (expected at least 1)"));
        var pathSpec = args[0];
        string filePath = ResolvePhysicalPath(pathSpec);
        // Check for wild pathnames: signal file-error (the quoted spelling keeps a literal * apart)
        var pn = pathSpec is LispPathname ? (LispPathname)pathSpec : LispPathname.FromString(ResolvePhysicalPathQuoted(pathSpec));
        if (HasWildComponent(pn))
        {
            var err = new LispError($"ENSURE-DIRECTORIES-EXIST: wild pathname: {filePath}") { ConditionTypeName = "FILE-ERROR" };
            err.FileErrorPathnameRef = pn;
            throw new LispErrorException(err);
        }
        // CLHS: the primary value is the given pathspec, not a coerced pathname.
        var dir = Path.GetDirectoryName(filePath);
        if (!string.IsNullOrEmpty(dir) && !Directory.Exists(dir))
        {
            // A directory could not be made (a part of the path is a file, or the
            // permissions say no): a FILE-ERROR (CLHS), which a FILE-ERROR handler sees.
            try { Directory.CreateDirectory(dir); }
            catch (Exception ex) when (ex is IOException || ex is UnauthorizedAccessException
                                       || ex is NotSupportedException || ex is ArgumentException)
            {
                var err = new LispError($"ENSURE-DIRECTORIES-EXIST: could not create {dir}: {FsFailureReason(ex)}")
                    { ConditionTypeName = "FILE-ERROR" };
                err.FileErrorPathnameRef = pn;
                throw new LispErrorException(err);
            }
            return MultipleValues.Values2(pathSpec, T.Instance);
        }
        return MultipleValues.Values2(pathSpec, Nil.Instance);
    }

    /// <summary>(dotcl:delete-directory pathspec &amp;key recursive): delete the
    /// directory PATHSPEC names, which may be written in file form ("a/b") or
    /// directory form ("a/b/"). Without RECURSIVE the directory has to be empty.
    /// FILE-ERROR when there is no directory there (nothing, or a file), when it is
    /// not empty, or when it cannot be deleted. Returns the directory's pathname in
    /// directory form. The same contract as SBCL's SB-EXT:DELETE-DIRECTORY.</summary>
    public static LispObject DeleteDirectoryFn(LispObject[] args)
    {
        bool recursive = false;
        for (int i = 1; i + 1 < args.Length; i += 2)
            if (args[i] is Symbol k && k.Name == "RECURSIVE") { recursive = args[i + 1] is not Nil; break; }
        var path = args[0];
        string dirPath = ResolvePhysicalPath(path);
        if (!Path.IsPathRooted(dirPath))
        {
            var defaults = GetDefaultPathnameDefaults();
            if (!string.IsNullOrEmpty(defaults))
                dirPath = Path.Combine(defaults, dirPath);
        }
        if (dirPath.Length > 1)
            dirPath = dirPath.TrimEnd(Path.DirectorySeparatorChar, Path.AltDirectorySeparatorChar);

        LispErrorException Fail(string why)
        {
            var err = new LispError($"DELETE-DIRECTORY: could not delete directory {dirPath}: {why}");
            err.ConditionTypeName = "FILE-ERROR";
            err.FileErrorPathnameRef = path is LispPathname ? path : (LispObject)LispPathname.FromString(dirPath);
            return new LispErrorException(err);
        }

        if (!Directory.Exists(dirPath))
            throw Fail(File.Exists(dirPath) ? "not a directory" : "no such directory");
        try { Directory.Delete(dirPath, recursive); }
        catch (IOException e) { throw Fail(e.Message); }
        catch (UnauthorizedAccessException e) { throw Fail(e.Message); }
        return LispPathname.FromString(dirPath + Path.DirectorySeparatorChar);
    }

    /// <summary>Refuse to replace a file the file system will not let this process
    /// write. On Windows the read-only attribute is exactly that. On Unix the
    /// attribute is derived from the mode bits and this process's own ids and
    /// knows nothing of privilege (root may write a mode 0644 file another user
    /// owns), so the answer there is the system's: open the file for writing,
    /// without truncating it, and let the refusal be the error.</summary>
    private static void CheckNotReadOnly(string filePath)
    {
        if (Compat.IsWindows())
        {
            if ((File.GetAttributes(filePath) & FileAttributes.ReadOnly) != 0)
                throw new IOException($"file is read-only: {filePath}");
            return;
        }
        try
        {
            using var probe = new FileStream(filePath, FileMode.Open, FileAccess.Write,
                                             FileShare.ReadWrite | FileShare.Delete);
        }
        catch (UnauthorizedAccessException)
        {
            throw new IOException($"file is read-only: {filePath}");
        }
    }

    /// <summary>The name SBCL gives a file preserved by :IF-EXISTS :RENAME.</summary>
    private static string RenameBackupPath(string filePath) => filePath + ".bak";

    /// <summary>A hidden temporary name for the original of a superseded file.</summary>
    private static string SupersedeBackupPath(string filePath)
    {
        var full = Path.GetFullPath(filePath);
        var dir = Path.GetDirectoryName(full) ?? ".";
        var name = Path.GetFileName(full);
        return Path.Combine(dir, "." + name + ".dotcl-backup-"
                            + Guid.NewGuid().ToString("N").Substring(0, 8));
    }

    /// <summary>Delete PATH, falling back to MoveAside for a mapped Windows fasl.</summary>
    private static bool TryDeleteFile(string path)
    {
        try
        {
            if (File.Exists(path)) File.Delete(path);
            return true;
        }
        catch (Exception e) when (e is IOException or UnauthorizedAccessException)
        {
            if (!Compat.IsWindows() || !Compat.MayMoveAside(path)) return false;
            try { Compat.MoveAside(path); return true; } catch { return false; }
        }
    }

    /// <summary>Finish a normal close of an output file stream.</summary>
    private static void CommitFileStream(LispFileStream fs)
    {
        if (fs.BackupPath is string backup && !fs.KeepBackup)
            TryDeleteFile(backup);
    }

    /// <summary>Undo an abortive close: delete a created file, restore a superseded one.</summary>
    private static void AbortFileStream(LispFileStream fs)
    {
        if (fs.BackupPath is string backup && fs.AbortDeletePath is string original)
        {
            if (!TryDeleteFile(original)) return;
            try { Compat.MoveFile(backup, original, overwrite: true); }
            catch (Exception e) when (e is IOException or UnauthorizedAccessException) { }
        }
        else if (fs.AbortDeletePath is string created)
        {
            TryDeleteFile(created);
        }
        else if (fs.AbortTruncateLength >= 0)
        {
            // An append stream on an existing file: the side effects of its output are
            // undone by cutting the file back to the length it had when it was opened.
            try
            {
                string? path = fs.FilePath;
                if (path != null)
                    using (var f = new FileStream(path, FileMode.Open, FileAccess.Write, FileShare.ReadWrite))
                        f.SetLength(fs.AbortTruncateLength);
            }
            catch (Exception e) when (e is IOException or UnauthorizedAccessException) { }
        }
    }

    /// <summary>Buffer of the FileStream under an OPEN output stream: 64 KB, so a stream written a
    /// line at a time reaches the file in blocks, not one write per 4 KB.</summary>
    private const int FileBufferSize = 65536;

    /// <summary>A new file at FILEPATH for :IF-EXISTS :SUPERSEDE and the like. A
    /// fasl may be mapped by a loaded assembly, so it is never truncated in place:
    /// on Windows that is refused and the old file is moved aside; elsewhere it
    /// would corrupt the mapped code, so the old file is unlinked first.</summary>
    static FileStream CreateForOutput(string filePath, FileAccess access = FileAccess.Write)
    {
        if (!Compat.IsWindows() && File.Exists(filePath) && Compat.MayMoveAside(filePath))
            File.Delete(filePath);
        try { return new FileStream(filePath, FileMode.Create, access, FileShare.ReadWrite, FileBufferSize); }
        catch (Exception e) when (Compat.IsWindows()
                                  && (e is IOException || e is UnauthorizedAccessException)
                                  && Compat.MayMoveAside(filePath))
        {
            Compat.MoveAside(filePath);
            return new FileStream(filePath, FileMode.CreateNew, access, FileShare.ReadWrite, FileBufferSize);
        }
    }

    public static LispObject DeleteFile(LispObject path)
    {
        string filePath = ResolvePhysicalPath(path);

        // Resolve relative path using *default-pathname-defaults*
        if (!Path.IsPathRooted(filePath))
        {
            var defaults = GetDefaultPathnameDefaults();
            if (!string.IsNullOrEmpty(defaults))
                filePath = Path.Combine(defaults, filePath);
        }

        if (File.Exists(filePath))
        {
            try { File.Delete(filePath); }
            catch (Exception e) when (Compat.IsWindows()
                                      && (e is IOException || e is UnauthorizedAccessException)
                                      && Compat.MayMoveAside(filePath))
            {
                // A fasl this process loaded by path: Windows refuses to delete
                // the file while it is mapped, but lets it be renamed, which frees
                // the name the way a delete would.
                Compat.MoveAside(filePath);
            }
            catch (Exception e) when (e is IOException || e is UnauthorizedAccessException)
            {
                var ferr = new LispError($"DELETE-FILE: could not delete {filePath}: {e.Message}");
                ferr.ConditionTypeName = "FILE-ERROR";
                ferr.FileErrorPathnameRef = path is LispPathname ? path : (LispObject)LispPathname.FromString(filePath);
                throw new LispErrorException(ferr);
            }
            return T.Instance;
        }
        // A directory pathname (no name/type) designates a directory. CLHS leaves
        // delete-file on a directory implementation-defined; delete it here
        // (non-recursive: Directory.Delete throws if it is non-empty, which
        // surfaces as the file-error below). Lets the ANSI suite delete a scratch
        // subdirectory via delete-file (ENSURE-DIRECTORIES-EXIST.8). Only the
        // directory form does: a file-form pathname ("x.tmp") that happens to
        // name a directory is not a file, so it signals, as SBCL does. tmpdir
        // makes its directory where UIOP's temporary file was, and UIOP then
        // deletes "the file" by its file-form name.
        bool directoryForm = filePath.EndsWith("/", System.StringComparison.Ordinal) || filePath.EndsWith("\\", System.StringComparison.Ordinal);
        if (directoryForm && Directory.Exists(filePath))
        {
            try
            {
                Directory.Delete(filePath, false);
                return T.Instance;
            }
            catch (IOException) { /* non-empty or in use -> fall through to file-error */ }
        }
        // CLHS says: If delete-file fails, an error of type file-error is signaled
        var why = Directory.Exists(filePath) ? (directoryForm ? "directory not empty or in use" : "is a directory")
                : !File.Exists(filePath) ? "no such file or directory" : null;
        var err = new LispError(why == null ? $"DELETE-FILE: could not delete {filePath}"
                                            : $"DELETE-FILE: could not delete {filePath}: {why}");
        err.ConditionTypeName = "FILE-ERROR";
        err.FileErrorPathnameRef = path is LispPathname ? path : (LispObject)LispPathname.FromString(filePath);
        throw new LispErrorException(err);
    }

    /// <summary>
    /// Internal helper: recursively delete a directory.  Returns T if deleted, NIL otherwise.
    /// </summary>
    public static LispObject DeleteDirectory(LispObject path)
    {
        string dirPath = ResolvePhysicalPath(path);

        // Resolve relative path
        if (!Path.IsPathRooted(dirPath))
        {
            var defaults = GetDefaultPathnameDefaults();
            if (!string.IsNullOrEmpty(defaults))
                dirPath = Path.Combine(defaults, dirPath);
        }

        try
        {
            if (Directory.Exists(dirPath))
            {
                Directory.Delete(dirPath, true);
                return T.Instance;
            }
            return Nil.Instance;
        }
        catch
        {
            return Nil.Instance;
        }
    }

    public static LispObject FileAuthor(LispObject path)
    {
        // CLHS: returns NIL or a string. Returning NIL is conforming.
        string filePath;
        if (path is LispFileStream fs)
            filePath = fs.FilePath;
        else if (path is LispStream)
            return Nil.Instance;
        else if (path is LispString s)
            filePath = s.Value;
        else if (path is LispPathname p)
        {
            if (HasWildComponent(p))
            {
                var err = new LispError($"FILE-AUTHOR: wild pathname not allowed: {p.ToNamestring()}");
                err.ConditionTypeName = "FILE-ERROR";
                err.FileErrorPathnameRef = path;
                throw new LispErrorException(err);
            }
            filePath = p.ToNamestring();
        }
        else if (path is LispVector v && v.IsCharVector)
            filePath = v.ToCharString();
        else
            filePath = path.ToString();

        // Resolve relative path using *default-pathname-defaults*
        if (!Path.IsPathRooted(filePath))
        {
            var defaults = GetDefaultPathnameDefaults();
            if (!string.IsNullOrEmpty(defaults))
                filePath = Path.Combine(defaults, filePath);
        }

        if (!File.Exists(filePath) && !Directory.Exists(filePath))
        {
            var err = new LispError($"FILE-AUTHOR: file not found: {filePath}");
            err.ConditionTypeName = "FILE-ERROR";
            err.FileErrorPathnameRef = path is LispPathname ? path : (LispObject)LispPathname.FromString(filePath);
            throw new LispErrorException(err);
        }
        return Nil.Instance;
    }

    /// <summary>The truename of a file that exists (symbolic links resolved, as RENAME-FILE's
    /// second and third values are), else its absolute path.</summary>
    private static LispObject TruenameOrFullPath(string file)
    {
        try { return Truename(LispPathname.FromString(Path.GetFullPath(file))); }
        catch (LispErrorException) { return LispPathname.FromString(Path.GetFullPath(file)); }
    }

    public static LispObject RenameFile(LispObject filespec, LispObject newName)
    {
        string oldFile = ResolvePhysicalPath(filespec);
        if (oldFile.Contains('\0'))
        {
            // A NUL ends a host path, so such a file cannot exist.
            var nulErr = new LispError($"RENAME-FILE: no such file or directory: {FormatObject(Pathname(filespec), true)}")
                { ConditionTypeName = "FILE-ERROR" };
            nulErr.FileErrorPathnameRef = Pathname(filespec);
            throw new LispErrorException(nulErr);
        }

        // Resolve relative old path
        if (!Path.IsPathRooted(oldFile))
        {
            var defaults = GetDefaultPathnameDefaults();
            if (!string.IsNullOrEmpty(defaults))
                oldFile = Path.Combine(defaults, oldFile);
        }

        // Get old truename before renaming
        var oldTruename = TruenameOrFullPath(oldFile);

        // Build defaulted-new-name preserving logical pathname type
        // CLHS: defaulted-new-name = (merge-pathnames new-name filespec)
        var newPn = (LispPathname)Pathname(newName);
        var oldPn = (LispPathname)Pathname(filespec);
        var defaultedNewName = newPn.MergeWith(oldPn);
        // The new name is a file, not a pattern: a wild component is a FILE-ERROR (it used
        // to make a file literally named "*.lisp").
        if (HasWildComponent(defaultedNewName)
            || defaultedNewName.ToNamestring().IndexOfAny(new[] { '*', '?' }) >= 0)
        {
            var wildErr = new LispError($"RENAME-FILE: the new name is a wild pathname: {defaultedNewName.ToNamestring()}")
                { ConditionTypeName = "FILE-ERROR" };
            wildErr.FileErrorPathnameRef = defaultedNewName;
            throw new LispErrorException(wildErr);
        }

        // Translate to physical for actual file operation
        string targetFile = ResolvePhysicalPath(defaultedNewName);

        // Resolve relative target path
        if (!Path.IsPathRooted(targetFile))
        {
            var defaults = GetDefaultPathnameDefaults();
            if (!string.IsNullOrEmpty(defaults))
                targetFile = Path.Combine(defaults, targetFile);
        }

        // Overwrite an existing target: CL rename-file replaces it (POSIX rename
        // semantics, as SBCL/CCL do), and asdf's atomic-write idiom (write temp ->
        // rename onto the final path) depends on this: without overwrite the
        // second build of any system throws "file already exists" from load-asd.
        try
        {
            if (Directory.Exists(oldFile))
            {
                var from = oldFile.TrimEnd(Path.DirectorySeparatorChar, Path.AltDirectorySeparatorChar);
                var to = targetFile.TrimEnd(Path.DirectorySeparatorChar, Path.AltDirectorySeparatorChar);
                Directory.Move(from, to);
            }
            else
            {
                Compat.MoveFile(oldFile, targetFile, overwrite: true);
            }
        }
        catch (Exception e) when (e is IOException or UnauthorizedAccessException or ArgumentException or NotSupportedException)
        {
            var err = new LispError($"RENAME-FILE: {FsFailureReason(e)}");
            err.ConditionTypeName = "FILE-ERROR";
            // The offending file is the missing source, otherwise the target.
            bool sourceMissing = !File.Exists(oldFile) && !Directory.Exists(oldFile);
            err.FileErrorPathnameRef = sourceMissing
                ? (filespec is LispPathname ? filespec : (LispObject)LispPathname.FromString(oldFile))
                : (LispObject)LispPathname.FromString(targetFile);
            throw new LispErrorException(err);
        }
#if NET9_0_OR_GREATER
        NoteFileRenamed(oldFile, targetFile);
#endif

        // Return 3 values: defaulted-new-name, old-truename, new-truename
        var newTruename = TruenameOrFullPath(targetFile);
        return MultipleValues.Values(defaultedNewName, oldTruename, newTruename);
    }

    public static LispObject FileWriteDate(LispObject path)
    {
        string filePath = ResolvePhysicalPath(path);

        // Resolve relative path using *default-pathname-defaults*
        if (!Path.IsPathRooted(filePath))
        {
            var defaults = GetDefaultPathnameDefaults();
            if (!string.IsNullOrEmpty(defaults))
                filePath = Path.Combine(defaults, filePath);
        }
        // Check for wild pathnames: signal file-error
        if (path is LispPathname wp && HasWildComponent(wp))
        {
            var err = new LispError($"FILE-WRITE-DATE: wild pathname not allowed: {wp.ToNamestring()}");
            err.ConditionTypeName = "FILE-ERROR";
            err.FileErrorPathnameRef = path;
            throw new LispErrorException(err);
        }
        DateTime dt;
        if (File.Exists(filePath))
            dt = File.GetLastWriteTimeUtc(filePath);
        else if (Directory.Exists(filePath))
            dt = Directory.GetLastWriteTimeUtc(filePath);
        else
        {
            var err = new LispError($"FILE-WRITE-DATE: file not found: {filePath}");
            err.ConditionTypeName = "FILE-ERROR";
            err.FileErrorPathnameRef = path is LispPathname ? path : (LispObject)LispPathname.FromString(filePath);
            throw new LispErrorException(err);
        }
        // Return as Universal Time (seconds since 1900-01-01)
        var epoch = new DateTime(1900, 1, 1, 0, 0, 0, DateTimeKind.Utc);
        long seconds = (long)(dt - epoch).TotalSeconds;
        return Fixnum.Make(seconds);
    }

    /// <summary>A filesystem entry as DIRECTORY should report it: a subdirectory
    /// becomes a directory pathname (trailing separator, NAME and TYPE both NIL),
    /// not a file pathname that happens to name a directory.
    ///
    /// Callers rely on telling the two apart: uiop:directory-files enumerates
    /// with a wild pattern and then drops the results for which
    /// UIOP:DIRECTORY-PATHNAME-P holds. Reporting a subdirectory as #P".../assets"
    /// rather than #P".../assets/" defeats that filter, and the caller goes on to
    /// read it as a file.</summary>
    private static LispObject EntryPathname(string entry, bool resolveSymlinks = false)
    {
        string full = Path.GetFullPath(entry);
        if (resolveSymlinks)
            full = Path.GetFullPath(Compat.ResolveSymlinks(full));
        if (Directory.Exists(full) && full.Length > 0
            && full[full.Length - 1] != Path.DirectorySeparatorChar
            && full[full.Length - 1] != Path.AltDirectorySeparatorChar)
            full += Path.DirectorySeparatorChar;
        // The file's own spelling: a * ? or [ in it is a literal character, quoted
        // so that the pathname is not wild and its namestring reads back as itself.
        return LispPathname.FromString(LispPathname.QuoteLiteral(full));
    }

    /// <summary>Kept only so FASLs compiled before the two DIRECTORY
    /// implementations were merged keep loading: a FASL is real IL and names the
    /// method it called, so deleting this one breaks every previously compiled
    /// caller of DIRECTORY: including the contrib quicklisp and asdf FASLs that
    /// ship with the release. It forwards; there is no second implementation.</summary>
    public static LispObject LispDirectory(LispObject[] args) => DirectoryFunc(args);

    // The order of DIRECTORY's result is not specified, but the file system's
    // enumeration order differs between OSes and file systems (APFS, NTFS, ext4)
    // and libraries come to depend on the order SBCL and CCL give, which is
    // sorted by namestring. local-time, for one, builds its zone index by
    // pushing files in DIRECTORY order and picks the first match. Sort the same
    // way (by character code, like STRING<) so the order is stable everywhere.
    static LispObject SortedDirectoryEntries(List<LispObject> entries)
    {
        var keyed = entries.Select(e => (Key: e is LispPathname pn ? pn.ToNamestring() : e.ToString() ?? "", Entry: e)).ToList();
        keyed.Sort((a, b) => string.CompareOrdinal(a.Key, b.Key));
        // Two entries that are links to the same file have one truename, and
        // DIRECTORY lists each file once.
        keyed = keyed.Where((k, i) => i == 0 || k.Key != keyed[i - 1].Key).ToList();
        return Runtime.List(keyed.Select(k => k.Entry).ToArray());
    }

    private static readonly string[] DirectoryKeys = { "RESOLVE-SYMLINKS" };

    public static LispObject DirectoryFunc(LispObject[] args)
    {
        if (args.Length == 0)
            throw new LispErrorException(new LispProgramError("DIRECTORY: wrong number of arguments"));

        // Compiled calls to DIRECTORY come straight here, past the function object.
        CheckNoUnknownKeys("DIRECTORY", args, 1, DirectoryKeys);
        ValidateDirectoryComponent(args[0]);
        // DIRECTORY answers truenames (CLHS), so a symbolic link along an
        // entry's name is replaced by its target, as SBCL does by default.
        // :RESOLVE-SYMLINKS NIL (SBCL's extension) lists the entries by the
        // names they were found under instead. Other keyword arguments are
        // accepted and ignored.
        bool resolve = true;
        for (int i = 1; i + 1 < args.Length; i += 2)
            if (args[i] is Symbol k && k.Name == "RESOLVE-SYMLINKS" && k.HomePackage == Startup.KeywordPkg)
            {
                resolve = args[i + 1] is not Nil;
                break;
            }
        // Get pathname from first arg: translate logical pathnames
        // The pattern keeps its quoting (\* is a literal *) while it is matched.
        string namestring = ResolvePhysicalPathQuoted(args[0]);
        if (string.IsNullOrEmpty(namestring))
        {
            // An empty pathspec names *default-pathname-defaults* itself.
            var dpdDir = GetDefaultPathnameDefaults();
            namestring = string.IsNullOrEmpty(dpdDir) ? "." : dpdDir;
        }
        // A NUL ends a host path, so nothing can match.
        if (namestring.Contains('\0')) return Nil.Instance;
        var patternPn = args[0] as LispPathname ?? LispPathname.FromString(namestring);

        // Detect directory-only search: pathname has no name/type component.
        // e.g. (directory "path/*/") has name=NIL, type=NIL: return directories, not files.
        bool wantsDirs = false;
        if (args[0] is LispPathname pnCheck)
            wantsDirs = (pnCheck.NameComponent is Nil || pnCheck.NameComponent == null)
                     && (pnCheck.TypeComponent is Nil || pnCheck.TypeComponent == null);
        else
            wantsDirs = namestring.EndsWith("/", System.StringComparison.Ordinal) || namestring.EndsWith("\\", System.StringComparison.Ordinal);

        // Check if pattern contains wildcards
        bool hasWild = LispPathname.HasWildChar(namestring);

        if (!hasWild)
        {
            // Non-wild: check if file/directory exists
            string fullPath = Path.GetFullPath(LispPathname.UnquoteForFileSystem(namestring));
            if (File.Exists(fullPath) || Directory.Exists(fullPath))
                return new Cons(EntryPathname(fullPath, resolve), Nil.Instance);
            return Nil.Instance;
        }

        // Wild: enumerate matching files or directories
        try
        {
            var entries = new List<LispObject>();

            // When pathspec has no name/type component (directory search like "path/*/"),
            // enumerate matching directories rather than files.
            if (wantsDirs)
            {
                // Strip trailing slashes to get the directory wildcard path.
                // e.g. "C:/foo/*/" -> "C:/foo/*"
                string dirWildPath = namestring.TrimEnd('/', '\\');
                string searchDir = Path.GetDirectoryName(dirWildPath) ?? ".";
                string dirWild = Path.GetFileName(dirWildPath);
                if (string.IsNullOrEmpty(dirWild)) dirWild = "*";
                if (string.IsNullOrEmpty(searchDir)) searchDir = ".";

                // A wildcard may sit in the directory part rather than the last
                // segment, "dists/*/", so expand the whole path, not just the
                // final component.
                if (LispPathname.HasWildChar(searchDir))
                {
                    foreach (var dir in ExpandWildDirectories(dirWildPath))
                        entries.Add(EntryPathname(dir, resolve));
                    return SortedDirectoryEntries(entries);
                }

                if (!Directory.Exists(searchDir)) return Nil.Instance;
                // "sub/**/" is sub itself and every directory below it.
                if (dirWild == "**")
                {
                    foreach (var dir in WildInferiorsOf(searchDir))
                        entries.Add(EntryPathname(dir, resolve));
                    return SortedDirectoryEntries(entries);
                }
                foreach (var dir in Directory.EnumerateDirectories(searchDir, dirWild))
                {
                    // Return as directory-designating pathname (trailing separator)
                    entries.Add(EntryPathname(dir, resolve));
                }
                return SortedDirectoryEntries(entries);
            }

            string dirPath = Path.GetDirectoryName(namestring) ?? ".";
            if (string.IsNullOrEmpty(dirPath)) dirPath = ".";

            // The wildcard is not always in the last segment: quicklisp finds its
            // dists with "dists/*/distinfo.txt". Expanding the directory part is
            // what the second DIRECTORY implementation did and this one did not,
            // which is why compiled callers and #'DIRECTORY callers each worked
            // for their own cases and neither noticed the other's gap.
            if (LispPathname.HasWildChar(dirPath))
            {
                foreach (var file in ExpandWildDirectory(dirPath, patternPn))
                    entries.Add(EntryPathname(file, resolve));
                return SortedDirectoryEntries(entries);
            }

            // Check for ** (recursive) pattern
            if (namestring.Contains("**"))
            {
                foreach (var file in Directory.EnumerateFileSystemEntries(
                    dirPath, "*", SearchOption.AllDirectories)
                    .Where(f => EntryMatchesPathname(f, patternPn)))
                {
                    entries.Add(EntryPathname(file, resolve));
                }
            }
            else
            {
                foreach (var file in Directory.EnumerateFileSystemEntries(dirPath, "*")
                    .Where(f => EntryMatchesPathname(f, patternPn)))
                {
                    entries.Add(EntryPathname(file, resolve));
                }
            }

            return SortedDirectoryEntries(entries);
        }
        catch
        {
            return Nil.Instance;
        }
    }

    public static LispObject MakeStringOutputStream()
        => MakeStringOutputStreamWithElementType(null);

    public static LispObject MakeStringOutputStreamWithElementType(string? elementTypeName)
    {
        StringWriter sw = elementTypeName is "BASE-CHAR" or "STANDARD-CHAR"
            ? new BaseCharCheckingStringWriter()
            : new StringWriter();
        return new LispStringOutputStream(sw, elementTypeName);
    }

    public static LispObject MakeStringOutputStreamToString(LispObject str)
    {
        if (str is LispVector vec && vec.IsCharVector && vec.HasFillPointer)
            return new LispFillPointerStringOutputStream(vec);
        throw new LispErrorException(new LispTypeError(
            "WITH-OUTPUT-TO-STRING: string argument must be a string with a fill-pointer", str));
    }

    public static LispObject GetOutputStreamString(LispObject stream)
    {
        if (stream is LispStringOutputStream sso)
        {
            var str = sso.GetStringAndReset();
            // When element-type is NIL, return a LispVector with element-type NIL
            if (sso.ElementTypeName == "NIL")
                return new LispVector(str.Length, Nil.Instance, "NIL");
            if (sso.ElementTypeName is "BASE-CHAR" or "STANDARD-CHAR")
            {
                var items = new LispObject[str.Length];
                for (int i = 0; i < str.Length; i++) items[i] = LispChar.Make(str[i]);
                return new LispVector(items, sso.ElementTypeName);
            }
            return new LispString(str);
        }
        throw new LispErrorException(new LispTypeError("GET-OUTPUT-STREAM-STRING: not a string output stream", stream, Startup.Sym("STREAM")));
    }

    public static LispObject MakeStringInputStream(LispObject[] args)
    {
        if (args.Length < 1)
            throw new LispErrorException(new LispProgramError("MAKE-STRING-INPUT-STREAM: wrong number of arguments"));
        if (args.Length > 3) throw new LispErrorException(new LispProgramError($"MAKE-STRING-INPUT-STREAM: wrong number of arguments: {args.Length} (expected 1-3)"));
        string val;
        if (args[0] is LispString s)
            val = s.Value;
        else if (args[0] is LispVector v && v.IsCharVector)
        {
            var sb = new System.Text.StringBuilder(v.Length);
            for (int i = 0; i < v.Length; i++)
            {
                var e = v.GetElement(i);
                if (e is LispChar lc) sb.Append(lc.Value);
            }
            val = sb.ToString();
        }
        else
            throw new LispErrorException(new LispTypeError("MAKE-STRING-INPUT-STREAM: not a string", args[0]));
        // CLHS: START is a non-negative integer, END an integer or NIL, START <= END <= length.
        int start = 0, end = val.Length;
        // The (INTEGER 0 length) type is built where it is reported, not for every stream made.
        LispObject IndexType() => List(Startup.Sym("INTEGER"), Fixnum.Make(0), Fixnum.Make(val.Length));
        if (args.Length > 1)
        {
            if (args[1] is not Fixnum startFx || startFx.Value < 0 || startFx.Value > val.Length)
                throw new LispErrorException(new LispTypeError(
                    "MAKE-STRING-INPUT-STREAM: :START is not a valid index", args[1], IndexType()));
            start = Runtime.ClampIndex(startFx.Value);
        }
        if (args.Length > 2 && args[2] is not Nil)
        {
            if (args[2] is not Fixnum endFx || endFx.Value < start || endFx.Value > val.Length)
                throw new LispErrorException(new LispTypeError(
                    "MAKE-STRING-INPUT-STREAM: :END is not a valid index", args[2], IndexType()));
            end = Runtime.ClampIndex(endFx.Value);
        }
        // The whole string: the string itself (a .NET string is immutable), not a copy.
        var sliced = (start == 0 && end == val.Length) ? val : val.Substring(start, end - start);
        return new LispStringInputStream(new StringPositionReader(sliced), start, val, end);
    }


    internal static void RegisterIOBuiltins()
    {
        // --- File operations ---
        Emitter.CilAssembler.RegisterFunction("DIRECTORY",
            new LispFunction(args => Runtime.DirectoryFunc(args), "DIRECTORY", -1));
        Emitter.CilAssembler.RegisterFunction("FILE-AUTHOR",
            new LispFunction(args => { Runtime.CheckArityMin("FILE-AUTHOR", args, 1); Runtime.CheckArityMax("FILE-AUTHOR", args, 1); return Runtime.FileAuthor(args[0]); }));
        Emitter.CilAssembler.RegisterFunction("DELETE-FILE",
            new LispFunction(args => { Runtime.CheckArityMin("DELETE-FILE", args, 1); Runtime.CheckArityMax("DELETE-FILE", args, 1); return Runtime.DeleteFile(args[0]); }));
        Emitter.CilAssembler.RegisterFunction("DOTCL-DELETE-DIRECTORY",
            new LispFunction(args => Runtime.DeleteDirectory(args[0])));
        Emitter.CilAssembler.RegisterFunction("RENAME-FILE",
            new LispFunction(args => Runtime.RenameFile(args[0], args[1])).WithArgCount(2, 2));
        Emitter.CilAssembler.RegisterFunction("ENSURE-DIRECTORIES-EXIST",
            new LispFunction(args => Runtime.EnsureDirectoriesExist(args), "ENSURE-DIRECTORIES-EXIST", -1)
                .WithKeyArgs(1, 1, false, "VERBOSE"));

        // --- READ-SEQUENCE, WRITE-SEQUENCE ---
        Emitter.CilAssembler.RegisterFunction("READ-SEQUENCE",
            new LispFunction(args => {
                var stream = args.Length > 1 ? args[1] : (LispObject)Nil.Instance;
                return Runtime.GuardStreamIO(stream, args, static a => Runtime.ReadSequence(a));
            }));
        var writeSeqFn = new LispFunction(args => {
            var stream = args.Length > 1 ? args[1] : (LispObject)Nil.Instance;
            return Runtime.GuardStreamIO(stream, args, static a => Runtime.WriteSequence(a));
        }, "WRITE-SEQUENCE");
        // Two-argument direct entry: the common call shape, without the argument
        // array the variadic entry needs.
        writeSeqFn.SetDirectDelegate((Func<LispObject, LispObject, LispObject>)((seq, stream) =>
            Runtime.GuardStreamIO(stream, seq, stream,
                                  static (sq, st) => Runtime.WriteSequence2(sq, st))));
        // One and two keyword pairs (:start / :end): no argument array, no keyword scan.
        writeSeqFn.SetDirectDelegate((Func<LispObject, LispObject, LispObject, LispObject, LispObject>)((seq, stream, k1, v1) =>
            Runtime.GuardStreamIO(stream, seq, stream, k1, v1,
                                  static (sq, st, a, b) => Runtime.WriteSequence4(sq, st, a, b))));
        writeSeqFn.SetDirectDelegate((Func<LispObject, LispObject, LispObject, LispObject, LispObject, LispObject, LispObject>)((seq, stream, k1, v1, k2, v2) =>
            Runtime.GuardStreamIO(stream, seq, stream, k1, v1, k2, v2,
                                  static (sq, st, a, b, c, d) => Runtime.WriteSequence6(sq, st, a, b, c, d))));
        Emitter.CilAssembler.RegisterFunction("WRITE-SEQUENCE", writeSeqFn);

        // --- READ-FROM-STRING ---
        Emitter.CilAssembler.RegisterFunction("READ-FROM-STRING", new LispFunction(Runtime.ReadFromString, "READ-FROM-STRING", -1));

        // --- READ-DELIMITED-LIST ---
        Emitter.CilAssembler.RegisterFunction("READ-DELIMITED-LIST", new LispFunction(args => {
            if (args.Length < 1)
                throw new LispErrorException(new LispProgramError("READ-DELIMITED-LIST: requires at least 1 argument"));
            if (args.Length > 3)
                throw new LispErrorException(new LispProgramError($"READ-DELIMITED-LIST: too many arguments: {args.Length} (expected at most 3)"));
            if (args[0] is not LispChar lc)
                throw new LispErrorException(new LispTypeError("READ-DELIMITED-LIST: not a character", args[0]));
            char delimChar = lc.Value;
            // Optional stream arg (default *STANDARD-INPUT*), with stream designator resolution
            LispObject streamObj;
            if (args.Length >= 2)
            {
                if (args[1] is T)
                    streamObj = DynamicBindings.Get(Startup.Sym("*TERMINAL-IO*"));
                else if (args[1] is Nil)
                    streamObj = DynamicBindings.Get(Startup.Sym("*STANDARD-INPUT*"));
                else
                    streamObj = args[1];
            }
            else
            {
                streamObj = DynamicBindings.Get(Startup.Sym("*STANDARD-INPUT*"));
            }
            // recursive-p true keeps the enclosing #n= scope; false starts a new outermost one.
            //
            // The stream's live reader is used when it has one, as READ does. A
            // reader macro that calls READ-DELIMITED-LIST runs inside a read on
            // that reader, and the macro functions a copied readtable holds (what
            // GET-MACRO-CHARACTER returns for a built-in one, as named-readtables
            // copies them) read through it too. A separate Reader here read the
            // elements on one object and the nested macros on the other: the
            // look-ahead each kept was invisible to the other, so the closing
            // delimiter could be taken by the wrong one and what followed it was
            // read outside the enclosing #+ / #-, *READ-SUPPRESS* lost.
            Reader lispReader;
            if (streamObj is LispStream cachedStream && cachedStream.CachedReader != null)
            {
                lispReader = cachedStream.CachedReader;
            }
            else
            {
                System.IO.TextReader reader = Runtime.GetReaderTextReader(streamObj);
                lispReader = new Reader(reader) { LispStreamRef = streamObj };
                if (streamObj is LispStream shareStream)
                {
                    shareStream.CachedReader = lispReader;
                    lispReader.AdoptStreamShareTables(shareStream);
                }
            }
            if (streamObj is LispStream unreadStream && unreadStream.UnreadCharValue != -1)
            {
                lispReader.UnreadChar(unreadStream.UnreadCharValue);
                unreadStream.UnreadCharValue = -1;
            }
            using var shareScope = args.Length >= 3 && args[2] is not Nil
                ? null : lispReader.PushShareScope();
            var items = new System.Collections.Generic.List<LispObject>();
            // The elements are read recursively, so a #n= in one of them is still
            // in scope for a #n# in the next. Without this each element is a fresh
            // top-level read, which clears the label tables between elements.
            lispReader.EnterRecursiveRead();
            try {
            while (true) {
                lispReader.SkipWhitespace();
                int ch = lispReader.Peek();
                // CLHS: reaching end of file before the delimiter is an error of
                // type END-OF-FILE, not a bare simple-error.
                if (ch == -1)
                {
                    var eof = new LispError(
                        $"READ-DELIMITED-LIST: end of file before the closing {delimChar}");
                    eof.ConditionTypeName = "END-OF-FILE";
                    eof.StreamErrorStreamRef = streamObj;
                    throw new LispErrorException(eof);
                }
                if (ch == delimChar) {
                    lispReader.ReadChar();
                    break;
                }
                // A skipped form reads no object; the delimiter may follow directly.
                if (lispReader.TryReadStep(out var obj))
                    items.Add(obj);
            }
            } finally { lispReader.ExitRecursiveRead(); }
            // Under *READ-SUPPRESS* the elements were read and thrown away: the result is NIL.
            // A reader macro that returned no values left that state behind; the list is one value.
            if (DynamicBindings.Get(Startup.Sym("*READ-SUPPRESS*")) is not Nil) return MultipleValues.Alone(Nil.Instance);
            // Build list from items
            LispObject result = Nil.Instance;
            for (int i = items.Count - 1; i >= 0; i--)
                result = new Cons(items[i], result);
            return MultipleValues.Alone(result);
        }, "READ-DELIMITED-LIST", -1));

        // --- Stream predicates/accessors ---
        Startup.RegisterUnary("OPEN-STREAM-P", Runtime.OpenStreamP);
        Startup.RegisterUnary("STREAMP", obj => {
            if (obj is LispStream) return T.Instance;
            if (obj is LispInstance gi && Runtime.IsGrayStream(gi))
                return T.Instance;
            return Nil.Instance;
        });
        Startup.RegisterUnary("INPUT-STREAM-P", obj => {
            if (obj is LispStream s) return s.IsInput ? T.Instance : Nil.Instance;
            if (obj is LispInstance gi && (Runtime.IsGrayInputStream(gi) || Runtime.IsGrayBinaryInputStream(gi))) return T.Instance;
            if (obj is LispInstance) return Nil.Instance; // CLOS stream but not input
            throw new LispErrorException(new LispTypeError("INPUT-STREAM-P: not a stream", obj, Startup.Sym("STREAM")));
        });
        Startup.RegisterUnary("OUTPUT-STREAM-P", obj => {
            if (obj is LispStream s) return s.IsOutput ? T.Instance : Nil.Instance;
            if (obj is LispInstance gi && (Runtime.IsGrayOutputStream(gi) || Runtime.IsGrayBinaryOutputStream(gi))) return T.Instance;
            if (obj is LispInstance) return Nil.Instance; // CLOS stream but not output
            throw new LispErrorException(new LispTypeError("OUTPUT-STREAM-P: not a stream", obj, Startup.Sym("STREAM")));
        });
        Startup.RegisterUnary("INTERACTIVE-STREAM-P", obj => {
            if (obj is LispInstance) return Nil.Instance; // CLOS/gray stream: not interactive (cf. OUTPUT-STREAM-P)
            if (obj is not LispStream) throw new LispErrorException(new LispTypeError("INTERACTIVE-STREAM-P: not a stream", obj, Startup.Sym("STREAM")));
            if (obj is LispSynonymStream syn) obj = DynamicBindings.Get(syn.Symbol);
            // The console is interactive only while it is a terminal: redirected to a
            // file or a pipe it is not (SBCL: isatty), and libraries branch on it.
            if (obj is LispInputStream li && li.Reader == Console.In)
                return Console.IsInputRedirected ? Nil.Instance : T.Instance;
            if (obj is LispOutputStream lo)
            {
                var w = lo.Writer is ColumnTrackingWriter ctw ? ctw.Inner : lo.Writer;
                if (w == Console.Out) return Console.IsOutputRedirected ? Nil.Instance : T.Instance;
                if (w == Console.Error) return Console.IsErrorRedirected ? Nil.Instance : T.Instance;
            }
            if (obj is LispBidirectionalStream bi && bi.Reader == Console.In)
                return Console.IsInputRedirected || Console.IsOutputRedirected ? Nil.Instance : T.Instance;
            return Nil.Instance;
        });
        Startup.RegisterUnary("STREAM-ELEMENT-TYPE", obj => {
            // A two-way stream of Gray streams reports its components' type, as
            // SBCL does: the type when both sides agree, else (AND in out).
            if (obj is LispTwoWayStream tws && tws.ElementType == null
                && (tws.InputStream is LispInstance || tws.OutputStream is LispInstance))
            {
                var setFn = Startup.Sym("STREAM-ELEMENT-TYPE").Function!;
                var inType = Runtime.Funcall(setFn, tws.InputStream);
                var outType = Runtime.Funcall(setFn, tws.OutputStream);
                return Runtime.IsTruthy(Runtime.Equal(inType, outType))
                    ? inType
                    : Runtime.List(Startup.Sym("AND"), inType, outType);
            }
            // CLHS: a broadcast stream's element type is that of its last component
            // stream, and T when it has none.
            if (obj is LispBroadcastStream bcs && bcs.ElementType == null)
                return bcs.Streams.Length == 0
                    ? T.Instance
                    : Runtime.Funcall(Startup.Sym("STREAM-ELEMENT-TYPE").Function!, bcs.Streams[^1]);
            if (obj is LispStream ls) return ls.ElementType ?? Startup.Sym("CHARACTER");
            // Gray streams: no stream-element-type generic, so report the protocol
            // default: CHARACTER for character streams, (unsigned-byte 8) for binary.
            if (obj is LispInstance gc && (Runtime.GrayKinds(gc.Class) & (Runtime.GrayChar | Runtime.GrayCharIn | Runtime.GrayCharOut)) != 0)
                return Startup.Sym("CHARACTER");
            if (obj is LispInstance gb && (Runtime.IsGrayBinaryInputStream(gb) || Runtime.IsGrayBinaryOutputStream(gb)))
                return Runtime.List(Startup.Sym("UNSIGNED-BYTE"), Fixnum.Make(8));
            throw new LispErrorException(new LispTypeError("STREAM-ELEMENT-TYPE: not a stream", obj, Startup.Sym("STREAM")));
        });
        Startup.RegisterUnary("STREAM-EXTERNAL-FORMAT", obj => {
            // Synonym and broadcast streams answer for their target / last component.
            while (true)
            {
                if (obj is LispSynonymStream syn)
                {
                    obj = DynamicBindings.Get(syn.Symbol);
                    continue;
                }
                if (obj is LispBroadcastStream bcs)
                {
                    if (bcs.Streams.Length == 0) return Startup.Keyword("DEFAULT");
                    obj = bcs.Streams[^1];
                    continue;
                }
                break;
            }
            // Accept Gray streams (streamp=T); they carry no format, so :default.
            if (obj is not LispStream && !(obj is LispInstance ei && Runtime.IsGrayStream(ei)))
                throw new LispErrorException(new LispTypeError("STREAM-EXTERNAL-FORMAT: not a stream", obj, Startup.Sym("STREAM")));
            // Report what the stream was opened with; :default when unspecified.
            if (obj is LispStream fsx && fsx.ExternalFormat is LispObject ef) return ef;
            return Startup.Keyword("DEFAULT");
        });
        Startup.RegisterUnary("BROADCAST-STREAM-STREAMS", obj => {
            if (obj is not LispBroadcastStream bs) throw new LispErrorException(new LispTypeError("BROADCAST-STREAM-STREAMS: not a broadcast stream", obj, Startup.Sym("BROADCAST-STREAM")));
            LispObject result = Nil.Instance;
            for (int i = bs.Streams.Length - 1; i >= 0; i--)
                result = new Cons(bs.Streams[i], result);
            return result;
        });
        Startup.RegisterUnary("CONCATENATED-STREAM-STREAMS", obj => {
            if (obj is not LispConcatenatedStream cs) throw new LispErrorException(new LispTypeError("CONCATENATED-STREAM-STREAMS: not a concatenated stream", obj, Startup.Sym("CONCATENATED-STREAM")));
            LispObject result = Nil.Instance;
            for (int i = cs.Streams.Length - 1; i >= cs.CurrentIndex; i--)
                result = new Cons(cs.Streams[i], result);
            return result;
        });
        Startup.RegisterUnary("ECHO-STREAM-INPUT-STREAM", obj => {
            if (obj is not LispEchoStream es) throw new LispErrorException(new LispTypeError("ECHO-STREAM-INPUT-STREAM: not an echo stream", obj, Startup.Sym("ECHO-STREAM")));
            return es.InputStream;
        });
        Startup.RegisterUnary("ECHO-STREAM-OUTPUT-STREAM", obj => {
            if (obj is not LispEchoStream es) throw new LispErrorException(new LispTypeError("ECHO-STREAM-OUTPUT-STREAM: not an echo stream", obj, Startup.Sym("ECHO-STREAM")));
            return es.OutputStream;
        });
        Startup.RegisterUnary("TWO-WAY-STREAM-INPUT-STREAM", obj => {
            if (obj is not LispTwoWayStream ts) throw new LispErrorException(new LispTypeError("TWO-WAY-STREAM-INPUT-STREAM: not a two-way stream", obj, Startup.Sym("TWO-WAY-STREAM")));
            return ts.InputStream;
        });
        Startup.RegisterUnary("TWO-WAY-STREAM-OUTPUT-STREAM", obj => {
            if (obj is not LispTwoWayStream ts) throw new LispErrorException(new LispTypeError("TWO-WAY-STREAM-OUTPUT-STREAM: not a two-way stream", obj, Startup.Sym("TWO-WAY-STREAM")));
            return ts.OutputStream;
        });
        Startup.RegisterUnary("SYNONYM-STREAM-SYMBOL", obj => {
            if (obj is not LispSynonymStream ss) throw new LispErrorException(new LispTypeError("SYNONYM-STREAM-SYMBOL: not a synonym stream", obj, Startup.Sym("SYNONYM-STREAM")));
            return ss.Symbol;
        });
        Startup.RegisterUnary("STREAM-ERROR-STREAM", obj => {
            {
                var v = Runtime.ConditionSlot(obj, "STREAM");
                if (v is not Nil) return v;
            }
            if (obj is LispInstanceCondition lic && lic.StreamErrorStreamRef != null)
                return lic.StreamErrorStreamRef;
            if (obj is LispCondition lc && lc.StreamErrorStreamRef != null)
                return lc.StreamErrorStreamRef;
            return Nil.Instance;
        });

        // --- FILE-STRING-LENGTH ---
        Emitter.CilAssembler.RegisterFunction("FILE-STRING-LENGTH", new LispFunction(args => {
            Runtime.CheckArityExact("FILE-STRING-LENGTH", args, 2);
            var stream = args[0];
            // Synonym stream: the query is about the stream in the symbol's value.
            if (stream is LispSynonymStream syn)
            {
                args[0] = DynamicBindings.Get(syn.Symbol);
                return Runtime.Funcall(Startup.Sym("FILE-STRING-LENGTH").Function!, args);
            }
            // Broadcast stream: delegate to last component, or return 1 if empty
            if (stream is LispBroadcastStream bs)
            {
                if (bs.Streams.Length == 0) return new Fixnum(1);
                args[0] = bs.Streams[^1];
                return Runtime.Funcall(Startup.Sym("FILE-STRING-LENGTH").Function!, args);
            }
            if (stream is not (LispFileStream or LispStringOutputStream or LispFillPointerStringOutputStream
                    or LispStringInputStream or LispOutputStream or LispBidirectionalStream))
                throw new LispErrorException(new LispTypeError("FILE-STRING-LENGTH: not a file stream", stream, Startup.Sym("FILE-STREAM")));
            string str = args[1] switch {
                LispChar lch => lch.Value.ToString(),
                LispString ls => ls.Value,
                LispVector vec when vec.IsCharVector => vec.ToCharString(),
                _ => throw new LispErrorException(new LispTypeError("FILE-STRING-LENGTH: not a string or character", args[1]))
            };
            // A string stream has no encoding to count in: NIL, as SBCL answers.
            if (stream is LispStringOutputStream or LispFillPointerStringOutputStream or LispStringInputStream)
                return Nil.Instance;
            // A console stream counts as UTF-8.
            if (stream is not LispFileStream fsl)
                return new Fixnum(System.Text.Encoding.UTF8.GetByteCount(str));
            // Count in the stream's own encoding and line end.
            var (enc, nl) = fsl.OutputWriter is ColumnStreamWriter cw ? (cw.Encoding, cw.Newline)
                : fsl.InputReader is ByteTrackingReader br ? (br.CurrentEncoding, br.Newline)
                : (System.Text.Encoding.UTF8, NewlineStyle.Lf);
            if (nl != NewlineStyle.Lf) str = str.Replace("\n", nl == NewlineStyle.Crlf ? "\r\n" : "\r");
            return new Fixnum(enc.GetByteCount(str));
        }));

        // --- LISTEN, CLEAR-INPUT ---
        // CLHS gives both &OPTIONAL INPUT-STREAM, defaulting to *STANDARD-INPUT*.
        // RegisterUnary made the argument mandatory, which never showed on the
        // compiled path because the compiler supplies the default at the call site,
        // so (listen) reached the function with zero arguments only under EVAL
        // (ansi-test LISTEN.3/.4, CLEAR-INPUT.2).
        Emitter.CilAssembler.RegisterFunction("LISTEN",
            new LispFunction(args => {
                Runtime.CheckArityMax("LISTEN", args, 1);
                var s = args.Length > 0 ? args[0]
                    : DynamicBindings.Get(Startup.Sym("*STANDARD-INPUT*"));
                return Runtime.Listen(s);
            }, "LISTEN", -1));
        Emitter.CilAssembler.RegisterFunction("CLEAR-INPUT",
            new LispFunction(args => {
                Runtime.CheckArityMax("CLEAR-INPUT", args, 1);
                var s = args.Length > 0 ? args[0]
                    : DynamicBindings.Get(Startup.Sym("*STANDARD-INPUT*"));
                return Runtime.ClearInput(s);
            }, "CLEAR-INPUT", -1));

        // --- WRITE-BYTE, WRITE-STRING, WRITE-LINE, WRITE-CHAR ---
        Startup.RegisterBinary("WRITE-BYTE",
            (b, s) => Runtime.WriteByte(b, s));
        Emitter.CilAssembler.RegisterFunction("WRITE-STRING",
            new LispFunction(args => {
                var stream = args.Length > 1 ? args[1] : (LispObject)Nil.Instance;
                return Runtime.WriteString(args);
            }));
        Emitter.CilAssembler.RegisterFunction("WRITE-LINE",
            new LispFunction(args => {
                var stream = args.Length > 1 ? args[1] : (LispObject)Nil.Instance;
                return Runtime.WriteLine(args);
            }));
        Emitter.CilAssembler.RegisterFunction("WRITE-CHAR",
            new LispFunction(args => {
                Runtime.CheckArityMin("WRITE-CHAR", args, 1);
                Runtime.CheckArityMax("WRITE-CHAR", args, 2);
                var ch = args[0];
                var stream = args.Length > 1 ? args[1] : DynamicBindings.Get(Startup.Sym("*STANDARD-OUTPUT*"));
                return Runtime.WriteChar(ch, stream);
            }));

        // --- MAKE-STRING-INPUT-STREAM, MAKE-STRING-OUTPUT-STREAM, MAKE-STRING-OUTPUT-STREAM-TO-STRING ---
        Emitter.CilAssembler.RegisterFunction("MAKE-STRING-INPUT-STREAM",
            new LispFunction(args => Runtime.MakeStringInputStream(args)));
        Emitter.CilAssembler.RegisterFunction("MAKE-STRING-OUTPUT-STREAM",
            new LispFunction(args => {
                // Validate keyword args: only :element-type is allowed
                if (args.Length > 0 && args.Length % 2 != 0)
                    throw new LispErrorException(new LispProgramError($"MAKE-STRING-OUTPUT-STREAM: odd number of keyword arguments"));
                bool allowOtherKeys = false;
                for (int i = 0; i < args.Length; i += 2)
                {
                    var key = args[i] is Symbol ks ? ks.Name : "";
                    if (key == "ALLOW-OTHER-KEYS")
                    {
                        allowOtherKeys = Runtime.IsTruthy(args[i + 1]);
                        break;
                    }
                }
                if (!allowOtherKeys)
                {
                    for (int i = 0; i < args.Length; i += 2)
                    {
                        var key = args[i] is Symbol ks ? ks.Name : "";
                        if (key != "ELEMENT-TYPE" && key != "ALLOW-OTHER-KEYS")
                            throw new LispErrorException(new LispProgramError($"MAKE-STRING-OUTPUT-STREAM: unknown keyword argument {FormatTop(args[i], true)}"));
                    }
                }
                // Extract :element-type if provided
                string? elemType = null;
                bool elemTypeSeen = false;
                for (int i = 0; i < args.Length; i += 2)
                {
                    var key = args[i] is Symbol ks2 ? ks2.Name : "";
                    if (!elemTypeSeen && key == "ELEMENT-TYPE")
                    {
                        elemTypeSeen = true;
                        var val = args[i + 1];
                        if (val is Nil) elemType = "NIL";
                        // BASE-CHAR and STANDARD-CHAR strings are arrays of their own
                        // (MAKE-ARRAY keeps them); ARRAY-ELEMENT-TYPE of the string
                        // handed back must agree with UPGRADED-ARRAY-ELEMENT-TYPE.
                        else
                        {
                            var et = Runtime.ParseElementTypeName(val);
                            if (et is "BASE-CHAR" or "STANDARD-CHAR") elemType = et;
                        }
                    }
                }
                return Runtime.MakeStringOutputStreamWithElementType(elemType);
            }));
        Startup.RegisterUnary("MAKE-STRING-OUTPUT-STREAM-TO-STRING", Runtime.MakeStringOutputStreamToString);

        // --- READ-BYTE ---
        Emitter.CilAssembler.RegisterFunction("READ-BYTE",
            new LispFunction(args => {
                var stream = args.Length > 0 ? args[0] : (LispObject)Nil.Instance;
                return Runtime.GuardStreamIO(stream, args, static a => Runtime.ReadByte(a));
            }));

        // --- READ-CHAR-NO-HANG, READ-CHAR, PEEK-CHAR, UNREAD-CHAR ---
        Emitter.CilAssembler.RegisterFunction("READ-CHAR-NO-HANG",
            new LispFunction(args => {
                if (args.Length > 4) throw new LispErrorException(new LispProgramError($"READ-CHAR-NO-HANG: wrong number of arguments: {args.Length} (expected 0-4)"));
                var stream = args.Length > 0 ? args[0] : DynamicBindings.Get(Startup.Sym("*STANDARD-INPUT*"));
                var eofErrorP = args.Length > 1 ? args[1] : T.Instance;
                var eofValue = args.Length > 2 ? args[2] : Nil.Instance;
                return Runtime.ReadCharNoHang(stream, eofErrorP, eofValue);
            }));
        Emitter.CilAssembler.RegisterFunction("READ-CHAR",
            new LispFunction(args => {
                if (args.Length > 4) throw new LispErrorException(new LispProgramError($"READ-CHAR: wrong number of arguments: {args.Length} (expected 0-4)"));
                var stream = args.Length > 0 ? args[0] : DynamicBindings.Get(Startup.Sym("*STANDARD-INPUT*"));
                var eofErrorP = args.Length > 1 ? args[1] : T.Instance;
                var eofValue = args.Length > 2 ? args[2] : Nil.Instance;
                // recursive-p (args[3]) does NOT override eof-error-p (CLHS)
                return Runtime.ReadChar(stream, eofErrorP, eofValue);
            }));
        Emitter.CilAssembler.RegisterFunction("PEEK-CHAR",
            new LispFunction(args => {
                if (args.Length > 5) throw new LispErrorException(new LispProgramError($"PEEK-CHAR: wrong number of arguments: {args.Length} (expected 0-5)"));
                var peekType = args.Length > 0 ? args[0] : Nil.Instance;
                var stream = args.Length > 1 ? args[1] : DynamicBindings.Get(Startup.Sym("*STANDARD-INPUT*"));
                var eofErrorP = args.Length > 2 ? args[2] : T.Instance;
                var eofValue = args.Length > 3 ? args[3] : Nil.Instance;
                // recursive-p (args[4]) does NOT override eof-error-p (CLHS)
                return Runtime.PeekChar(peekType, stream, eofErrorP, eofValue);
            }));
        Emitter.CilAssembler.RegisterFunction("UNREAD-CHAR",
            new LispFunction(args => {
                Runtime.CheckArityMin("UNREAD-CHAR", args, 1);
                Runtime.CheckArityMax("UNREAD-CHAR", args, 2);
                var ch = args[0];
                var stream = args.Length > 1 ? args[1] : DynamicBindings.Get(Startup.Sym("*STANDARD-INPUT*"));
                return Runtime.UnreadChar(ch, stream);
            }));

        // --- FILE-POSITION, FILE-LENGTH ---
        Emitter.CilAssembler.RegisterFunction("FILE-POSITION", new LispFunction(Runtime.FilePosition));
        Startup.RegisterUnary("FILE-LENGTH", Runtime.FileLength);

        // --- READ-PRESERVING-WHITESPACE ---
        Emitter.CilAssembler.RegisterFunction("READ-PRESERVING-WHITESPACE",
            new LispFunction(args => {
                if (args.Length > 4)
                    throw new LispErrorException(new LispProgramError($"READ-PRESERVING-WHITESPACE: too many arguments: {args.Length} (expected at most 4)"));
                var stream = args.Length > 0 ? args[0] : DynamicBindings.Get(Startup.Sym("*STANDARD-INPUT*"));
                var eofErrorP = args.Length > 1 ? args[1] : T.Instance;
                var eofValue = args.Length > 2 ? args[2] : Nil.Instance;
                var recursiveP = args.Length > 3 ? args[3] : Nil.Instance;
                if (recursiveP is not Nil) eofErrorP = T.Instance;
                return Runtime.ReadPreservingWhitespaceRecursive(stream, eofErrorP, eofValue, recursiveP is not Nil);
            }));

        // --- OPEN, CLOSE, PROBE-FILE, TRUENAME, FILE-WRITE-DATE, GET-OUTPUT-STREAM-STRING ---
        Emitter.CilAssembler.RegisterFunction("OPEN",
            new LispFunction(args => {
                var options = new LispObject[args.Length - 1];
                Array.Copy(args, 1, options, 0, options.Length);
                return Runtime.OpenFile(args[0], options);
            }, "OPEN", -1).WithArgCount(1, -1));
        Emitter.CilAssembler.RegisterFunction("CLOSE", new LispFunction(args => {
            bool abort = false;
            for (int i = 1; i < args.Length; i += 2)
                if (args[i] is Symbol k && k.Name == "ABORT") { abort = args[i + 1] is not Nil; break; }
            return Runtime.CloseStreamWithAbort(args[0], abort);
        }, "CLOSE", -1).WithKeyArgs(1, 1, false, "ABORT"));
        Startup.RegisterUnary("PROBE-FILE", Runtime.ProbeFile);
        Startup.RegisterUnary("TRUENAME", Runtime.Truename);
        Startup.RegisterUnary("FILE-WRITE-DATE", Runtime.FileWriteDate);
        Startup.RegisterUnary("GET-OUTPUT-STREAM-STRING", Runtime.GetOutputStreamString);

        // --- READ, READ-LINE ---
        Emitter.CilAssembler.RegisterFunction("READ",
            new LispFunction(args => {
                if (args.Length > 4)
                    throw new LispErrorException(new LispProgramError($"READ: too many arguments: {args.Length} (expected at most 4)"));
                var stream = args.Length > 0 ? args[0] : DynamicBindings.Get(Startup.Sym("*STANDARD-INPUT*"));
                var eofErrorP = args.Length > 1 ? args[1] : T.Instance;
                var eofValue = args.Length > 2 ? args[2] : Nil.Instance;
                var recursiveP = args.Length > 3 ? args[3] : Nil.Instance;
                if (recursiveP is not Nil) eofErrorP = T.Instance;
                var readValue = Runtime.ReadFromStreamRecursive(stream, eofErrorP, eofValue, recursiveP is not Nil);
                // READ returns exactly one value. Inside, "no value" is how a reader
                // macro that consumed only whitespace or a comment reports itself, and
                // a Lisp-level macro function (what GET-MACRO-CHARACTER hands back, so
                // every readtable merged from the standard one) says that by publishing
                // ZERO values. That is an internal protocol; letting it out made a READ
                // whose input merely started with a comment return no values at all.
                MultipleValues.Reset();
                return readValue;
            }, "READ", -1));
        Emitter.CilAssembler.RegisterFunction("READ-LINE",
            new LispFunction(args => {
                Runtime.CheckArityMax("READ-LINE", args, 4);
                var stream = args.Length > 0 ? args[0] : DynamicBindings.Get(Startup.Sym("*STANDARD-INPUT*"));
                var eofErrorP = args.Length > 1 ? args[1] : T.Instance;
                var eofValue = args.Length > 2 ? args[2] : Nil.Instance;
                return Runtime.ReadLineMv(stream, eofErrorP, eofValue);
            }, "READ-LINE", -1));

        // --- Stream factory functions for composite stream types ---
        Emitter.CilAssembler.RegisterFunction("MAKE-BROADCAST-STREAM",
            new LispFunction(args => {
                for (int i = 0; i < args.Length; i++)
                {
                    if (!Runtime.IsOutputStreamArg(args[i]))
                    {
                        // Expected type: (AND STREAM (SATISFIES OUTPUT-STREAM-P)) when arg is a stream but not output
                        var expectedType = args[i] is LispStream
                            ? (LispObject)Runtime.List(Startup.Sym("AND"), Startup.Sym("STREAM"), Runtime.List(Startup.Sym("SATISFIES"), Startup.Sym("OUTPUT-STREAM-P")))
                            : Startup.Sym("STREAM");
                        throw new LispErrorException(new LispTypeError("MAKE-BROADCAST-STREAM: argument is not an output stream", args[i], expectedType));
                    }
                }
                var streams = (LispObject[])args.Clone();
                return new LispBroadcastStream(streams);
            }, "MAKE-BROADCAST-STREAM", -1));
        Emitter.CilAssembler.RegisterFunction("MAKE-CONCATENATED-STREAM",
            new LispFunction(args => {
                for (int i = 0; i < args.Length; i++)
                {
                    if (!Runtime.IsInputStreamArg(args[i]))
                        throw new LispErrorException(new LispTypeError("MAKE-CONCATENATED-STREAM: argument is not an input stream", args[i], Startup.Sym("STREAM")));
                }
                var streams = (LispObject[])args.Clone();
                return new LispConcatenatedStream(streams);
            }, "MAKE-CONCATENATED-STREAM", -1));
        Emitter.CilAssembler.RegisterFunction("MAKE-ECHO-STREAM",
            new LispFunction(args => {
                if (args.Length != 2) throw new LispErrorException(new LispProgramError($"MAKE-ECHO-STREAM: requires exactly 2 arguments, got {args.Length}"));
                if (!Runtime.IsInputStreamArg(args[0]))
                    throw new LispErrorException(new LispTypeError("MAKE-ECHO-STREAM: first argument is not an input stream", args[0], Startup.Sym("STREAM")));
                if (!Runtime.IsOutputStreamArg(args[1]))
                    throw new LispErrorException(new LispTypeError("MAKE-ECHO-STREAM: second argument is not an output stream", args[1], Startup.Sym("STREAM")));
                return new LispEchoStream(args[0], args[1]);
            }, "MAKE-ECHO-STREAM", 2));
        Emitter.CilAssembler.RegisterFunction("MAKE-SYNONYM-STREAM",
            new LispFunction(args => {
                if (args.Length != 1) throw new LispErrorException(new LispProgramError($"MAKE-SYNONYM-STREAM: requires exactly 1 argument, got {args.Length}"));
                if (args[0] is not Symbol sym) throw new LispErrorException(new LispTypeError("MAKE-SYNONYM-STREAM: not a symbol", args[0], Startup.Sym("SYMBOL")));
                return new LispSynonymStream(sym);
            }, "MAKE-SYNONYM-STREAM", 1));
        Emitter.CilAssembler.RegisterFunction("MAKE-TWO-WAY-STREAM",
            new LispFunction(args => {
                if (args.Length != 2) throw new LispErrorException(new LispProgramError($"MAKE-TWO-WAY-STREAM: requires exactly 2 arguments, got {args.Length}"));
                if (!Runtime.IsInputStreamArg(args[0]))
                {
                    var expectedType = Runtime.IsStreamArg(args[0])
                        ? (LispObject)Runtime.List(Startup.Sym("AND"), Startup.Sym("STREAM"), Runtime.List(Startup.Sym("SATISFIES"), Startup.Sym("INPUT-STREAM-P")))
                        : Startup.Sym("STREAM");
                    throw new LispErrorException(new LispTypeError("MAKE-TWO-WAY-STREAM: first argument is not an input stream", args[0], expectedType));
                }
                if (!Runtime.IsOutputStreamArg(args[1]))
                {
                    var expectedType = Runtime.IsStreamArg(args[1])
                        ? (LispObject)Runtime.List(Startup.Sym("AND"), Startup.Sym("STREAM"), Runtime.List(Startup.Sym("SATISFIES"), Startup.Sym("OUTPUT-STREAM-P")))
                        : Startup.Sym("STREAM");
                    throw new LispErrorException(new LispTypeError("MAKE-TWO-WAY-STREAM: second argument is not an output stream", args[1], expectedType));
                }
                return new LispTwoWayStream(args[0], args[1]);
            }, "MAKE-TWO-WAY-STREAM", 2));

        // --- finish-output, force-output, clear-output ---
        foreach (var fname in new[] { "FINISH-OUTPUT", "FORCE-OUTPUT", "CLEAR-OUTPUT" })
        {
            var fn = fname; // capture for closure
            Emitter.CilAssembler.RegisterFunction(fn,
                new LispFunction(args => {
                    if (args.Length > 1)
                        throw new LispErrorException(new LispProgramError($"{fn}: wrong number of arguments: {args.Length} (expected 0 or 1)"));
                    return FlushOutputTo(fn, args.Length > 0 ? args[0] : Nil.Instance);
                }));
        }
    }

    /// <summary>FINISH-OUTPUT / FORCE-OUTPUT / CLEAR-OUTPUT on STREAMARG (NIL = *STANDARD-OUTPUT*).</summary>
    internal static LispObject FlushOutputTo(string fn, LispObject streamArg)
    {
        // Gray output stream: trampoline to the corresponding generic
        // (stream-force-output / stream-finish-output / stream-clear-output)
        // so streamp=T instances are accepted. Binary gray streams count
        // too: flexi-streams' classes are binary output streams, and
        // testing only the character predicate rejected the very objects
        // write-char and streamp had already accepted.
        //
        // With no argument the stream is *STANDARD-OUTPUT*, which is as
        // likely to be a gray stream (a REPL or editor server binds it to
        // one) and gets the same trampoline.
        var target = streamArg is not Nil
            ? streamArg
            : DynamicBindings.Get(Startup.Sym("*STANDARD-OUTPUT*"));
        // Also the output side of a two-way, echo or synonym stream:
        // CLEAR-OUTPUT there has to reach STREAM-CLEAR-OUTPUT, not
        // become a flush.
        if (target is not T && GrayComponent(target, false) is LispInstance gi)
        {
            var gfn = GrayStreamLookup.GrayOrCl("STREAM-" + fn);
            CallForPrimary(gfn, gi);
            return Nil.Instance;
        }
        if (streamArg is not (LispStream or Nil or T))
            throw new LispErrorException(new LispTypeError($"{fn}: not a stream designator", streamArg, Startup.Sym("STREAM")));
        RequireOpen(ResolveOutputWrappers(target), fn);
        return Runtime.GuardStreamIO(target, target,
                                     static st => { FlushStream(st); return Nil.Instance; });
    }

    public static LispObject FinishOutput0() => FlushOutputTo("FINISH-OUTPUT", Nil.Instance);
    public static LispObject FinishOutput1(LispObject stream) => FlushOutputTo("FINISH-OUTPUT", stream);
    public static LispObject ForceOutput0() => FlushOutputTo("FORCE-OUTPUT", Nil.Instance);
    public static LispObject ForceOutput1(LispObject stream) => FlushOutputTo("FORCE-OUTPUT", stream);

    internal static void FlushStream(LispObject stream)
    {
        if (stream is LispBinaryStream bin)
        {
            bin.BaseStream.Flush();
            return;
        }
        if (stream is LispSynonymStream syn)
        {
            FlushStream(DynamicBindings.Get(syn.Symbol));
        }
        else if (stream is LispTwoWayStream tw)
        {
            FlushStream(tw.OutputStream);
        }
        else if (stream is LispEchoStream echo)
        {
            FlushStream(echo.OutputStream);
        }
        else if (stream is LispBroadcastStream bc)
        {
            foreach (var s in bc.Streams) FlushStream(s);
        }
        else if (stream is LispOutputStream outs)
        {
            outs.Writer.Flush();
        }
        else if (stream is LispFileStream fs && fs.OutputWriter != null)
        {
            fs.OutputWriter.Flush();
        }
        else if (stream is LispBidirectionalStream bidi)
        {
            bidi.Writer.Flush();
        }
        else if (stream is LispInstance gi
                 && IsGrayStream(gi))
        {
            // Reached through a synonym, two-way, echo or broadcast stream whose
            // output side is a gray stream: an explicit FORCE-OUTPUT has to reach
            // it. (The TextWriter bridge's Flush no longer does; see
            // GrayStreamTextWriter.Flush.)
            CallForPrimary(GrayStreamLookup.GrayOrCl("STREAM-FORCE-OUTPUT"), gi);
        }
        else
        {
            Console.Out.Flush();
        }
    }

}

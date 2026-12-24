using System;
using System.Linq;
using System.Numerics;
using System.Text;

namespace DotCL;

/// <summary>
/// A token character with escape tracking (CLHS 2.2 step 8/9).
/// Escaped characters are not eligible as package markers.
/// </summary>
/// <summary>The characters of a token so far. Not a List&lt;TokenChar&gt;: a framework
/// generic over a value type is not precompiled in a ReadyToRun image, so the first
/// token read would wait for the JIT.</summary>
public sealed class TokenCharList
{
    private static readonly TokenChar[] s_empty = new TokenChar[0];
    private TokenChar[] _items = s_empty;
    private int _count;
    public int Count => _count;
    public TokenChar this[int i]
    {
        get { if ((uint)i >= (uint)_count) throw new ArgumentOutOfRangeException(nameof(i)); return _items[i]; }
        set { if ((uint)i >= (uint)_count) throw new ArgumentOutOfRangeException(nameof(i)); _items[i] = value; }
    }
    /// <summary>Empty the list for the next token; a buffer grown past 256 characters is let go.</summary>
    public void Clear()
    {
        _count = 0;
        if (_items.Length > 256) _items = s_empty;
    }
    public void Add(TokenChar c)
    {
        if (_count == _items.Length)
        {
            var bigger = new TokenChar[_count == 0 ? 4 : _count * 2];
            System.Array.Copy(_items, bigger, _count);
            _items = bigger;
        }
        _items[_count++] = c;
    }
}

public struct TokenChar
{
    public char Ch;
    public bool Escaped;
    public TokenChar(char ch, bool escaped) { Ch = ch; Escaped = escaped; }
}

/// <summary>
/// A token accumulated by the Reader (CLHS 2.2 steps 7-9).
/// Tracks which characters were escaped for correct symbol interpretation.
/// </summary>
public class Token
{
    public TokenCharList Chars { get; } = new();
    public bool HasEscaped { get; set; }

    public int Length => Chars.Count;

    /// <summary>Make the token empty again, for the Reader's one spare token.</summary>
    internal void Reset()
    {
        Chars.Clear();
        HasEscaped = false;
    }

    // A scratch buffer per thread: turning a token into its string ran through a
    // StringBuilder (object + first chunk + the result) for every symbol and
    // number the reader saw. Only the result string has to be allocated.
    [ThreadStatic] private static char[]? _scratch;

    private static char[] Scratch(int n)
    {
        var buf = _scratch;
        if (buf == null || buf.Length < n) buf = _scratch = new char[n < 64 ? 64 : n];
        return buf;
    }

    public override string ToString()
    {
        int n = Chars.Count;
        if (n == 0) return string.Empty;
        var buf = Scratch(n);
        for (int i = 0; i < n; i++) buf[i] = Chars[i].Ch;
        return new string(buf, 0, n);
    }

    /// <summary>
    /// Find the position of the first unescaped colon, or -1.
    /// Per CLHS 2.3.5, only unescaped colons are package markers.
    /// </summary>
    public int FindUnescapedColon()
    {
        for (int i = 0; i < Chars.Count; i++)
            if (Chars[i].Ch == ':' && !Chars[i].Escaped)
                return i;
        return -1;
    }

    /// <summary>Extract substring from token chars.</summary>
    public string Substring(int start, int length)
    {
        int end = start + length;
        if (end > Chars.Count) end = Chars.Count;
        int n = end - start;
        if (n <= 0) return string.Empty;
        var buf = Scratch(n);
        for (int i = 0; i < n; i++) buf[i] = Chars[start + i].Ch;
        return new string(buf, 0, n);
    }

    public string Substring(int start) => Substring(start, Chars.Count - start);
}

public class Reader
{
    // The token a finished read leaves behind: the next one starts from it instead of allocating a Token, its
    // list and the list's growing arrays for every symbol and number.
    private Token? _spareToken;
    private char[]? _stringBuf;

    private Token RentToken()
    {
        var t = _spareToken;
        if (t == null) return new Token();
        _spareToken = null;
        t.Reset();
        return t;
    }

    private void ReleaseToken(Token t) => _spareToken = t;

    private TextReader _input;
    private int _pushedBack;
    private bool _hasPushback;
    // Multi-char pushback for ReadCharacterLiteral longest-match (must be checked before _pushedBack)
    private string _inputPrefix = "";
    private int _inputPrefixPos = 0;
    private bool _readSuppress;
    public bool ReadSuppress { get => _readSuppress; set => _readSuppress = value; }
    private int _line = 1;
    // Absolute Position of the current line's first char, so a 1-based column is
    // Position - _lineStartPos + 1. Position is maintained through pushback/unread,
    // so this stays correct without per-char column bookkeeping.
    private int _lineStartPos = 0;
    private int CurCol => Position - _lineStartPos + 1;
    // #n= / #n# label tables. Built only when the share syntax actually turns up:
    // an empty Dictionary is ~80 bytes and there are two of them, so every READ --
    // and every READ-FROM-STRING, which builds a fresh Reader -- paid 160 bytes for
    // a feature almost no input uses.
    private Dictionary<int, LispObject>? _shareLabels;
    private Dictionary<int, SharePlaceholder>? _sharePlaceholders;
    private Dictionary<int, LispObject> ShareLabels => _shareLabels ??= new();
    private Dictionary<int, SharePlaceholder> SharePlaceholders => _sharePlaceholders ??= new();
    // Nesting depth of the public top-level Read/TryRead. #n=/#n# label scope is one
    // outermost read (CLHS 2.4.8.15/2.4.8.16), but a stream's Reader is cached and
    // reused across reads: so the label tables must be cleared when a new top-level
    // read begins (depth 0->1), not when a reader macro re-enters Read mid-form. Without
    // this, a #1= in one form leaks into the next form's #1#.
    private int _topLevelReadDepth;
    /// <summary>Thread-static backquote nesting level shared across all Readers.
    /// This allows Lisp-defined reader macros (which create new Reader instances
    /// via ReadFromStream) to correctly handle commas inside backquotes.</summary>
    [ThreadStatic]
    internal static int s_backquoteLevel;

    /// <summary>Set to true after Read() if the token was terminated by whitespace.</summary>
    public bool WhitespaceTerminated { get; private set; }

    /// <summary>Character position (number of chars consumed minus pushbacks). Useful for read-from-string.</summary>
    public int Position { get; private set; }

    /// <summary>Chars pulled from the underlying input but currently held in lookahead
    /// (pushback / prepend buffer): i.e. read physically but not logically consumed.
    /// Used by READ-FROM-STRING to derive position from the underlying reader's char
    /// count even when reader-macros consume via the stream API (read-char/read over a
    /// concatenated wrap), which bypasses this Reader's own Position counter.</summary>
    public int PendingLookahead => (_hasPushback ? 1 : 0) + (_inputPrefix.Length - _inputPrefixPos);

    /// <summary>Line number where the most recently read top-level form started.
    /// Set by the outermost READ only: a reader macro that reads a subform (the
    /// comma inside a backquote, for one) must not move it to the subform's line.</summary>
    public int LastFormLine { get; private set; } = 1;

    /// <summary>The whole text this reader reads, when the caller has it (LOAD and
    /// COMPILE-FILE of a source file). With it, and the input being a
    /// PositionTrackingReader, LastFormLine is counted from the character offset
    /// in that text instead of from this reader's own newline count, which misses
    /// every newline a Lisp reader macro consumed through the stream (a
    /// docstring read by a readtable's own string reader, for one).</summary>
    public string? LineSource { get; set; }

    /// <summary>The file this reader reads (LOAD and COMPILE-FILE of a source file): named in the
    /// message of an END-OF-FILE it signals, so a failure inside a chain of systems says which file.</summary>
    public string? SourceName { get; set; }
    private int _lineScanPos;
    private int _lineScanLine = 1;

    private int CurrentFormLine()
    {
        if (LineSource is not string text || _input is not PositionTrackingReader tracking)
            return _line;
        int offset = tracking.Position - PendingLookahead;
        if (LispStreamRef is LispStream ls && ls.UnreadCharValue != -1) offset--;
        if (offset < 0) offset = 0;
        if (offset > text.Length) offset = text.Length;
        if (offset < _lineScanPos) { _lineScanPos = 0; _lineScanLine = 1; }
        for (; _lineScanPos < offset; _lineScanPos++)
            if (text[_lineScanPos] == '\n') _lineScanLine++;
        return _lineScanLine;
    }

    /// <summary>Lisp stream reference for stream-error-stream in error conditions.</summary>
    public LispObject? LispStreamRef { get; set; }

    /// <summary>The numeric argument of the dispatch macro character being read when it
    /// does not fit an int (the exact integer); null otherwise.</summary>
    internal LispObject? DispatchArgExact { get; set; }

    private static readonly System.Collections.Concurrent.ConcurrentDictionary<string, int> s_bigLabelKeys = new();

    /// <summary>The key of a #n= / #n# label too large for an int: one negative int per value.</summary>
    private static int BigLabelKey(LispObject exact)
        => s_bigLabelKeys.GetOrAdd(exact.ToString()!, _ => -2 - s_bigLabelKeys.Count);

    /// <summary>For a caller that reads to find out whether the input is complete
    /// (the REPL): running out of input mid-form is an answer to it, not an
    /// error, so END-OF-FILE is thrown without being signalled.</summary>
    internal bool EndOfFileUnsignalled { get; set; }

    /// <summary>The underlying TextReader, exposed for user-defined macro character functions.</summary>
    public TextReader Input => _input;

    public Reader(TextReader input)
    {
        _input = input;
    }

    /// <summary>Continue reading from INPUT after the stream this Reader runs on
    /// was repositioned (FILE-POSITION on a string input stream swaps in a new text
    /// reader). Anything held in lookahead belonged to the old position.</summary>
    internal void Retarget(TextReader input)
    {
        _input = input;
        _hasPushback = false;
        _inputPrefix = "";
        _inputPrefixPos = 0;
    }

    /// <summary>
    /// Share #n=/#n# label tables with a LispStream, so multiple Reader instances
    /// on the same stream (e.g. C# dispatch macros called from SBCL's Lisp reader)
    /// can resolve share references across Reader lifetimes.
    /// </summary>
    public void AdoptStreamShareTables(LispStream stream)
    {
        if (stream.ShareLabels == null)
        {
            stream.ShareLabels = ShareLabels;
            stream.SharePlaceholders = SharePlaceholders;
        }
        else
        {
            _shareLabels = stream.ShareLabels;
            _sharePlaceholders = stream.SharePlaceholders!;
        }
    }

    internal sealed class ShareScope : IDisposable
    {
        private readonly Reader _reader;
        private readonly Dictionary<int, LispObject>? _labels;
        private readonly Dictionary<int, SharePlaceholder>? _placeholders;
        private readonly LispStream? _stream;
        private readonly Dictionary<int, LispObject>? _streamLabels;
        private readonly Dictionary<int, SharePlaceholder>? _streamPlaceholders;

        internal ShareScope(Reader reader, Dictionary<int, LispObject>? labels,
                            Dictionary<int, SharePlaceholder>? placeholders, LispStream? stream,
                            Dictionary<int, LispObject>? streamLabels,
                            Dictionary<int, SharePlaceholder>? streamPlaceholders)
        {
            _reader = reader;
            _labels = labels;
            _placeholders = placeholders;
            _stream = stream;
            _streamLabels = streamLabels;
            _streamPlaceholders = streamPlaceholders;
        }

        public void Dispose()
        {
            _reader._shareLabels = _labels;
            _reader._sharePlaceholders = _placeholders;
            if (_stream != null)
            {
                _stream.ShareLabels = _streamLabels;
                _stream.SharePlaceholders = _streamPlaceholders;
            }
        }
    }

    internal ShareScope PushShareScope()
    {
        var stream = LispStreamRef as LispStream;
        var scope = new ShareScope(this, _shareLabels, _sharePlaceholders, stream,
                                   stream?.ShareLabels, stream?.SharePlaceholders);
        _shareLabels = new Dictionary<int, LispObject>();
        _sharePlaceholders = new Dictionary<int, SharePlaceholder>();
        if (stream != null)
        {
            stream.ShareLabels = _shareLabels;
            stream.SharePlaceholders = _sharePlaceholders;
        }
        return scope;
    }

    private LispErrorException MakeReaderError(string message)
    {
        var err = new LispError($"{message} (line {_line}, column {System.Math.Max(1, CurCol - 1)})");
        err.ConditionTypeName = "READER-ERROR";
        if (LispStreamRef != null) err.StreamErrorStreamRef = LispStreamRef;
        return new LispErrorException(err);
    }

    // A package a program names before the module that defines it is loaded: say which
    // module to REQUIRE (the usual first-day mistake is (ql:quickload ...) with no
    // (require "quicklisp") before it).
    private static string ModuleHintForPackage(string pkgName) => pkgName.ToUpperInvariant() switch
    {
        "QL" or "QUICKLISP" => "; (require \"quicklisp\") defines it",
        "ASDF" or "UIOP" => "; (require \"asdf\") defines it",
        _ => "",
    };

    // A DOTNET: name that the dotnet-class module defines, written before it is loaded
    // (DOTNET:REF is the usual first one).
    private static string ModuleHintForSymbol(string pkgName, string symName) =>
        pkgName == "DOTNET" && symName.ToUpperInvariant() is "REF" or "DEFINE-CLASS" or "LIBRARY" or "*TYPE-ALIASES*"
            ? "; (require \"dotnet-class\") defines it"
            : "";

    private LispErrorException MakeEndOfFileError(string message)
    {
        if (SourceName != null) message += " in " + SourceName;
        var err = new LispError(message);
        err.ConditionTypeName = "END-OF-FILE";
        if (LispStreamRef != null) err.StreamErrorStreamRef = LispStreamRef;
        return EndOfFileUnsignalled ? LispErrorException.WithoutSignal(err) : new LispErrorException(err);
    }

    internal int Peek()
    {
        if (_inputPrefixPos < _inputPrefix.Length) return _inputPrefix[_inputPrefixPos];
        if (_hasPushback) return _pushedBack;
        return _input.Peek();
    }

    /// <summary>Consume one whitespace character if present (for read vs read-preserving-whitespace).</summary>
    public void ConsumeOneWhitespace()
    {
        int ch = Peek();
        if (ch != -1 && GetCurrentReadtable().GetSyntaxType((char)ch) == SyntaxType.Whitespace)
            ReadChar();
    }

    internal int ReadChar()
    {
        if (_inputPrefixPos < _inputPrefix.Length)
        {
            var ch2 = _inputPrefix[_inputPrefixPos++];
            Position++;
            if (ch2 == '\n') { _line++; _lineStartPos = Position; }
            return ch2;
        }
        if (_hasPushback)
        {
            _hasPushback = false;
            Position++;
            if (_pushedBack == '\n') { _line++; _lineStartPos = Position; }
            return _pushedBack;
        }
        var ch = _input.Read();
        if (ch != -1) Position++;
        if (ch == '\n') { _line++; _lineStartPos = Position; }
        return ch;
    }

    // Multi-char pushback: prepend s to the read stream and adjust Position.
    // Used by ReadCharacterLiteral for longest-match: unconsumed words go back.
    internal void PrependToInput(string s)
    {
        if (s.Length == 0) return;
        var remaining = _inputPrefix.Substring(_inputPrefixPos);
        _inputPrefix = s + remaining;
        _inputPrefixPos = 0;
        Position -= s.Length;
    }

    /// <summary>Take back a character that a Lisp reader-macro function returned to
    /// the stream with UNREAD-CHAR. That character sits in the stream's one-char
    /// buffer, which this Reader never looks at, so without this the rest of the
    /// enclosing read (e.g. the list reader looking for ')') skipped it and it only
    /// came back on the next READ-CHAR. Called right after the macro function
    /// returns. The character was consumed by READ-CHAR outside this Reader, so
    /// Position never counted it; it is queued without adjusting Position.</summary>
    internal void AbsorbStreamUnread(LispObject? streamRef)
    {
        // Only native streams: a Gray stream keeps its own unread state, and
        // resolving a non-LispStream would fall back to *standard-input*.
        if (streamRef is not LispStream) return;
        var ls = Runtime.ResolveLispStreamForReader(streamRef);
        int ch = ls.UnreadCharValue;
        if (ch == -1) return;
        ls.UnreadCharValue = -1;
        // The macro function read past anything this Reader still holds in
        // lookahead, so the returned character goes after it.
        string pending = _inputPrefix.Substring(_inputPrefixPos);
        if (_hasPushback) { pending += (char)_pushedBack; _hasPushback = false; }
        _inputPrefix = pending + (char)ch;
        _inputPrefixPos = 0;
    }

    /// <summary>The reverse of AbsorbStreamUnread, for the end of a READ called
    /// through the stream API. A character this Reader still holds in lookahead
    /// is invisible to READ-CHAR and PEEK-CHAR on the stream, which only see the
    /// stream's one-char unread buffer. A reader macro that calls READ and then
    /// READ-CHAR (a list reader written in Lisp, for instance) skipped over it:
    /// when the nested READ ended in a macro that had given the ')' back with
    /// UNREAD-CHAR, the ')' stayed here and the caller read past it. Only a
    /// single held character fits the stream's buffer; more than one stays here,
    /// where the next READ on this stream still finds it.</summary>
    internal void ReturnLookaheadToStream(LispObject? streamRef)
    {
        if (streamRef is not LispStream) return;
        var ls = Runtime.ResolveLispStreamForReader(streamRef);
        if (ls.UnreadCharValue != -1) return;
        int prefixLeft = _inputPrefix.Length - _inputPrefixPos;
        if (prefixLeft == 1 && !_hasPushback)
        {
            ls.UnreadCharValue = _inputPrefix[_inputPrefixPos];
            _inputPrefix = "";
            _inputPrefixPos = 0;
        }
        else if (prefixLeft == 0 && _hasPushback)
        {
            ls.UnreadCharValue = _pushedBack;
            _hasPushback = false;
            if (_pushedBack != -1) Position++;
        }
    }

    internal void UnreadChar(int ch)
    {
        _pushedBack = ch;
        _hasPushback = true;
        if (ch != -1) Position--;
    }

    /// <summary>Skip whitespace characters based on current readtable syntax types.</summary>
    internal void SkipWhitespace()
    {
        var rt = GetCurrentReadtable();
        while (true)
        {
            int ch = Peek();
            if (ch == -1) return;
            if (rt.GetSyntaxType((char)ch) == SyntaxType.Whitespace)
            {
                ReadChar();
                continue;
            }
            break;
        }
    }

    /// <summary>Check if ch is a terminating character for token accumulation.</summary>
    private bool IsTerminating(int ch)
    {
        if (ch == -1) return true;
        var rt = GetCurrentReadtable();
        var st = rt.GetSyntaxType((char)ch);
        return st == SyntaxType.TerminatingMacro || st == SyntaxType.Whitespace;
    }

    /// <summary>Get the current readtable from *readtable*.</summary>
    private LispReadtable GetCurrentReadtable()
    {
        var rt = DynamicBindings.Get(Startup.Sym("*READTABLE*"));
        if (rt is LispReadtable lrt) return lrt;
        return Startup.StandardReadtable; // fallback
    }

    /// <summary>
    /// Read one form per CLHS 2.2 Reader Algorithm.
    /// Reader macros that produce no value return null; Read() loops until a value appears.
    /// </summary>
    public LispObject Read()
    {
        // Sync *read-suppress* dynamic variable
        var suppressSym = Startup.Sym("*READ-SUPPRESS*");
        bool dynSuppress = DynamicBindings.Get(suppressSym) is not Nil;
        var savedSuppress = _readSuppress;
        if (dynSuppress) _readSuppress = true;
        WhitespaceTerminated = false;
        bool outermost = _topLevelReadDepth == 0;
        if (_topLevelReadDepth++ == 0) { _shareLabels?.Clear(); _sharePlaceholders?.Clear(); }
        try
        {
            while (true)
            {
                if (outermost) LastFormLine = CurrentFormLine();
                var obj = ReadStep1();
                if (obj != null)
                {
                    if (_readSuppress) return Nil.Instance;
                    return obj;
                }
            }
        }
        finally
        {
            _readSuppress = savedSuppress;
            _topLevelReadDepth--;
        }
    }

    /// <summary>
    /// Read the single instruction list of a SIL core (the text form of
    /// compiler/cil-out.sil). Returns false when the text holds no form.
    ///
    /// A core names its locals and labels with plain symbols (BB_2974,
    /// ELSE_1183, ...), and the assembler only ever looks at their names. Read
    /// in the caller's package they would all be interned there: tens of
    /// thousands of them landed in CL-USER, where DO-SYMBOLS, APROPOS and
    /// WITH-PACKAGE-ITERATOR then walked them. So the text is read in a scratch
    /// package that uses COMMON-LISP (CL symbols and lambda-list keywords
    /// resolve exactly as before) and the package is deleted once the read is
    /// done, which leaves those names uninterned. Symbols the core really
    /// refers to reach it as strings (:LOAD-SYM "NAME" ...), not through the
    /// reader's current package.
    /// </summary>
    public static bool TryReadSilCore(string source, out LispObject instrList)
    {
        var packageSym = Startup.Sym("*PACKAGE*");
        var oldPackage = DynamicBindings.Get(packageSym);
        var scratch = new Package("DOTCL.SIL-READ-" + Guid.NewGuid().ToString("N"));
        scratch.UsePackage(Startup.CL);
        try
        {
            DynamicBindings.Set(packageSym, scratch);
            return new Reader(new System.IO.StringReader(source)).TryRead(out instrList);
        }
        finally
        {
            DynamicBindings.Set(packageSym, oldPackage);
            scratch.PerformDelete();
        }
    }

    /// <summary>Read the following forms as part of an enclosing read (CLHS's
    /// recursive-p): #n= labels defined in one of them stay visible to the next,
    /// because the label tables are cleared on entering a TOP-level read only.
    /// Pair with <see cref="ExitRecursiveRead"/> in a finally.</summary>
    public void EnterRecursiveRead() => _topLevelReadDepth++;

    public void ExitRecursiveRead() => _topLevelReadDepth--;

    internal bool InRead => _topLevelReadDepth > 0;

    public bool TryRead(out LispObject result)
    {
        // Sync *read-suppress* dynamic variable
        var suppressSym = Startup.Sym("*READ-SUPPRESS*");
        bool dynSuppress = DynamicBindings.Get(suppressSym) is not Nil;
        var savedSuppress = _readSuppress;
        if (dynSuppress) _readSuppress = true;
        bool outermost = _topLevelReadDepth == 0;
        if (_topLevelReadDepth++ == 0) { _shareLabels?.Clear(); _sharePlaceholders?.Clear(); }
        try
        {
            while (true)
            {
                if (PeekSkipNothing() == -1)
                {
                    result = Nil.Instance;
                    return false;
                }
                if (outermost) LastFormLine = CurrentFormLine();
                var obj = ReadStep1();
                if (obj != null)
                {
                    result = _readSuppress ? Nil.Instance : obj;
                    return true;
                }
            }
        }
        finally
        {
            _readSuppress = savedSuppress;
            _topLevelReadDepth--;
        }
    }

    /// <summary>Read one object; false when a reader macro produced no value.</summary>
    internal bool TryReadStep(out LispObject result)
    {
        var suppressSym = Startup.Sym("*READ-SUPPRESS*");
        bool dynSuppress = DynamicBindings.Get(suppressSym) is not Nil;
        var savedSuppress = _readSuppress;
        if (dynSuppress) _readSuppress = true;
        try
        {
            var obj = ReadStep1();
            if (obj == null)
            {
                result = Nil.Instance;
                return false;
            }
            result = _readSuppress ? Nil.Instance : obj;
            return true;
        }
        finally
        {
            _readSuppress = savedSuppress;
        }
    }

    /// <summary>Peek after skipping whitespace only; used to detect EOF before reading a required form.</summary>
    private int PeekSkipWhitespaceOnly()
    {
        var rt = GetCurrentReadtable();
        while (true)
        {
            int ch = Peek();
            if (ch == -1) return -1;
            if (rt.GetSyntaxType((char)ch) == SyntaxType.Whitespace)
            {
                ReadChar();
                continue;
            }
            return ch;
        }
    }

    /// <summary>Peek without consuming anything; used only by TryRead for EOF check.</summary>
    private int PeekSkipNothing()
    {
        // Skip whitespace to check for true EOF.
        // We must NOT skip macro characters here: after set-syntax-from-char,
        // any character could have any macro function. Let ReadStep1 handle them.
        while (true)
        {
            int ch = Peek();
            if (ch == -1) return -1;
            var rt = GetCurrentReadtable();
            var st = rt.GetSyntaxType((char)ch);
            if (st == SyntaxType.Whitespace) { ReadChar(); continue; }
            return ch;
        }
    }

    /// <summary>
    /// CLHS 2.2 Step 1: Read a character and dispatch based on syntax type.
    /// Loops internally for whitespace. Returns null ONLY when a reader macro
    /// produces no value (e.g., #-feature skipped form, block comment).
    /// Callers like ReadList that need to handle ')' must check before calling.
    /// </summary>
    private LispObject? ReadStep1()
    {
        var rt = GetCurrentReadtable();

        while (true)
        {
            int ch = Peek();

            // EOF. Getting here always means a form was required: TryRead checks
            // for a clean end of input before it ever calls this, so the only
            // callers left are the ones reading a component of an object already
            // begun (a quoted form, a dotted tail, a #. body). CLHS says such an
            // end of file signals END-OF-FILE whatever eof-error-p says, and a
            // raw .NET exception here would surface as a PROGRAM-ERROR instead.
            if (ch == -1) throw MakeEndOfFileError("End of input");

            var st = rt.GetSyntaxType((char)ch);

            switch (st)
            {
                case SyntaxType.Invalid:
                    // Step 2: signal error (suppressed if *read-suppress*)
                    ReadChar();
                    if (_readSuppress)
                    {
                        var token = RentToken();
                        token.Chars.Add(new TokenChar((char)ch, false));
                        return AccumulateAndInterpret(rt, token);
                    }
                    throw MakeReaderError($"Invalid character: {(char)ch} (code {ch})");

                case SyntaxType.Whitespace:
                    // Step 3: discard and re-enter step 1
                    ReadChar();
                    continue;

                case SyntaxType.TerminatingMacro:
                case SyntaxType.NonTerminatingMacro:
                {
                    // Step 4: call reader macro function
                    ReadChar();
                    var fn = rt.GetMacroFunction((char)ch);
                    if (fn != null)
                    {
                        var result = fn(this, (char)ch);
                        if (result != null) return result;
                        return null; // no value produced; return to caller
                    }
                    // No function registered: treat as constituent (shouldn't happen for standard chars)
                    var token = RentToken();
                    token.Chars.Add(new TokenChar(rt.ApplyCase((char)ch), false));
                    return AccumulateAndInterpret(rt, token);
                }

                case SyntaxType.SingleEscape:
                {
                    // Step 5: read next char as escaped constituent, begin token
                    ReadChar(); // consume '\'
                    int next = ReadChar();
                    if (next == -1) throw MakeEndOfFileError("EOF after single escape");
                    var token = RentToken();
                    token.HasEscaped = true;
                    token.Chars.Add(new TokenChar((char)next, true));
                    return AccumulateAndInterpret(rt, token);
                }

                case SyntaxType.MultipleEscape:
                {
                    // Step 6: begin empty token, enter step 9 (odd multiple escapes)
                    // After step 9, continue with step 8 (even multiple escapes)
                    // so that |pkg|::sym is read as a single token.
                    ReadChar(); // consume '|'
                    var token = RentToken();
                    token.HasEscaped = true;
                    AccumulateStep9(rt, token);
                    return AccumulateAndInterpret(rt, token);
                }

                case SyntaxType.Constituent:
                {
                    // Step 7: begin token with this constituent
                    ReadChar();
                    // CLHS 2.1.4.2: characters with invalid constituent trait signal reader-error
                    if (!_readSuppress && HasInvalidConstituentTrait((char)ch))
                        throw MakeReaderError($"Character {(char)ch} (code {ch}) has invalid constituent trait");
                    var token = RentToken();
                    token.Chars.Add(new TokenChar(rt.ApplyCase((char)ch), false));
                    return AccumulateAndInterpret(rt, token);
                }

                default:
                    ReadChar();
                    throw MakeReaderError($"Unexpected syntax type for character: {(char)ch}");
            }
        }
    }

    /// <summary>
    /// Continue token accumulation from step 8 (even multiple escapes) and then interpret.
    /// </summary>
    private LispObject AccumulateAndInterpret(LispReadtable rt, Token token)
    {
        AccumulateStep8(rt, token);
        if (rt.Case == ReadtableCase.Invert) ApplyInvertCase(token);
        var interpreted = InterpretToken(token);
        ReleaseToken(token);
        return interpreted;
    }

    /// <summary>
    /// Apply :INVERT readtable-case to a completed token (CLHS 23.1.2).
    /// If all unescaped alphabetic chars are uppercase, convert them to lowercase.
    /// If all unescaped alphabetic chars are lowercase, convert them to uppercase.
    /// If mixed, leave as-is. Escaped characters are never converted.
    /// </summary>
    private static void ApplyInvertCase(Token token)
    {
        bool hasUpper = false, hasLower = false;
        for (int i = 0; i < token.Chars.Count; i++)
        {
            var tc = token.Chars[i];
            if (!tc.Escaped && char.IsLetter(tc.Ch))
            {
                if (char.IsUpper(tc.Ch)) hasUpper = true;
                else hasLower = true;
            }
        }

        // Mixed case or no alphabetic chars -> leave as-is
        if ((hasUpper && hasLower) || (!hasUpper && !hasLower)) return;

        for (int i = 0; i < token.Chars.Count; i++)
        {
            var tc = token.Chars[i];
            if (!tc.Escaped && char.IsLetter(tc.Ch))
            {
                char converted = hasUpper
                    ? CharCase.SimpleLower(tc.Ch)
                    : CharCase.SimpleUpper(tc.Ch);
                token.Chars[i] = new TokenChar(converted, false);
            }
        }
    }

    /// <summary>
    /// CLHS 2.2 Step 8: Token accumulation with even multiple escapes.
    /// </summary>
    private void AccumulateStep8(LispReadtable rt, Token token)
    {
        while (true)
        {
            int ch = Peek();
            if (ch == -1) return; // EOF -> step 10

            var st = rt.GetSyntaxType((char)ch);

            switch (st)
            {
                case SyntaxType.Constituent:
                    ReadChar();
                    // CLHS 2.1.4.2: characters with invalid constituent trait signal reader-error
                    if (!_readSuppress && HasInvalidConstituentTrait((char)ch))
                        throw MakeReaderError($"Character {(char)ch} (code {ch}) has invalid constituent trait");
                    token.Chars.Add(new TokenChar(rt.ApplyCase((char)ch), false));
                    continue;
                case SyntaxType.NonTerminatingMacro:
                    ReadChar();
                    token.Chars.Add(new TokenChar(rt.ApplyCase((char)ch), false));
                    continue;

                case SyntaxType.SingleEscape:
                    ReadChar(); // consume '\'
                    int next = ReadChar();
                    if (next == -1) throw MakeEndOfFileError("EOF after single escape in token");
                    token.HasEscaped = true;
                    token.Chars.Add(new TokenChar((char)next, true));
                    continue;

                case SyntaxType.MultipleEscape:
                    ReadChar(); // consume '|'
                    token.HasEscaped = true;
                    AccumulateStep9(rt, token);
                    continue; // back to step 8

                case SyntaxType.TerminatingMacro:
                    // Don't consume: unread
                    return; // -> step 10

                case SyntaxType.Whitespace:
                    // CLHS 2.2 step 8: whitespace terminates token, is unread
                    // read (not read-preserving-whitespace) will consume it later
                    WhitespaceTerminated = true;
                    return; // -> step 10

                case SyntaxType.Invalid:
                    ReadChar();
                    if (_readSuppress)
                    {
                        token.Chars.Add(new TokenChar((char)ch, false));
                        continue;
                    }
                    throw MakeReaderError($"Invalid character in token: {(char)ch}");

                default:
                    return;
            }
        }
    }

    /// <summary>
    /// CLHS 2.2 Step 9: Token accumulation with odd multiple escapes.
    /// All characters are treated as alphabetic (escaped) until matching multiple escape.
    /// </summary>
    private void AccumulateStep9(LispReadtable rt, Token token)
    {
        while (true)
        {
            int ch = Peek();
            if (ch == -1) throw MakeEndOfFileError("EOF inside multiple escape");

            var st = rt.GetSyntaxType((char)ch);

            if (st == SyntaxType.MultipleEscape)
            {
                ReadChar(); // consume closing '|'
                return; // -> back to step 8
            }
            else if (st == SyntaxType.SingleEscape)
            {
                ReadChar(); // consume '\'
                int next = ReadChar();
                if (next == -1) throw MakeEndOfFileError("EOF after single escape inside multiple escape");
                token.Chars.Add(new TokenChar((char)next, true));
            }
            else
            {
                // All other characters are treated as alphabetic (escaped, no case conversion)
                ReadChar();
                token.Chars.Add(new TokenChar((char)ch, true));
            }
        }
    }

    /// <summary>
    /// CLHS 2.2 Step 10: Interpret the accumulated token.
    /// Try as number first (if no escaped chars), otherwise as symbol.
    /// </summary>
    private LispObject InterpretToken(Token token)
    {
        if (token.Length == 0)
        {
            if (_readSuppress) return Nil.Instance;
            // Empty escaped token (e.g. ||) is a valid symbol with empty name
            if (token.HasEscaped)
                return ParseSymbol(token);
            throw MakeReaderError("Empty token");
        }

        var tokenStr = token.ToString();

        // CLHS 2.3.3: A token consisting solely of dots (without any escape
        // characters) is illegal except as the consing dot in a list context.
        if (!token.HasEscaped && !_readSuppress)
        {
            bool allDots = true;
            for (int i = 0; i < token.Length; i++)
            {
                if (token.Chars[i].Ch != '.')
                {
                    allDots = false;
                    break;
                }
            }
            if (allDots)
                throw MakeReaderError($"A token consisting solely of dots is illegal: \"{tokenStr}\"");
        }

        // Number interpretation: only if no escaped characters and not suppressed
        if (!token.HasEscaped && !_readSuppress && TryParseNumber(tokenStr, out var number))
            return number;

        // CLHS 23.2, *READ-SUPPRESS*: the token is still parsed, but "no symbols
        // are interned". Interning it anyway leaves a symbol behind in whatever
        // package was current, from a form the program deliberately skipped.
        //
        // That is not theoretical. hu.dwim.def keeps a worked-out definition under
        // #+nil next to the expansion it actually uses; reading the file interned
        // HU.DWIM.DEF::CLASS* from the skipped form, and the IMPORT of
        // HU.DWIM.DEFCLASS-STAR:CLASS* into that package later failed with a name
        // conflict against a symbol nothing had ever defined.
        //
        // Returning before PARSE-SYMBOL also drops the package-marker handling for
        // suppressed tokens, which is the same rule: a package that does not exist
        // must not be an error inside a form that is being skipped.
        if (_readSuppress) return Nil.Instance;

        // Symbol interpretation
        return ParseSymbol(token);
    }

    /// <summary>Reader macro function for '(': read a list (CLHS 2.4.1).</summary>
    internal LispObject ReadList(char _triggerChar)
    {
        Runtime.StackGuard("READ");
        // Line of the opening paren: used to source-map the resulting form for
        // debug info and nested definition locations (see Runtime.SourceLineTable).
        int startLine = Runtime.SourceLineTable != null && LineSource != null ? CurrentFormLine() : _line;
        int startPosition = Position - 1;
        // Column of the opening paren (already consumed, so it sits at Position-1).
        int startCol = Position - _lineStartPos;
        int openLine = _line;
        // The elements are chained as they come: no List<T> and its growing arrays per list.
        Cons? head = null, tail = null;
        LispObject? dotCdr = null;

        while (true)
        {
            SkipWhitespace();
            int ch = Peek();
            if (ch == -1) throw MakeEndOfFileError(
                $"Unexpected end of input in list (the \"(\" opened at line {openLine}, column {startCol} is never closed)");

            if (ch == ')')
            {
                ReadChar();
                break;
            }

            // Check for dot, per CLHS, a token of just "." is the consing dot
            // Under *read-suppress*, skip dot detection entirely, treat as regular token
            if (ch == '.' && !_readSuppress)
            {
                ReadChar();
                int next = Peek();
                if (IsTerminating(next))
                {
                    // Consing dot
                    if (head == null && !_readSuppress) throw MakeReaderError("Dot at start of list");
                    dotCdr = Read();
                    // Skip any no-value reader macros (e.g., #-feature skipped-form)
                    // before expecting ')'. CLHS allows reader macros to produce no token.
                    while (true)
                    {
                        SkipWhitespace();
                        if (Peek() == ')' || Peek() == -1) break;
                        var extra = ReadStep1();
                        if (extra != null && !_readSuppress)
                            throw MakeReaderError("Expected ')' after dotted pair");
                    }
                    if (Peek() != ')' && !_readSuppress)
                        throw MakeReaderError("Expected ')' after dotted pair");
                    if (Peek() == ')') ReadChar();
                    break;
                }
                else
                {
                    // Dot is start of a token (e.g., .5)
                    UnreadChar('.');
                }
            }

            // Read next element: ReadStep1 may return null for skipped forms (#+ etc.)
            var item = ReadStep1();
            if (item != null)
            {
                var cell = new Cons(item, Nil.Instance);
                if (tail == null) head = cell; else tail.Cdr = cell;
                tail = cell;
            }
            // If null, loop back to check for ')' again
        }

        LispObject result;
        if (head == null) result = dotCdr ?? Nil.Instance;
        else
        {
            if (dotCdr != null) tail!.Cdr = dotCdr;
            result = head;
        }

        // Source-map the outer cons to the form's span, opening paren through the
        // char past the closing paren (no-op unless a debug build has tracking on).
        // Only the reader of a file has LineSource: READ elsewhere must not add
        // forms to the table of a LOAD or COMPILE-FILE running on this thread.
        if (Runtime.SourceLineTable != null && LineSource != null && result is Cons)
        {
            Runtime.StampSourceLine(result, startLine, startCol < 1 ? 1 : startCol, _line, CurCol);
            Runtime.StampSourcePosition(result, startPosition, Position);
        }

        return result;
    }

    /// <summary>Reader macro function for ' (CLHS 2.4.3).</summary>
    internal LispObject ReadQuote(char _triggerChar)
    {
        var quoted = Read();
        return MakeList(Startup.Sym("QUOTE"), quoted);
    }

    /// <summary>Reader macro function for ` (CLHS 2.4.6).</summary>
    internal LispObject ReadBackquote(char _triggerChar)
    {
        s_backquoteLevel++;
        LispObject quoted;
        try { quoted = Read(); }
        finally { s_backquoteLevel--; }
        // A template built with #n= that refers to itself has no finite expansion;
        // it is used as it stands (a constant), as `(quote template)`.
        if (s_backquoteLevel == 0 && TemplateIsCircular(quoted))
            return MakeList(Startup.QUOTE, quoted);
        return ExpandBackquote(quoted);
    }

    /// <summary>True when walking FORM's conses and general vectors does not end:
    /// more than a million nodes are seen, which a finite template read from text
    /// does not reach unless it shares structure through #n= references.</summary>
    private static bool TemplateIsCircular(LispObject form)
    {
        if (form is not (Cons or LispVector)) return false;
        var stack = new Stack<LispObject>();
        stack.Push(form);
        int budget = 1_000_000;
        while (stack.Count > 0)
        {
            if (--budget < 0) return true;
            var o = stack.Pop();
            if (o is Cons c)
            {
                if (c.Cdr is Cons or LispVector) stack.Push(c.Cdr);
                if (c.Car is Cons or LispVector) stack.Push(c.Car);
            }
            else if (o is LispVector v && IsBackquoteVector(v))
            {
                for (int i = 0; i < v.Length; i++)
                {
                    var e = v.ElementAt(i);
                    if (e is Cons or LispVector) stack.Push(e);
                }
            }
        }
        return false;
    }

    /// <summary>
    /// Expand a backquoted form into LIST/CONS/APPEND/QUOTE combinations.
    /// Called at read time so the result contains no QUASIQUOTE/UNQUOTE symbols.
    /// </summary>
    // A `#(...) vector template: rank-1, general (element type T) vector. Its
    // elements may contain ,/,@ and must be processed (CLHS 2.4.6); bit/char/
    // numeric-specialized vectors cannot hold unquote forms and stay literal.
    private static bool IsBackquoteVector(LispObject form) =>
        form is LispVector v && v.ElementTypeName == "T" && v.Dimensions.Length == 1;

    private LispObject ExpandBackquote(LispObject form)
    {
        // `#(v1 v2 ...) == (apply #'vector `(v1 v2 ...)): CLHS 2.4.6. Read as a
        // LispVector, so build the element list, expand it as a backquoted list,
        // then apply VECTOR to the result (freshly constructing the vector).
        if (IsBackquoteVector(form))
        {
            var vec = (LispVector)form;
            LispObject listTemplate = Nil.Instance;
            for (int i = vec.Length - 1; i >= 0; i--)
                listTemplate = new Cons(vec.ElementAt(i), listTemplate);
            var listExpansion = listTemplate is Cons lc
                ? ExpandBackquoteList(lc)
                : (LispObject)Nil.Instance;  // `#() -> (apply #'vector nil)
            return MakeList(Startup.Sym("APPLY"),
                            MakeList(Startup.Sym("FUNCTION"), Startup.Sym("VECTOR")),
                            listExpansion);
        }

        // Atom -> (QUOTE atom)
        if (form is not Cons cons)
            return MakeList(Startup.QUOTE, form);

        // (UNQUOTE x) -> x
        if (cons.Car is Symbol sym1 && ReferenceEquals(sym1, Startup.UNQUOTE))
            return ((Cons)cons.Cdr).Car;

        // (UNQUOTE-SPLICING x) or (UNQUOTE-NSPLICING x) at top level is an error
        if (cons.Car is Symbol sym2 && (ReferenceEquals(sym2, Startup.UNQUOTE_SPLICING)
            || ReferenceEquals(sym2, Startup.UNQUOTE_NSPLICING)))
            throw MakeReaderError(",@/,. after backquote in non-list context");

        // List form: process each element
        return ExpandBackquoteList(cons);
    }

    /// <summary>
    /// Expand a backquoted list by processing each element.
    ///
    /// Elements that are not spliced are collected into runs and emitted as one
    /// LIST call per run; a run that reaches a dotted tail becomes LIST*. Only a
    /// ,@ forces an APPEND. Wrapping every element in its own (LIST x) and
    /// folding the lot with binary APPEND, the obvious expansion, costs a call
    /// and a fresh cons per element, and APPEND is variadic, so each one also
    /// compiles to an args array. Macro bodies are mostly backquote, so this is
    /// paid by every macro in every program.
    /// </summary>
    private LispObject ExpandBackquoteList(Cons form)
    {
        // Element expressions in order, each with whether it splices into place.
        var items = new List<(LispObject Form, bool Splice)>();
        LispObject current = form;

        while (current is Cons c)
        {
            var element = c.Car;

            if (element is Cons inner)
            {
                if (inner.Car is Symbol us && (ReferenceEquals(us, Startup.UNQUOTE_SPLICING)
                    || ReferenceEquals(us, Startup.UNQUOTE_NSPLICING)))
                {
                    // ,@x or ,.x -> x (spliced)
                    // Treat ,. same as ,@ (use APPEND not NCONC) to avoid
                    // circular list structures from destructive splicing
                    items.Add((((Cons)inner.Cdr).Car, true));
                }
                else if (inner.Car is Symbol uq && ReferenceEquals(uq, Startup.UNQUOTE))
                {
                    // ,x -> x, as one element
                    items.Add((((Cons)inner.Cdr).Car, false));
                }
                else
                {
                    // Nested list -> its own expansion, as one element
                    items.Add((ExpandBackquote(inner), false));
                }
            }
            else if (element is Symbol usym && ReferenceEquals(usym, Startup.UNQUOTE))
            {
                // Dot-position unquote: `(a . ,b): but this shouldn't happen
                // since ReadComma wraps in (UNQUOTE x)
                items.Add((element, false));
            }
            else if (IsBackquoteVector(element))
            {
                // A nested `#(...) element: expand it recursively (CLHS 2.4.6),
                // e.g. `#(1 #(2 ,x) 3). Without this it fell to the atom branch and
                // was quoted, leaving inner unquotes unprocessed.
                items.Add((ExpandBackquote(element), false));
            }
            else
            {
                // Atom element -> (QUOTE atom)
                items.Add((MakeList(Startup.QUOTE, element), false));
            }

            current = c.Cdr;

            // Check if CDR is (UNQUOTE x): a dotted-pair unquote like `(a . ,b)
            // The reader produces (a . (UNQUOTE b)) which is a 3-element list,
            // but we must NOT iterate into it: break and let the dotted-tail handler process it.
            if (current is Cons nextC && nextC.Car is Symbol nextSym
                && ReferenceEquals(nextSym, Startup.UNQUOTE))
                break;
        }

        // The tail of a dotted template is a value, not a list of elements:
        // `(a . ,b) ends with B itself, `(a . b) with 'B. A vector tail is a
        // template of its own: `(a . #(,x)) ends with a fresh vector holding X.
        LispObject? dottedTail = null;
        if (current is not Nil)
        {
            if (current is Cons dc && dc.Car is Symbol dcs
                && ReferenceEquals(dcs, Startup.UNQUOTE))
                dottedTail = ((Cons)dc.Cdr).Car;
            else if (IsBackquoteVector(current))
                dottedTail = ExpandBackquote(current);
            else
                dottedTail = MakeList(Startup.QUOTE, current);
        }

        if (items.Count == 0)
            return dottedTail ?? Nil.Instance;

        // Build right to left. RESULT is the tail the elements to its left are
        // consed onto: a dotted tail to start with, then whatever the pieces
        // further right produced. A run of elements in front of a tail is LIST*;
        // a run with nothing to its right is LIST, or QUOTE when every element of
        // it is constant: a template with no unquotes builds nothing at run time
        // (CLHS 2.4.6 allows the result to share structure with the template).
        LispObject? result = dottedTail;
        int end = items.Count;
        while (end > 0)
        {
            if (items[end - 1].Splice)
            {
                var spliced = items[end - 1].Form;
                result = result == null
                    ? spliced
                    : MakeList(Startup.Sym("APPEND"), spliced, result);
                end--;
                continue;
            }
            int start = end;
            while (start > 0 && !items[start - 1].Splice) start--;
            var run = new List<LispObject>();
            for (int i = start; i < end; i++) run.Add(items[i].Form);
            result = BuildRun(run, result);
            end = start;
        }
        return result!;
    }

    /// <summary>
    /// Emit the code for a run of non-spliced template elements consed onto TAIL
    /// (null = the run ends the list). Constant elements at the end of the run
    /// join a quoted tail rather than being built one call at a time.
    /// </summary>
    private static LispObject BuildRun(List<LispObject> run, LispObject? tail)
    {
        // How many elements at the end of the run are (QUOTE x)? A nested
        // template that folded to a quoted literal counts, so a constant
        // sub-template does not force construction of its parent either.
        int constFrom = run.Count;
        while (constFrom > 0 && QuotedValue(run[constFrom - 1]) != null) constFrom--;

        var tailQuoted = tail == null ? Nil.Instance : QuotedValue(tail);
        if (constFrom < run.Count && tailQuoted != null)
        {
            // Fold the constant suffix (and a constant tail) into one literal.
            LispObject lit = tailQuoted;
            for (int i = run.Count - 1; i >= constFrom; i--)
                lit = new Cons(QuotedValue(run[i])!, lit);
            var folded = MakeList(Startup.QUOTE, lit);
            if (constFrom == 0) return folded;          // the whole run is constant
            var head = new List<LispObject>();
            for (int i = 0; i < constFrom; i++) head.Add(run[i]);
            head.Add(folded);
            return MakeListFrom(Startup.Sym("LIST*"), head);
        }

        if (tail == null) return MakeListFrom(Startup.Sym("LIST"), run);
        var args = new List<LispObject>(run) { tail };
        return MakeListFrom(Startup.Sym("LIST*"), args);
    }

    /// <summary>The value inside (QUOTE x), or null if FORM is not a QUOTE.</summary>
    private static LispObject? QuotedValue(LispObject form) =>
        form is Cons c && c.Car is Symbol s && ReferenceEquals(s, Startup.QUOTE)
        && c.Cdr is Cons rest && rest.Cdr is Nil
            ? rest.Car
            : null;

    /// <summary>(OP a1 a2 ...) from an operator and its argument forms.</summary>
    private static LispObject MakeListFrom(LispObject op, List<LispObject> args)
    {
        LispObject tail = Nil.Instance;
        for (int i = args.Count - 1; i >= 0; i--) tail = new Cons(args[i], tail);
        return new Cons(op, tail);
    }

    /// <summary>Reader macro function for , (CLHS 2.4.7).</summary>
    internal LispObject ReadComma(char _triggerChar)
    {
        if (s_backquoteLevel == 0 && !_readSuppress)
            throw MakeReaderError("Comma is not inside a backquote");
        var ch = Peek();
        // What follows a comma is read one backquote level out (CLHS 2.4.6): a comma in it with no
        // backquote left outside is an error, as in `,,a.
        s_backquoteLevel--;
        try
        {
            if (ch == '@')
            {
                ReadChar();
                var form = Read();
                return MakeList(Startup.UNQUOTE_SPLICING, form);
            }
            if (ch == '.')
            {
                ReadChar();
                var form = Read();
                return MakeList(Startup.UNQUOTE_NSPLICING, form);
            }
            var expr = Read();
            return MakeList(Startup.Sym("UNQUOTE"), expr);
        }
        finally { s_backquoteLevel++; }
    }

    /// <summary>Reader macro function for " (CLHS 2.4.5).</summary>
    internal LispObject ReadString(char _triggerChar)
    {
        // The characters go to a buffer the Reader keeps (taken while this string is read, so a nested read on
        // this Reader would use its own): no StringBuilder and its chunks for every string.
        var buf = _stringBuf ?? new char[64];
        _stringBuf = null;
        int n = 0;
        var rt = GetCurrentReadtable();
        int openLine = _line, openCol = Position - _lineStartPos;

        while (true)
        {
            int ch = ReadChar();
            if (ch == -1) throw MakeEndOfFileError(
                $"Unterminated string (the string opened at line {openLine}, column {openCol} has no closing quote)");
            if (ch == _triggerChar) break;
            if (rt.GetSyntaxType((char)ch) == SyntaxType.SingleEscape)
            {
                // CLHS 2.4.5: single-escape character causes the next character
                // to be included literally, regardless of what it is.
                ch = ReadChar();
                if (ch == -1) throw MakeEndOfFileError("Unterminated string escape");
            }
            if (n == buf.Length) System.Array.Resize(ref buf, n * 2);
            buf[n++] = (char)ch;
        }

        var text = new string(buf, 0, n);
        if (buf.Length <= 4096) _stringBuf = buf;
        return new LispString(text);
    }

    // ReadHash is no longer needed: '#' is handled via DispatchMacro + dispatch table.

    internal LispObject ReadArrayLiteral(int rank)
    {
        if (_readSuppress)
        {
            Read(); // consume contents
            return new Symbol("NIL");
        }

        if (rank < 0) throw MakeReaderError("#A requires the rank of the array: #nA");
        var contents = Read() ?? Nil.Instance;

        if (rank == 0)
        {
            // 0-dimensional array: #0A element (scalar)
            return new LispVector(new LispObject[] { contents }, Array.Empty<int>(), "T");
        }

        // The contents are a nest of sequences (lists, vectors, strings) RANK deep; the
        // innermost sequences hold the elements.
        var dims = new int[rank];
        for (int i = 0; i < rank; i++) dims[i] = -1;
        var flat = new List<LispObject>();
        CollectArrayContents(contents, dims, 0, rank, flat);
        for (int i = 0; i < rank; i++) if (dims[i] < 0) dims[i] = 0;
        return rank == 1
            ? new LispVector(flat.ToArray(), "T")
            : new LispVector(flat.ToArray(), dims, "T");
    }

    // The elements of a sequence, or null when OBJ is not a proper sequence.
    private static LispObject[]? ArraySequenceItems(LispObject obj)
    {
        switch (obj)
        {
            case Nil: return Array.Empty<LispObject>();
            case LispString str: return str.Value.Select(c => (LispObject)LispChar.Make(c)).ToArray();
            case LispVector { Rank: 1 } vec:
            {
                var elts = new LispObject[vec.Length];
                for (int j = 0; j < vec.Length; j++) elts[j] = vec[j];
                return elts;
            }
            case Cons:
            {
                var items = new List<LispObject>();
                var cur = obj;
                while (cur is Cons c) { items.Add(c.Car); cur = c.Cdr; }
                return cur is Nil ? items.ToArray() : null;
            }
            default: return null;
        }
    }

    private void CollectArrayContents(LispObject contents, int[] dims, int level, int rank, List<LispObject> flat)
    {
        var items = ArraySequenceItems(contents);
        if (items == null)
            throw MakeReaderError("#A: the contents are not a nest of sequences " + rank + " deep");
        if (dims[level] < 0) dims[level] = items.Length;
        else if (dims[level] != items.Length)
            throw MakeReaderError("#A: the contents are not a regular nest of sequences");
        if (level + 1 < rank)
            foreach (var item in items) CollectArrayContents(item, dims, level + 1, rank, flat);
        else
            flat.AddRange(items);
    }

    internal LispObject ReadStructureLiteral()
    {
        if (_readSuppress)
        {
            Read(); // consume the list
            return new Symbol("NIL");
        }

        // Read the list: (type-name :slot1 val1 :slot2 val2 ...)
        var list = Read();
        if (list is not Cons firstCons)
            throw MakeReaderError("#S requires a list argument");

        var typeName = firstCons.Car;
        if (typeName is not Symbol typeSymbol)
            throw MakeReaderError("#S requires a symbol as structure type name");

        if (typeSymbol == Startup.Sym("RANDOM-STATE"))
            return ReadRandomStateLiteral(firstCons.Cdr);

        // #S is a call to the standard constructor, as CLHS 2.4.8.13 says.
        var cls = Runtime.FindClassOrNil(typeSymbol) as LispClass;
        if (cls == null || !cls.IsStructureClass || cls.StructSlotNames == null)
            throw MakeReaderError($"#S: {typeSymbol.Name} is not a known structure type");
        var ctor = cls.StructKeywordConstructor;
        if (ctor == null)
            throw MakeReaderError($"#S: {typeSymbol.Name} does not have a standard constructor");

        var rest = firstCons.Cdr;
        var pairs = new List<(string key, LispObject value)>();

        while (rest is Cons pair)
        {
            var key = pair.Car;
            string keyName;
            if (key is Symbol keySym)
                keyName = keySym.Name;
            else if (key is LispString keyStr)
                keyName = CharCase.SimpleUpper(keyStr.Value);
            else if (key is LispChar keyChar)
                keyName = CharCase.SimpleUpper(keyChar.Value.ToString());
            else
                throw MakeReaderError($"#S: invalid slot name: {key}");

            rest = pair.Cdr;
            if (rest is not Cons valueCons)
                throw MakeReaderError($"#S: odd number of arguments after type name");

            pairs.Add((keyName, valueCons.Car));
            rest = valueCons.Cdr;
        }

        var args = new LispObject[pairs.Count * 2];
        for (int i = 0; i < pairs.Count; i++)
        {
            args[2 * i] = Startup.Keyword(pairs[i].key);
            args[2 * i + 1] = pairs[i].value;
        }
        return MultipleValues.Primary(Runtime.Funcall(ctor, args));
    }

    /// <summary>#S(RANDOM-STATE :STATE words), the form SBCL and dotcl print: the
    /// 627 (unsigned-byte 32) words of the state as a vector or a list.</summary>
    private LispObject ReadRandomStateLiteral(LispObject plist)
    {
        LispObject? state = null;
        for (var rest = plist; rest is Cons pair; )
        {
            if (pair.Cdr is not Cons valueCons)
                throw MakeReaderError("#S: odd number of arguments after type name");
            if (state == null && pair.Car is Symbol key && key.Name == "STATE")
                state = valueCons.Car;
            rest = valueCons.Cdr;
        }
        var words = new List<LispObject>();
        if (state is LispVector vec)
            for (int i = 0; i < vec.Length; i++) words.Add(vec[i]);
        else
            for (var cur = state; cur is Cons c; cur = c.Cdr) words.Add(c.Car);
        if (words.Count != LispRandomState.StateLength)
            throw MakeReaderError($"#S(RANDOM-STATE): :STATE must be {LispRandomState.StateLength} (unsigned-byte 32) words");
        var arr = new uint[words.Count];
        for (int i = 0; i < arr.Length; i++)
        {
            if (words[i] is not Fixnum f || f.Value < 0 || f.Value > uint.MaxValue)
                throw MakeReaderError($"#S(RANDOM-STATE): :STATE word {i} is not an (unsigned-byte 32)");
            arr[i] = (uint)f.Value;
        }
        if (arr[2] > 624)
            throw MakeReaderError("#S(RANDOM-STATE): the index word of :STATE is above 624");
        return LispRandomState.FromState(arr);
    }

    internal LispObject ReadShareLabel(int label)
    {
        // #n= obj: define shared structure label
        if (_readSuppress) { Read(); return Nil.Instance; }
        if (label == -1) throw MakeReaderError("#= requires a numeric label");
        // CLHS 2.4.8.15: a label is defined once in an object being read.
        if (ShareLabels.ContainsKey(label) || SharePlaceholders.ContainsKey(label))
            throw MakeReaderError($"Multiply defined label: #{label}=");
        // Pre-register a placeholder so self-references (#n#) during Read() can find it
        var ph = new SharePlaceholder(label);
        SharePlaceholders[label] = ph;
        var obj = Read();
        if (obj == ph)
        {
            SharePlaceholders.Remove(label);
            throw MakeReaderError($"Must label something more than just #{label}#");
        }
        ShareLabels[label] = obj;
        ph.Value = obj;
        SharePlaceholders.Remove(label);
        // Patch any structures containing this placeholder
        PatchPlaceholders(obj, ph, obj, new HashSet<object>());
        return obj;
    }

    /// <summary>
    /// Walk a structure and replace SharePlaceholder references with the actual object.
    /// </summary>
    private static void PatchPlaceholders(LispObject root, SharePlaceholder ph, LispObject replacement, HashSet<object> visited)
    {
        if (!visited.Add(root)) return;
        if (root is Cons cons)
        {
            if (cons.Car is SharePlaceholder p1 && p1 == ph)
                cons.Car = replacement;
            else
                PatchPlaceholders(cons.Car, ph, replacement, visited);
            if (cons.Cdr is SharePlaceholder p2 && p2 == ph)
                cons.Cdr = replacement;
            else
                PatchPlaceholders(cons.Cdr, ph, replacement, visited);
        }
        else if (root is LispVector vec)
        {
            for (int i = 0; i < vec.Length; i++)
            {
                if (vec[i] is SharePlaceholder p && p == ph)
                    vec[i] = replacement;
                else
                    PatchPlaceholders(vec[i], ph, replacement, visited);
            }
        }
        else if (LispStruct.TryAs(root, out var st))
        {
            for (int i = 0; i < st.SlotCount; i++)
            {
                if (st.GetSlot(i) is SharePlaceholder p && p == ph)
                {
                    st.SetSlot(i, replacement);
                }
                else
                    PatchPlaceholders(st.GetSlot(i), ph, replacement, visited);
            }
        }
        else if (root is LispInstance inst)
        {
            for (int i = 0; i < inst.Slots.Length; i++)
            {
                if (inst.Slots[i] is SharePlaceholder p && p == ph)
                    inst.Slots[i] = replacement;
                else if (inst.Slots[i] != null)
                    PatchPlaceholders(inst.Slots[i]!, ph, replacement, visited);
            }
        }
    }

    internal LispObject ReadShareRef(int label)
    {
        // #n#: reference to shared structure
        if (_readSuppress) return Nil.Instance;
        if (label == -1) throw MakeReaderError("## requires a numeric label");
        if (ShareLabels.TryGetValue(label, out var obj))
            return obj;
        // A placeholder exists only while the matching #n= is being read, which is
        // what makes (#1=(a . #1#)) work: READSHARELABEL registers it before it
        // reads the body. Finding one here means the reference is inside its own
        // label's object.
        if (SharePlaceholders.TryGetValue(label, out var ph))
            return ph;
        // Otherwise the label has not been used yet. CLHS 2.4.8.16 allows #n# only
        // where #n= has ALREADY labelled an object, so this is an error -- and it
        // has to be one here rather than a placeholder invented on demand. Such a
        // placeholder escaped into the caller's structure: for "#1#" alone it came
        // back as the object itself, and for "(#1# #1=(a))" it stayed in the list
        // unpatched, because PATCHPLACEHOLDERS walks the object just read and the
        // enclosing list is still being built. It printed as (A) while failing
        // CONSP and erroring on CAR.
        throw MakeReaderError($"#{label}# has no matching #{label}=");
    }

    internal LispObject ReadBitVector(int numArg = -1)
    {
        // #*0110... -> bit vector (LispVector of Fixnum 0/1)
        // #n*01... -> bit vector of length n, fill remaining with last bit
        if (_readSuppress)
        {
            // In suppress mode, consume all constituent characters (not just 0/1)
            while (true)
            {
                int ch = Peek();
                if (ch == -1 || IsTerminating(ch)) break;
                ReadChar();
            }
            return Nil.Instance;
        }
        var bits = new System.Collections.Generic.List<LispObject>();
        while (true)
        {
            int ch = Peek();
            if (ch == '0') { ReadChar(); bits.Add(Fixnum.Make(0)); }
            else if (ch == '1') { ReadChar(); bits.Add(Fixnum.Make(1)); }
            else if (ch != -1 && !IsTerminating(ch))
            {
                // Non-bit constituent character (e.g., '2'): signal error
                throw MakeReaderError($"Invalid bit character '{(char)ch}' in bit vector");
            }
            else break;
        }
        if (numArg >= 0)
        {
            int length = numArg;
            if (bits.Count > length)
                throw MakeReaderError($"Bit vector has {bits.Count} bits but #n* specified length {length}");
            if (bits.Count < length)
            {
                if (bits.Count == 0)
                    throw MakeReaderError($"Bit vector #n* with length {length} requires at least one bit");
                var fill = bits[bits.Count - 1];
                while (bits.Count < length)
                    bits.Add(fill);
            }
        }
        return new LispVector(bits.ToArray(), "BIT");
    }

    internal LispObject ReadPathnameShorthand()
    {
        // #P"..." -> pathname object
        var str = Read();
        if (_readSuppress) return new Symbol("NIL");
        string? nameStr = null;
        if (str is LispString s)
            nameStr = s.Value;
        else if (str is LispVector vec && vec.IsCharVector)
            nameStr = vec.ToCharString();
        if (nameStr != null)
            return Runtime.FromNamestring(nameStr);
        throw MakeReaderError($"#P requires a string argument, got: {str}");
    }

    internal LispObject? ReadReadTimeEval()
    {
        // #. form: read and evaluate at read time
        // CLHS 2.4.8.6: signal reader-error if *read-eval* is NIL
        // CLHS *read-suppress*: a skipped form is parsed, never evaluated
        if (_readSuppress)
        {
            if (PeekSkipWhitespaceOnly() == -1)
                throw MakeEndOfFileError("EOF after #.");
            Read();
            return new Symbol("NIL");
        }
        var readEvalSym = Startup.Sym("*READ-EVAL*");
        var readEval = DynamicBindings.Get(readEvalSym);
        if (readEval is Nil)
            throw MakeReaderError("#. is not allowed when *READ-EVAL* is NIL");
        // Signal end-of-file if EOF is encountered
        if (PeekSkipWhitespaceOnly() == -1)
            throw MakeEndOfFileError("EOF after #.");
        var form = Read();
        var value = Runtime.Eval(form);
        // A reader macro that produces NO values has read no object at all, and
        // the reader carries on as if the characters had been whitespace -- the
        // same answer a comment gives (CLHS 2.2: a macro function returning zero
        // values makes the reader start over). Taking the primary value here
        // instead turned `#.(values)` into NIL, so a form that meant "nothing"
        // contributed a NIL to whatever list it sat in.
        //
        // metacopy writes its DEFPACKAGE that way:
        //
        //     (:use #:common-lisp #:moptilities #:metacopy-system
        //           #.(if *load-with-contextl* '#:contextl (values)))
        //
        // and the NIL became a package designator, failing the load with
        // "USE-PACKAGE: no package named NIL".
        if (value is MvReturn mv && mv.Count == 0)
        {
            // Evaluating the form left the values count at zero. Nothing outside
            // the reader asked for that -- READ returns one object -- and leaving
            // it set made the count leak into whatever the caller did next, so a
            // later (multiple-value-list (handler-case ...)) saw no values at all.
            MultipleValues.Reset();
            return null;
        }
        // Otherwise #. contributes only the primary value; unwrap MvReturn so it
        // does not leak into source data.
        return MultipleValues.Primary(value);
    }

    internal LispObject ReadFunctionShorthand()
    {
        // #'name -> (FUNCTION name)
        // Signal end-of-file if EOF is encountered
        if (PeekSkipWhitespaceOnly() == -1)
            throw MakeEndOfFileError("EOF after #'");
        var name = Read();
        return MakeList(Startup.Sym("FUNCTION"), name);
    }

    internal LispObject ReadCharacterLiteral()
    {
        // #\x, #\Space, #\SOFT HYPHEN, #\L B BAR SYMBOL, #\GREEK CAPITAL LETTER ALPHA WITH OXIA, ...
        // Algorithm: read the first char; if not followed by anything interesting, return it.
        // Otherwise read all space-separated words eagerly, then find the LONGEST name match.
        // This handles both single-word standard names (Space, Newline) and multi-word UCD
        // names, including those where a shorter prefix is also a valid name.
        int first = ReadChar();
        if (first == -1) throw MakeEndOfFileError("Unexpected end of input in character literal");

        int peeked = Peek();

        // Quick return: single char followed by a non-space terminator or EOF
        // (e.g. #\L) or #\L" or #\L;: never the start of a multi-word name)
        if (peeked == -1 || (IsTerminating(peeked) && peeked != ' '))
            return _readSuppress ? (LispObject)Nil.Instance : LispChar.Make((char)first);

        // Build the first word:
        // - if next is a constituent (non-terminating, non-whitespace), read until terminator
        // - if next is a space, first word is just the single initial char
        string firstName;
        if (!IsTerminating(peeked))
        {
            var sb = new StringBuilder();
            sb.Append((char)first);
            while (true)
            {
                int next = Peek();
                if (next == -1 || IsTerminating(next)) break;
                ReadChar();
                if (next == '\\')
                {
                    // A single escape inside the name: the next character is taken literally.
                    int escaped = ReadChar();
                    if (escaped == -1) throw MakeEndOfFileError("Unexpected end of input in character literal");
                    sb.Append((char)escaped);
                    continue;
                }
                sb.Append((char)next);
            }
            firstName = sb.ToString();
        }
        else
        {
            // peeked == ' ' (the only remaining case after the quick-return above)
            firstName = ((char)first).ToString();
        }

        if (_readSuppress) return Nil.Instance;

        // Whitespace that ends the name ends the token: READ discards it, as after a symbol.
        int after = Peek();
        if (after == ' ' || after == '\n' || after == '\t' || after == '\r' || after == '\f')
            WhitespaceTerminated = true;

        // The character name is the single constituent token in firstName (read up to
        // the first whitespace/terminator/EOF, which was only peeked: not consumed).
        // Per CLHS, #\ reads ONE token; space-separated multi-word names are not #\
        // syntax. Multi-glyph UCD names print with underscores (#\LATIN_SMALL_LETTER_A)
        // and name-char accepts those, so they still round-trip. Resolving from one
        // token, rather than scanning ahead over space-separated words and pushing the
        // surplus back, avoids over-reading, which desynced custom dispatch and
        // concatenated-stream readers (the look-ahead was consumed from the underlying
        // stream but the push-back went to a buffer the enclosing read couldn't see).
        if (firstName.Length == 1)
            return LispChar.Make(firstName[0]);
        var named = Runtime.NameChar(firstName);
        if (named.HasValue)
            return LispChar.Make(named.Value);
        throw MakeReaderError($"Unknown character name: {firstName}");
    }

    internal LispObject ReadVector(int numArg = -1)
    {
        Runtime.StackGuard("READ");
        // #( ... ) -> vector
        // #n( ... ) -> vector of length n, fill remaining with last element
        var items = new List<LispObject>();
        while (true)
        {
            SkipWhitespace();
            if (Peek() == ')')
            {
                ReadChar();
                break;
            }
            if (Peek() == -1) throw MakeEndOfFileError("Unterminated vector literal");
            var item = ReadStep1();
            if (item != null)
                items.Add(item);
        }
        if (_readSuppress) return Nil.Instance;
        if (numArg >= 0)
        {
            int length = numArg;
            if (items.Count > length)
                throw MakeReaderError($"Vector has {items.Count} elements but #n( specified length {length}");
            if (items.Count < length)
            {
                if (items.Count == 0)
                    throw MakeReaderError($"Cannot fill vector of length {length} with no elements");
                var fill = items[items.Count - 1];
                while (items.Count < length)
                    items.Add(fill);
            }
        }
        return new LispVector(items.ToArray());
    }

    internal LispObject? ReadBlockComment()
    {
        // #| ... |#: nested block comments; produces no value
        int depth = 1;
        while (depth > 0)
        {
            int ch = ReadChar();
            if (ch == -1) throw MakeEndOfFileError("Unterminated block comment");
            if (ch == '#' && Peek() == '|')
            {
                ReadChar();
                depth++;
            }
            else if (ch == '|' && Peek() == '#')
            {
                ReadChar();
                depth--;
            }
        }
        return null;
    }

    internal LispObject ReadUninterned()
    {
        // #:name -> uninterned symbol (token already uppercased by ReadToken)
        var token = ReadToken();
        if (GetCurrentReadtable().Case == ReadtableCase.Invert) ApplyInvertCase(token);
        if (_readSuppress) return Nil.Instance;
        // CLHS 2.4.8.5: uninterned symbols must not contain a package prefix
        int colonPos = token.FindUnescapedColon();
        if (colonPos > 0)
            throw MakeReaderError("Uninterned symbol contains a package marker");
        // A token that reads as a number is not a symbol name (SBCL: reader error).
        if (!token.HasEscaped && IsPlainInteger(token.ToString(), GetReadBase()))
            throw MakeReaderError("#: needs a symbol name, not the integer " + token);
        return new Symbol(token.ToString());
    }

    internal LispObject? ReadFeature(bool positive)
    {
        // #+feature form  or  #-feature form
        // CLHS 2.4.8.17: feature expression is read with *package* bound to KEYWORD
        var pkgSym = Startup.Sym("*PACKAGE*");
        DynamicBindings.Push(pkgSym, Package.FindPackage("KEYWORD")!);
        LispObject feature;
        // The expression is read for real even inside a skipped form (it is evaluated there too).
        var suppressedOuter = _readSuppress;
        var rsOuterSym = Startup.Sym("*READ-SUPPRESS*");
        if (suppressedOuter) { _readSuppress = false; DynamicBindings.Push(rsOuterSym, Nil.Instance); }
        try { feature = Read(); }
        finally
        {
            DynamicBindings.Pop(pkgSym);
            if (suppressedOuter) { DynamicBindings.Pop(rsOuterSym); _readSuppress = true; }
        }
        // Inside a form that is being skipped the expression is still evaluated, as in SBCL, so a
        // nested #+ / #- tells whether it yields a form (a true test: the skipped form is that
        // form) or nothing (a false test: the reader goes on to the next object, which is skipped
        // too). Only the result matters there: nothing is recorded, and a malformed expression
        // counts as false.
        bool hasFeature;
        if (suppressedOuter)
        {
            var savedLenient = _featureLenient;
            _featureLenient = true;
            try { hasFeature = EvaluateFeature(feature, false); }
            finally { _featureLenient = savedLenient; }
        }
        else hasFeature = EvaluateFeature(feature, true);
        bool shouldInclude = positive ? hasFeature : !hasFeature;

        if (shouldInclude)
            return Read();

        // Feature not matched: read in suppressed mode (tolerates unknown packages).
        // Must bind the Lisp *READ-SUPPRESS* dynamic variable in addition to the C# field,
        // so that Lisp reader macros (e.g. Coalton's readtable open-paren handler) also see
        // suppression and skip eclector-based parsing of the excluded form.
        var saved = _readSuppress;
        _readSuppress = true;
        var rsSym = Startup.Sym("*READ-SUPPRESS*");
        DynamicBindings.Push(rsSym, T.Instance);
        try { Read(); }
        finally { _readSuppress = saved; DynamicBindings.Pop(rsSym); }
        return null;
    }

    /// <summary>
    /// Recursively evaluate a feature expression:
    ///   symbol        -> Startup.HasFeature(name)
    ///   (OR f1 f2 ..) -> any sub-feature matches
    ///   (AND f1 f2..) -> all sub-features match
    ///   (NOT f)       -> sub-feature does not match
    /// </summary>
    // Inside a skipped form a malformed feature expression is not an error: it is false, quietly
    // (a condition would be signalled before any catch could see it).
    private bool _featureLenient;
    private bool FeatureError(string message)
    {
        if (_featureLenient) return false;
        throw MakeReaderError(message);
    }

    private bool EvaluateFeature(LispObject feature, bool record = false)
    {
        if (feature is Symbol sym)
        {
            // Check the *features* dynamic variable (CLHS 24.1.2.1)
            // The feature reader reads feature names in the KEYWORD package.
            // Match: same name (string=) AND same home package (so CL-TEST::X
            // does not match #+X which is read as :X in keyword package).
            var featuresSym = Startup.Sym("*FEATURES*");
            var featuresList = DynamicBindings.Get(featuresSym);
            var cur = featuresList;
            while (cur is Cons c)
            {
                if (c.Car is Symbol fs
                    && string.Equals(fs.Name, sym.Name, StringComparison.Ordinal)
                    && ReferenceEquals(fs.HomePackage, sym.HomePackage))
                {
                    if (record) HostFeatures.NoteAtom(sym.Name, true);
                    return true;
                }
                cur = c.Cdr;
            }
            if (record) HostFeatures.NoteAtom(sym.Name, false);
            return false;
        }

        // The empty list is the symbol NIL, which is never a feature: plain false.
        if (feature is Nil)
        {
            if (record) HostFeatures.NoteAtom("NIL", false);
            return false;
        }

        // CLHS 24.1.2.1: a feature expression is a symbol, (and x*), (or x*) or (not x).
        // Like SBCL, only the parts evaluation reaches are checked, so a short-circuited
        // operand (an implementation's own operator behind a feature test) is not an error.
        if (feature is Cons cons && cons.Car is Symbol op)
        {
            var name = CharCase.SimpleUpper(op.Name);
            switch (name)
            {
                case "OR":
                {
                    LispObject rest = cons.Cdr;
                    while (rest is Cons c)
                    {
                        if (EvaluateFeature(c.Car, record)) return true;
                        rest = c.Cdr;
                    }
                    if (rest is not Nil) return FeatureError($"Malformed feature expression: {feature}");
                    return false;
                }
                case "AND":
                {
                    LispObject rest = cons.Cdr;
                    while (rest is Cons c)
                    {
                        if (!EvaluateFeature(c.Car, record)) return false;
                        rest = c.Cdr;
                    }
                    if (rest is not Nil) return FeatureError($"Malformed feature expression: {feature}");
                    return true;
                }
                case "NOT":
                {
                    if (cons.Cdr is Cons nc && nc.Cdr is Nil)
                        return !EvaluateFeature(nc.Car, record);
                    return FeatureError($"Malformed feature expression: (NOT) takes exactly one operand: {feature}");
                }
            }
            return FeatureError($"Unknown operator {op.Name} in feature expression {feature}");
        }

        return FeatureError($"Malformed feature expression: {feature}");
    }

    internal LispObject ReadComplex()
    {
        if (_readSuppress)
        {
            Read(); // consume the (real imag) list
            return Nil.Instance;
        }
        // #C(real imag)
        SkipWhitespace();
        if (ReadChar() != '(') throw MakeReaderError("Expected ( after #C");
        var real = Read();
        var imag = Read();
        SkipWhitespace();
        if (ReadChar() != ')') throw MakeReaderError("Expected ) in #C(...)");

        if (real is LispComplex || imag is LispComplex)
        {
            var bad = real is LispComplex ? real : imag;
            throw new LispErrorException(new LispTypeError(
                $"#C: {bad} is not of type REAL", bad, Startup.Sym("REAL")));
        }

        if (real is not Number rn || imag is not Number im)
            throw MakeReaderError("#C requires numeric arguments");

        return Arithmetic.MakeComplexPublic(rn, im);
    }

    internal LispObject ReadRadixNumber(int radix)
    {
        if (!_readSuppress && (radix < 2 || radix > 36))
            throw MakeReaderError($"Illegal radix for #R: {radix} (must be 2 to 36)");
        var token = ReadTokenString();
        if (_readSuppress) return Nil.Instance;
        try
        {
            int slashPos = token.IndexOf('/');
            if (slashPos >= 0)
            {
                var numStr = token.Substring(0, slashPos);
                var denStr = token.Substring(slashPos + 1);
                if (denStr.Length > 0 && (denStr[0] == '+' || denStr[0] == '-'))
                    throw MakeReaderError($"Ratio denominator must not carry a sign: {token}");
                var num = ParseIntegerRadix(numStr, radix);
                var den = ParseIntegerRadix(denStr, radix);
                if (den == 0)
                    throw MakeReaderError($"Zero denominator in ratio: {token}");
                return (Number)Ratio.Make(num, den);
            }
            var value = ParseIntegerRadix(token, radix);
            return Bignum.MakeInteger(value);
        }
        catch
        {
            throw MakeReaderError($"Invalid base-{radix} number: {token}");
        }
    }

    private static BigInteger ParseIntegerRadix(string token, int radix)
    {
        bool negative = false;
        int start = 0;
        if (token.Length > 0 && token[0] == '-') { negative = true; start = 1; }
        else if (token.Length > 0 && token[0] == '+') { start = 1; }
        if (start >= token.Length)
            throw new FormatException("No digits in integer token");

        // Digits accumulate in a long while they fit; a long decimal number is then handed to
        // BigInteger.Parse in one piece, any other base goes on digit by digit.
        long small = 0;
        BigInteger result = 0;
        bool big = false;
        for (int i = start; i < token.Length; i++)
        {
            int digit = DigitValue(token[i]);
            if (digit < 0 || digit >= radix)
                throw new FormatException($"Invalid digit '{token[i]}' for base {radix}");
            if (!big)
            {
                if (small <= (long.MaxValue - digit) / radix) { small = small * radix + digit; continue; }
                big = true;
                if (radix == 10)
                {
                    for (int k = i; k < token.Length; k++)
                        if (token[k] < '0' || token[k] > '9')
                            throw new FormatException($"Invalid digit '{token[k]}' for base {radix}");
                    result = BigInteger.Parse(token.Substring(start), System.Globalization.CultureInfo.InvariantCulture);
                    return negative ? -result : result;
                }
                result = new BigInteger(small) * radix + digit;
            }
            else result = result * radix + digit;
        }
        if (!big) result = small;

        return negative ? -result : result;
    }

    private static int DigitValue(char c)
    {
        if (c >= '0' && c <= '9') return c - '0';
        if (c >= 'a' && c <= 'z') return c - 'a' + 10;
        if (c >= 'A' && c <= 'Z') return c - 'A' + 10;
        return -1;
    }

    private LispObject ReadAtom()
    {
        var token = ReadToken();
        if (GetCurrentReadtable().Case == ReadtableCase.Invert) ApplyInvertCase(token);
        if (token.Length == 0)
        {
            if (_readSuppress) return Nil.Instance;
            throw MakeReaderError("Empty token");
        }

        var tokenStr = token.ToString();

        // Skip number parsing when token has escaped chars;
        // in CL, |123| is a symbol named "123", not the number 123.
        if (!token.HasEscaped && TryParseNumber(tokenStr, out var number))
        {
            ReleaseToken(token);
            return number;
        }

        // It's a symbol
        var symbol = ParseSymbol(token, tokenStr);
        ReleaseToken(token);
        return symbol;
    }

    /// <summary>
    /// Accumulate a token per CLHS 2.2 steps 7-9.
    /// Returns a Token with per-character escape tracking.
    /// </summary>
    private Token ReadToken()
    {
        var token = RentToken();
        bool inEscape = false; // inside |...| (odd multiple escapes = step 9)

        while (true)
        {
            int ch = Peek();

            if (inEscape)
            {
                // Step 9: odd multiple escapes
                if (ch == -1) throw MakeEndOfFileError("Unterminated escape in token");
                if (ch == '|')
                {
                    ReadChar();
                    inEscape = false; // back to step 8
                    continue;
                }
                if (ch == '\\')
                {
                    // Single escape inside multiple escape
                    ReadChar();
                    ch = ReadChar();
                    if (ch == -1) throw MakeEndOfFileError("Unterminated escape in token");
                    token.Chars.Add(new TokenChar((char)ch, true));
                    token.HasEscaped = true;
                    continue;
                }
                ReadChar();
                token.HasEscaped = true;
                token.Chars.Add(new TokenChar((char)ch, true)); // case-preserved, escaped
                continue;
            }

            // Step 8: even multiple escapes
            if (ch == '|')
            {
                ReadChar();
                inEscape = true;
                token.HasEscaped = true; // even empty || counts as escaped
                continue;
            }

            if (ch == '\\')
            {
                // Single escape
                ReadChar();
                ch = ReadChar();
                if (ch == -1) throw MakeEndOfFileError("Unterminated escape in token");
                token.HasEscaped = true;
                token.Chars.Add(new TokenChar((char)ch, true)); // case-preserved, escaped
                continue;
            }

            if (IsTerminating(ch)) break;
            if (ch == -1) break;
            ReadChar();
            // Constituent: apply readtable case (default upcase)
            var currentRt = GetCurrentReadtable();
            token.Chars.Add(new TokenChar(currentRt.ApplyCase((char)ch), false));
        }

        return token;
    }

    /// <summary>Legacy wrapper for callers that only need the string.</summary>
    private string ReadTokenString()
    {
        var token = ReadToken();
        return token.ToString();
    }

    private bool TryParseNumber(string token, out Number result)
    {
        result = null!;
        if (token.Length == 0) return false;

        int readBase = GetReadBase();
        // In base 10 a number starts with a digit, a sign or a dot; any other first character is a symbol, and
        // none of the shapes below (ratio, float, decimal) can match it.
        if (readBase == 10)
        {
            char c0 = token[0];
            if (!((c0 >= '0' && c0 <= '9') || c0 == '+' || c0 == '-' || c0 == '.')) return false;
        }
        // The commonest token: an optional sign and up to 18 decimal digits, in base 10.
        if (readBase == 10 && token.Length <= 19)
        {
            int n = token.Length, i = 0;
            bool neg = false;
            if (token[0] == '-' || token[0] == '+') { neg = token[0] == '-'; i = 1; }
            if (i < n && n - i <= 18)
            {
                long v = 0;
                int j = i;
                for (; j < n; j++)
                {
                    int d = token[j] - '0';
                    if ((uint)d > 9) break;
                    v = v * 10 + d;
                }
                if (j == n) { result = Fixnum.Make(neg ? -v : v); return true; }
            }
        }
        var upper = CharCase.SimpleUpper(token);

        // Trailing dot means integer in CL (e.g., "10." = 10)
        // Per CLHS, trailing dot forces base 10 interpretation
        if (upper.Length > 1 && upper[^1] == '.' && IsAllDigitsInBase(upper[..^1], 10))
        {
            if (BigInteger.TryParse(upper[..^1], System.Globalization.NumberStyles.Integer, System.Globalization.CultureInfo.InvariantCulture, out var iv))
            {
                result = (Number)Bignum.MakeInteger(iv);
                return true;
            }
        }

        // Ratio: N/D: uses *read-base*
        int slashPos = upper.IndexOf('/');
        if (slashPos > 0 && slashPos < upper.Length - 1 && !upper[(slashPos + 1)..].Contains('/'))
        {
            var numPart = upper[..slashPos];
            var denPart = upper[(slashPos + 1)..];
            // [sign] digits+ / digits+ : only the numerator takes a sign (CLHS 2.3.1.1)
            if (IsAllDigitsInBase(numPart, readBase) && IsAllDigitsInBase(denPart, readBase)
                && denPart[0] != '+' && denPart[0] != '-')
            {
                BigInteger num = 0, den = 0;
                bool parsed = false;
                try
                {
                    num = ParseIntegerRadix(numPart, readBase);
                    den = ParseIntegerRadix(denPart, readBase);
                    parsed = true;
                }
                catch { }
                if (parsed)
                {
                    // Throw reader-error OUTSIDE try-catch so handler-case can catch it
                    if (den == 0)
                        throw MakeReaderError($"Zero denominator in ratio: {token}");
                    result = (Number)Ratio.Make(num, den);
                    return true;
                }
            }
        }

        // Integer: uses *read-base* (check before floats so that hex digits
        // like D/E/F are not misinterpreted as float exponent markers)
        if (IsAllDigitsInBase(upper, readBase))
        {
            try
            {
                var bv = ParseIntegerRadix(upper, readBase);
                result = (Number)Bignum.MakeInteger(bv);
                return true;
            }
            catch { }
        }

        // Decimal: [sign] digit* . digit* m [sign] digit+ . The point is required, so no *READ-BASE*
        // can make the token an integer (M is a digit from base 23), and the digits are always
        // base 10. A token of this shape that is not a decimal that fits is a reader error.
        if (upper.IndexOf('M') > 0 && upper.IndexOf('.') >= 0 && TryParseDecimalLiteral(upper, token, out result))
            return true;

        // Float with exponent markers: d, f, s, l, e
        // Floats are always base 10 per CLHS
        if (HasExponentMarker(upper))
        {
            if (TryParseFloat(upper, out result))
                return true;
        }

        // Float with decimal point (no exponent marker)
        // Floats are always base 10 per CLHS
        if (upper.Contains('.') && !upper.EndsWith('.'))
        {
            // A single-float is parsed straight to a float, as TryParseFloat does for a token with an
            // exponent marker: through a double a decimal just above a halfway point rounds twice.
            if (!IsDefaultFloatDouble()
                && float.TryParse(token, System.Globalization.NumberStyles.Float,
                    System.Globalization.CultureInfo.InvariantCulture, out var sv))
            {
                if (float.IsInfinity(sv))
                    throw MakeReaderError($"Float overflow in token: {token}");
                result = new SingleFloat(sv);
                return true;
            }
            if (double.TryParse(token, System.Globalization.NumberStyles.Float,
                    System.Globalization.CultureInfo.InvariantCulture, out var dv))
            {
                // No exponent marker: use *read-default-float-format*
                result = MakeFloatOrThrow(dv, IsDefaultFloatDouble(), token);
                return true;
            }
        }

        return false;
    }

    /// <summary>The decimal literal [sign] digit* . digit* M [sign] digit+ (TOKEN upper-cased).
    /// The value is the mantissa times 10 to the exponent; the scale is the number of fraction
    /// digits less the exponent, never below 0, so 1.50M0 keeps its trailing zero (scale 2) and
    /// 1.50M1 is 15.0 (scale 1). A value that does not fit a System.Decimal, or a scale over 28
    /// (digits would be lost), is a reader error.</summary>
    private bool TryParseDecimalLiteral(string upper, string token, out Number result)
    {
        result = null!;
        int i = 0, n = upper.Length;
        bool neg = false;
        if (upper[i] == '+' || upper[i] == '-') { neg = upper[i] == '-'; i++; }
        int intStart = i;
        while (i < n && upper[i] >= '0' && upper[i] <= '9') i++;
        int intDigits = i - intStart;
        if (i >= n || upper[i] != '.') return false;
        i++;
        int fracStart = i;
        while (i < n && upper[i] >= '0' && upper[i] <= '9') i++;
        int fracDigits = i - fracStart;
        if (intDigits + fracDigits == 0) return false;
        if (i >= n || upper[i] != 'M') return false;
        i++;
        bool expNeg = false;
        if (i < n && (upper[i] == '+' || upper[i] == '-')) { expNeg = upper[i] == '-'; i++; }
        int expStart = i;
        while (i < n && upper[i] >= '0' && upper[i] <= '9') i++;
        if (i != n || i == expStart) return false;
        string mantDigits = upper.Substring(intStart, intDigits) + upper.Substring(fracStart, fracDigits);
        BigInteger mant = BigInteger.Parse(mantDigits, System.Globalization.CultureInfo.InvariantCulture);
        if (!BigInteger.TryParse(upper.Substring(expStart), System.Globalization.NumberStyles.None,
                System.Globalization.CultureInfo.InvariantCulture, out var expAbs) || expAbs > 1000)
            throw MakeReaderError($"Decimal exponent out of range: {token}");
        int exp = (int)expAbs * (expNeg ? -1 : 1);
        int scale = fracDigits - exp;
        if (scale < 0) { mant *= BigInteger.Pow(10, -scale); scale = 0; }
        if (scale > 28)
            throw MakeReaderError($"Decimal literal would lose digits (scale over 28): {token}");
        if (mant > (BigInteger.One << 96) - 1)
            throw MakeReaderError($"Decimal literal out of range: {token}");
        var words = new uint[3];
        var bytes = mant.ToByteArray();
        for (int b = 0; b < bytes.Length && b < 12; b++)
            words[b / 4] |= (uint)bytes[b] << (8 * (b % 4));
        result = new LispDecimal(new decimal((int)words[0], (int)words[1], (int)words[2], neg && !mant.IsZero, (byte)scale));
        return true;
    }

    private static bool IsAllDigits(string s)
    {
        return IsAllDigitsInBase(s, 10);
    }

    private static bool IsAllDigitsInBase(string s, int radix)
    {
        if (s.Length == 0) return false;
        int start = (s[0] == '+' || s[0] == '-') ? 1 : 0;
        if (start >= s.Length) return false;
        for (int i = start; i < s.Length; i++)
        {
            int dv = DigitValue(s[i]);
            if (dv < 0 || dv >= radix) return false;
        }
        return true;
    }

    // An optional sign and digits of the radix, nothing else (a trailing dot, a ratio and a float
    // stay symbols after #:, as in SBCL).
    private static bool IsPlainInteger(string s, int radix)
    {
        int i = (s.Length > 0 && (s[0] == '+' || s[0] == '-')) ? 1 : 0;
        if (i >= s.Length) return false;
        for (; i < s.Length; i++)
        {
            int dv = DigitValue(s[i]);
            if (dv < 0 || dv >= radix) return false;
        }
        return true;
    }

    private static int GetReadBase()
    {
        var readBaseSym = Startup.Sym("*READ-BASE*");
        LispObject val;
        LispObject? value = null;
        if (DynamicBindings.TryGet(readBaseSym, out val)) value = val;
        else if (readBaseSym.IsBound) value = readBaseSym.Value;
        if (value == null) return 10;
        // CLHS 2.2: the value of *READ-BASE* is an integer from 2 to 36.
        if (value is Fixnum f && f.Value >= 2 && f.Value <= 36) return (int)f.Value;
        throw new LispErrorException(new LispTypeError(
            "*READ-BASE* is not an integer between 2 and 36", value,
            Runtime.List(Startup.Sym("INTEGER"), Fixnum.Make(2), Fixnum.Make(36))));
    }

    private static bool HasExponentMarker(string token)
    {
        for (int i = 1; i < token.Length; i++)
        {
            char c = token[i];
            if (c == 'D' || c == 'F' || c == 'S' || c == 'L' || c == 'E')
            {
                // Must be preceded by a digit or dot
                char prev = token[i - 1];
                if (char.IsDigit(prev) || prev == '.')
                    return true;
            }
        }
        return false;
    }

    private bool TryParseFloat(string token, out Number result)
    {
        result = null!;

        // Find exponent marker and replace with E for parsing
        // CLHS 2.3.1.1: exponent markers determine float type:
        //   S/F -> single-float, D/L -> double-float, E -> *read-default-float-format*
        //   No marker -> *read-default-float-format*
        bool hasExplicitMarker = false;
        bool isDouble = false;
        var normalized = new StringBuilder(token.Length);

        for (int i = 0; i < token.Length; i++)
        {
            char c = token[i];
            if ((c == 'D' || c == 'L') && i > 0 && (char.IsDigit(token[i - 1]) || token[i - 1] == '.'))
            {
                hasExplicitMarker = true;
                isDouble = true;
                normalized.Append('E');
            }
            else if ((c == 'F' || c == 'S') && i > 0 && (char.IsDigit(token[i - 1]) || token[i - 1] == '.'))
            {
                hasExplicitMarker = true;
                isDouble = false;
                normalized.Append('E');
            }
            else if (c == 'E' && i > 0 && (char.IsDigit(token[i - 1]) || token[i - 1] == '.'))
            {
                hasExplicitMarker = true;
                // E uses *read-default-float-format*
                isDouble = IsDefaultFloatDouble();
                normalized.Append('E');
            }
            else
            {
                normalized.Append(c);
            }
        }

        // No exponent marker: use *read-default-float-format*
        if (!hasExplicitMarker)
            isDouble = IsDefaultFloatDouble();

        // A single-float is parsed straight to a float: going through a double first
        // rounds twice, and a decimal just above a halfway point lands on the tie
        // and then rounds to even, the wrong way.
        if (!isDouble
            && float.TryParse(normalized.ToString(), System.Globalization.NumberStyles.Float,
                System.Globalization.CultureInfo.InvariantCulture, out var fv))
        {
            if (float.IsInfinity(fv))
                throw MakeReaderError($"Float overflow in token: {token}");
            result = new SingleFloat(fv);
            return true;
        }

        if (isDouble
            && double.TryParse(normalized.ToString(), System.Globalization.NumberStyles.Float,
                System.Globalization.CultureInfo.InvariantCulture, out var dv))
        {
            result = MakeFloatOrThrow(dv, isDouble, token);
            return true;
        }

        return false;
    }

    // A literal out of range signals READER-ERROR; arithmetic still gives infinities.
    private Number MakeFloatOrThrow(double value, bool isDouble, string token)
    {
        if (double.IsInfinity(value))
            throw MakeReaderError($"Float overflow in token: {token}");
        if (isDouble)
            return new DoubleFloat(value);
        var single = (float)value;
        if (float.IsInfinity(single))
            throw MakeReaderError($"Float overflow in token: {token}");
        return new SingleFloat(single);
    }

    /// <summary>Check if *read-default-float-format* is double-float or long-float.</summary>
    /// <summary>
    /// Check if a character has the "invalid" constituent trait per CLHS 2.1.4.2 Figure 2-8.
    /// These characters signal reader-error when encountered as constituents.
    /// </summary>
    private static bool HasInvalidConstituentTrait(char ch)
    {
        return ch == '\b'   // Backspace
            || ch == '\t'   // Tab
            || ch == '\n'   // Newline/Linefeed
            || ch == '\f'   // Page
            || ch == '\r'   // Return
            || ch == ' '    // Space
            || ch == '\x7F'; // Rubout/DEL
    }

    private static bool IsDefaultFloatDouble()
    {
        var sym = Startup.Sym("*READ-DEFAULT-FLOAT-FORMAT*");
        var val = DynamicBindings.Get(sym);
        if (val is Symbol s)
        {
            var name = s.Name;
            return name == "DOUBLE-FLOAT" || name == "LONG-FLOAT";
        }
        return false; // default: single-float
    }

    /// <summary>
    /// Interpret a token as a symbol per CLHS 2.3.5.
    /// Only unescaped colons are package markers.
    /// </summary>
    // TOKENSTR: the token's string when the caller already built it (READ-ATOM
    // needs it for number parsing), so the unqualified-symbol path does not build
    // the same string a second time for every symbol read.
    /// <summary>Is there an unescaped package marker at or after FROM? A symbol token has at most one
    /// marker or two adjacent ones (CLHS 2.3.5), so one after the name started is a reader error.</summary>
    private static bool HasUnescapedColonFrom(Token token, int from)
    {
        for (int i = from; i < token.Length; i++)
            if (token.Chars[i].Ch == ':' && !token.Chars[i].Escaped) return true;
        return false;
    }

    private LispObject ParseSymbol(Token token, string? tokenStr = null)
    {
        // Find first unescaped colon
        int colonPos = token.FindUnescapedColon();

        // Keyword :NAME: unescaped colon at position 0
        // ::NAME (double-colon at start) is also treated as keyword :NAME per most impls
        if (colonPos == 0)
        {
            int nameStart = 1;
            if (nameStart < token.Length && token.Chars[nameStart].Ch == ':' && !token.Chars[nameStart].Escaped)
                nameStart = 2; // skip second colon in ::NAME
            if (HasUnescapedColonFrom(token, nameStart))
                throw MakeReaderError("too many colons in token");
            // Nothing at all after the marker (not even an escape): CLHS 2.3.5 makes a token
            // that ends in a package marker a reader error. :|| is a name, the empty one.
            if (nameStart == token.Length && !token.HasEscaped)
                throw MakeReaderError("illegal terminating character after a colon");
            var name = token.Substring(nameStart);
            return Startup.Keyword(name);
        }

        // Package-qualified: PKG:NAME or PKG::NAME
        if (colonPos > 0)
        {
            var pkgName = token.Substring(0, colonPos);

            // Check for double colon (internal)
            bool isInternal = colonPos + 1 < token.Length
                && token.Chars[colonPos + 1].Ch == ':'
                && !token.Chars[colonPos + 1].Escaped;

            if (HasUnescapedColonFrom(token, isInternal ? colonPos + 2 : colonPos + 1))
                throw MakeReaderError("too many colons in token");
            var symName = isInternal
                ? token.Substring(colonPos + 2)
                : token.Substring(colonPos + 1);
            if (colonPos + (isInternal ? 2 : 1) == token.Length && !token.HasEscaped)
                throw MakeReaderError("illegal terminating character after a colon");

            // Resolve package: check local nicknames of *package* first (CDR 5)
            var starPkgForNick = DynamicBindings.Get(Startup.Sym("*PACKAGE*"));
            var currentPkgForNick = (starPkgForNick is Package curP) ? curP : null;
            var pkg = currentPkgForNick?.FindLocalNickname(pkgName) ?? Package.FindPackage(pkgName);
            if (pkg == null)
            {
                if (_readSuppress)
                    return new Symbol(symName); // dummy uninterned symbol
            {
                var perr = new LispError($"Package \"{pkgName}\" not found{ModuleHintForPackage(pkgName)}");
                perr.ConditionTypeName = "READER-PACKAGE-ERROR";
                perr.PackageRef = new LispString(pkgName);
                if (LispStreamRef != null) perr.StreamErrorStreamRef = LispStreamRef;
                throw new LispErrorException(perr);
            }
            }

            if (_readSuppress)
            {
                return new Symbol(symName); // don't pollute packages in suppressed mode
            }

            // A package-qualified name needs the same NIL/T canonicalization the
            // unqualified path below does: the CL package's table holds plain
            // Symbol entries for NIL and T, so CL:NIL read back a "second NIL"
            // that EQ, NULL and NOT accept but a compiled test position does not
            // (it compares against Nil.Instance), giving one object two answers
            // for whether it is false. Reached by anything that prints a symbol
            // with a package prefix and reads it back -- FASL literals print
            // fully qualified, which is how SBCL's cross-build hit it.
            if (isInternal)
            {
                var (sym, _) = pkg.Intern(symName);
                return Runtime.CanonicalizeSymbol(sym);
            }
            else
            {
                // Single colon: external symbol access only (CLHS 2.3.5)
                var (sym, status) = pkg.FindSymbol(symName);
                if (status == SymbolStatus.External)
                    return Runtime.CanonicalizeSymbol(sym);
                // Every symbol of the KEYWORD package is external, so KEYWORD:NAME
                // interns it, as :NAME does.
                if (pkg.Name == "KEYWORD")
                    return Runtime.CanonicalizeSymbol(pkg.Intern(symName).Item1);
                // Not external: signal error per spec (B7)
                if (_readSuppress) return new Symbol(symName);
                var xerr = new LispError($"Symbol \"{symName}\" is not external in package \"{pkgName}\"{ModuleHintForSymbol(pkg.Name, symName)}");
                xerr.ConditionTypeName = "READER-PACKAGE-ERROR";
                xerr.PackageRef = new LispString(pkg.Name);
                if (LispStreamRef != null) xerr.StreamErrorStreamRef = LispStreamRef;
                throw new LispErrorException(xerr);
            }
        }

        // No unescaped colon: unqualified symbol in current package
        tokenStr ??= token.ToString();
        var starPkg = DynamicBindings.Get(Startup.Sym("*PACKAGE*"));
        var currentPackage = (starPkg is Package curPkg) ? curPkg : (Package.FindPackage("CL-USER") ?? Startup.CL);
        var (symbol, _) = currentPackage.Intern(tokenStr);

        // Return singleton values for NIL and T
        if (ReferenceEquals(symbol, Startup.NIL_SYM)) return Nil.Instance;
        if (ReferenceEquals(symbol, Startup.T_SYM)) return T.Instance;

        return symbol;
    }

    /// <summary>
    /// Dispatch macro handler: reads numeric argument and sub-character,
    /// then calls the registered dispatch function from the readtable.
    /// Called as the reader macro function for dispatching macro characters like #.
    /// </summary>
    /// <summary>`#<n>U` -- the nth uninterned symbol of the fasl being loaded.
    /// Only ever produced by the printer while writing a fasl literal (see
    /// Runtime.UninternedSymbolIndexer) and only ever read while
    /// Runtime.FaslUninternedTable is bound, i.e. inside ReadConstantFromString
    /// for that same fasl. Reading it anywhere else is a malformed literal, not
    /// a user error, so it signals rather than inventing a symbol.</summary>
    /// <summary>`#K(TYPE slot ...)` -- a structure in a fasl literal, slots in
    /// order and named only by their type. Builds the object the way the fasl
    /// loader's intern path does, without consulting the structure class: the
    /// class need not exist in the loading image at the moment the literal is
    /// read, and a user print-object method cannot get in the way (the printer
    /// skips it for this syntax).</summary>
    internal LispObject ReadFaslStruct()
    {
        var list = Read();
        if (list is not Cons head || head.Car is not Symbol typeSym)
            throw MakeReaderError("#K requires (type-name slot...)");
        var slots = new List<LispObject>();
        for (var rest = head.Cdr; rest is Cons c; rest = c.Cdr)
            slots.Add(c.Car);
        return LispStruct.Create(typeSym, slots.ToArray());
    }

    internal LispObject ReadFaslUninterned(int? n)
    {
        var table = Runtime.FaslUninternedTable;
        if (table == null)
            throw new LispErrorException(new LispProgramError(
                "#U is only readable while loading a fasl literal"));
        if (n is not int idx || idx < 0 || idx >= table.Length)
            throw new LispErrorException(new LispProgramError(
                $"fasl: uninterned symbol index {(n?.ToString() ?? "missing")} is outside the file's table of {table.Length}"));
        return table[idx];
    }

    /// <summary>
    /// The dispatcher for a dispatching macro character, reading its sub-character
    /// in the readtable that is in force. The readtable is resolved here rather
    /// than captured so that every readtable can share one dispatcher object --
    /// what differs between readtables is the dispatch table, which is data, not
    /// the function that reads it (see ReaderMacroWrappers).
    /// </summary>
    internal LispObject? DispatchMacro(char dispChar)
        => DispatchMacro(GetCurrentReadtable(), dispChar);

    internal LispObject? DispatchMacro(LispReadtable rt, char dispChar)
    {
        int ch = ReadChar();
        if (ch == -1) throw MakeEndOfFileError($"EOF after {dispChar}");

        // Read optional numeric argument
        int numArg = -1;
        DispatchArgExact = null;
        bool argOverflow = false;
        if (char.IsDigit((char)ch))
        {
            // The digits are an exact integer; a value past int.MaxValue is kept in
            // DispatchArgExact for a user function, and numArg saturates.
            var exact = new System.Numerics.BigInteger(ch - '0');
            ch = ReadChar();
            while (ch != -1 && char.IsDigit((char)ch))
            {
                exact = exact * 10 + (ch - '0');
                ch = ReadChar();
            }
            if (ch == -1) throw MakeEndOfFileError($"EOF in {dispChar} dispatch");
            if (exact > int.MaxValue)
            {
                argOverflow = true;
                numArg = int.MaxValue;
                DispatchArgExact = Bignum.MakeInteger(exact);
            }
            else numArg = (int)exact;
        }

        var subChar = CharCase.SimpleUpper((char)ch);
        var fn = rt.GetDispatchMacroCharacter(dispChar, subChar);
        if (fn != null)
        {
            if (argOverflow && rt.GetLispDispatchMacroFunction(dispChar, subChar) == null && dispChar == '#')
            {
                // A label of the built-in #= and ## is an exact integer of any size: it is
                // given a key of its own (a negative int, which no label in range has).
                if (subChar == '=' || subChar == '#')
                    numArg = BigLabelKey(DispatchArgExact!);
                // The other built-in readers that take the numeric argument (a vector or
                // array length, a radix) cannot use one this large.
                else if (!_readSuppress && "(*ARU".IndexOf(subChar) >= 0)
                    throw MakeReaderError($"The numeric argument of {dispChar}{subChar} is too large");
            }
            return fn(this, (char)ch, numArg);
        }

        // CLHS 2.4.8: whitespace and non-constituent sub-characters are always invalid,
        // even in suppress mode (CLHS 2.4.8.20)
        var st = rt.GetSyntaxType((char)ch);
        if (_readSuppress && st != SyntaxType.Whitespace && st != SyntaxType.TerminatingMacro)
        {
            // In suppress mode an undefined sub-character reads as nothing (SBCL's
            // dispatch-char-error returns no values), so the characters after it are
            // read by whatever comes next: `#+nil (def x (:a #f) (:b #t))` skips the
            // list instead of taking the closing parenthesis for the #f's argument.
            return null;
        }
        throw MakeReaderError($"Unknown {dispChar} dispatch character: {(char)ch}");
    }

    /// <summary>Reader macro function for ;: line comment (CLHS 2.4.4).</summary>
    internal LispObject? ReadLineComment(char _triggerChar)
    {
        while (true)
        {
            int ch = ReadChar();
            if (ch == -1 || ch == '\n' || ch == '\r') break;
        }
        return null; // no value produced
    }

    /// <summary>Reader macro function for ): error (CLHS 2.4.2).</summary>
    internal LispObject? ReadRightParen(char _triggerChar)
    {
        throw MakeReaderError("Unexpected ')'");
    }

    /// <summary>
    /// Register all standard CL reader macro functions on a readtable.
    /// Must be called after Reader class is available.
    /// </summary>
    public static void RegisterStandardMacros(LispReadtable rt)
    {
        // Terminating macro characters
        rt.SetMacroCharacter('(', (reader, ch) => reader.ReadList(ch), false);
        rt.SetMacroCharacter(')', (reader, ch) => reader.ReadRightParen(ch), false);
        rt.SetMacroCharacter('\'', (reader, ch) => reader.ReadQuote(ch), false);
        rt.SetMacroCharacter('"', (reader, ch) => reader.ReadString(ch), false);
        rt.SetMacroCharacter(';', (reader, ch) => reader.ReadLineComment(ch), false);
        rt.SetMacroCharacter('`', (reader, ch) => reader.ReadBackquote(ch), false);
        rt.SetMacroCharacter(',', (reader, ch) => reader.ReadComma(ch), false);

        // Non-terminating dispatching macro character: #
        // MakeDispatchMacroCharacter sets up the dispatch table and registers
        // DispatchMacro as the reader macro function.
        rt.MakeDispatchMacroCharacter('#', true);

        // Register standard # dispatch sub-characters (CLHS 2.4.8)
        rt.SetDispatchMacroCharacter('#', '\\', (r, c, n) => r.ReadCharacterLiteral());
        rt.SetDispatchMacroCharacter('#', '\'', (r, c, n) => r.ReadFunctionShorthand());
        rt.SetDispatchMacroCharacter('#', '(', (r, c, n) => r.ReadVector(n));
        rt.SetDispatchMacroCharacter('#', '*', (r, c, n) => r.ReadBitVector(n));
        rt.SetDispatchMacroCharacter('#', ':', (r, c, n) => r.ReadUninterned());
        rt.SetDispatchMacroCharacter('#', '=', (r, c, n) => r.ReadShareLabel(n));
        rt.SetDispatchMacroCharacter('#', '#', (r, c, n) => r.ReadShareRef(n));
        rt.SetDispatchMacroCharacter('#', '.', (r, c, n) => r.ReadReadTimeEval());
        rt.SetDispatchMacroCharacter('#', '+', (r, c, n) => r.ReadFeature(true));
        rt.SetDispatchMacroCharacter('#', '-', (r, c, n) => r.ReadFeature(false));
        rt.SetDispatchMacroCharacter('#', '|', (r, c, n) => r.ReadBlockComment());
        rt.SetDispatchMacroCharacter('#', 'A', (r, c, n) => r.ReadArrayLiteral(n));
        rt.SetDispatchMacroCharacter('#', 'B', (r, c, n) => r.ReadRadixNumber(2));
        rt.SetDispatchMacroCharacter('#', 'C', (r, c, n) => r.ReadComplex());
        rt.SetDispatchMacroCharacter('#', 'O', (r, c, n) => r.ReadRadixNumber(8));
        rt.SetDispatchMacroCharacter('#', 'P', (r, c, n) => r.ReadPathnameShorthand());
        rt.SetDispatchMacroCharacter('#', 'R', (r, c, n) => r.ReadRadixNumber(n));
        rt.SetDispatchMacroCharacter('#', 'S', (r, c, n) => r.ReadStructureLiteral());
        rt.SetDispatchMacroCharacter('#', 'X', (r, c, n) => r.ReadRadixNumber(16));
        // CLHS: #) and #< signal error
        rt.SetDispatchMacroCharacter('#', ')', (r, c, n) =>
            throw r.MakeReaderError("Invalid # dispatch: #)"));
        rt.SetDispatchMacroCharacter('#', '<', (r, c, n) =>
            throw r.MakeReaderError("Invalid # dispatch: #<"));
    }

    /// <summary>
    /// Add the fasl-literal syntax (#nU for an uninterned symbol of the fasl,
    /// #K(...) for a structure) to a readtable. These are not part of the
    /// standard syntax: they go on a private readtable that only the literal
    /// reconstruction reads with, so that neither the standard readtable nor the
    /// initial *READTABLE* claims #U or #K, which user code is free to define.
    /// </summary>
    public static void RegisterFaslMacros(LispReadtable rt)
    {
        rt.SetDispatchMacroCharacter('#', 'U', (r, c, n) => r.ReadFaslUninterned(n));
        rt.SetDispatchMacroCharacter('#', 'K', (r, c, n) => r.ReadFaslStruct());
    }

    private static LispObject MakeList(params LispObject[] elements)
    {
        LispObject result = Nil.Instance;
        for (int i = elements.Length - 1; i >= 0; i--)
            result = new Cons(elements[i], result);
        return result;
    }
}

/// <summary>Placeholder for forward #n# references in shared structure reading.</summary>
public class SharePlaceholder : LispObject
{
    public int Label { get; }
    public LispObject? Value { get; set; }
    public SharePlaceholder(int label) => Label = label;
    public override string ToString() => Value?.ToString() ?? $"#<SHARE-REF {Label}>";
}

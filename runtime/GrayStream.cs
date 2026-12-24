using System.Text;
using DotCL.Emitter;

namespace DotCL;

internal static class GrayStreamLookup
{
    /// <summary>Prefer the DOTCL-GRAY:NAME generic function, fall back to CL:NAME
    /// (or wherever Startup.Sym resolves). Used by the Gray stream bridges.</summary>
    public static LispFunction? GrayOrCl(string name)
    {
        var grayPkg = Package.FindPackage("DOTCL-GRAY");
        if (grayPkg != null)
        {
            var (gsym, gstatus) = grayPkg.FindSymbol(name);
            if (gstatus != SymbolStatus.None && gsym.Function is LispFunction gfn)
                return gfn;
        }
        return Startup.Sym(name).Function as LispFunction;
    }

    internal sealed class Cached(string name)
    {
        private Symbol? _sym;
        private int _epoch;

        public LispFunction? Get()
        {
            var sym = _sym;
            if (sym != null && _epoch == Package.MappingEpoch && sym.Function is LispFunction fn)
                return fn;
            return Resolve();
        }

        private LispFunction? Resolve()
        {
            int epoch = Package.MappingEpoch;
            var grayPkg = Package.FindPackage("DOTCL-GRAY");
            if (grayPkg != null)
            {
                var (gsym, gstatus) = grayPkg.FindSymbol(name);
                if (gstatus != SymbolStatus.None && gsym.Function is LispFunction gfn)
                {
                    _epoch = epoch;
                    _sym = gsym;
                    return gfn;
                }
            }
            _sym = null;
            return Startup.Sym(name).Function as LispFunction;
        }
    }

    internal static readonly Cached StreamWriteByte = new("STREAM-WRITE-BYTE");
    internal static readonly Cached StreamReadByte = new("STREAM-READ-BYTE");
    internal static readonly Cached StreamReadChar = new("STREAM-READ-CHAR");
    internal static readonly Cached StreamPeekChar = new("STREAM-PEEK-CHAR");
    internal static readonly Cached StreamUnreadChar = new("STREAM-UNREAD-CHAR");
    internal static readonly Cached StreamReadSequence = new("STREAM-READ-SEQUENCE");
    internal static readonly Cached StreamWriteSequence = new("STREAM-WRITE-SEQUENCE");
}

/// <summary>
/// TextWriter bridge for Gray output streams (CLOS instances inheriting
/// from fundamental-character-output-stream). Dispatches Write(char) to
/// the stream-write-char generic function.
/// </summary>
public class GrayStreamTextWriter : TextWriter
{
    private readonly LispInstance _stream;
    private LispFunction? _writeCharFn;
    private LispFunction? _writeStringFn;

    public GrayStreamTextWriter(LispInstance stream) => _stream = stream;
    public LispInstance Stream => _stream;

    public override Encoding Encoding => Encoding.UTF8;

    private LispFunction GetWriteCharFn()
    {
        if (_writeCharFn != null) return _writeCharFn;
        _writeCharFn = GrayStreamLookup.GrayOrCl("STREAM-WRITE-CHAR");
        if (_writeCharFn == null)
            throw new LispErrorException(new LispError("Gray stream: STREAM-WRITE-CHAR not defined"));
        return _writeCharFn;
    }

    private LispFunction? GetWriteStringFn()
    {
        if (_writeStringFn != null) return _writeStringFn;
        _writeStringFn = GrayStreamLookup.GrayOrCl("STREAM-WRITE-STRING");
        return _writeStringFn;
    }

    public override void Write(char value)
    {
        Runtime.CallForPrimary(GetWriteCharFn(), _stream, LispChar.Make(value));
    }

    /// <summary>WRITE-STRING / WRITE-LINE with :START and :END: the method gets the whole
    /// string and the bounds, as SBCL does (the output is the same text).</summary>
    public void WriteRange(string value, int start, int end)
    {
        var fn = GetWriteStringFn();
        if (fn != null)
            Runtime.CallForPrimary(fn, _stream, new LispString(value), Fixnum.Make(start), Fixnum.Make(end));
        else
            for (int i = start; i < end; i++) Write(value[i]);
    }

    public override void Write(string? value)
    {
        if (value == null) return;
        var fn = GetWriteStringFn();
        if (fn != null)
        {
            // CLHS 21.1.2: START and END are given; the whole string is 0 to its length.
            Runtime.CallForPrimary(fn, _stream, new LispString(value), Fixnum.Make(0), Fixnum.Make(value.Length));
        }
        else
        {
            foreach (char c in value) Write(c);
        }
    }

    // The printer flushes the TextWriter it wrote through after every PRINC,
    // PRIN1, WRITE and the like, for the console's sake. On a gray stream that
    // turned each of them into a STREAM-FORCE-OUTPUT call the user never asked
    // for (CLHS: printing functions do not force output; SBCL does not call it),
    // and a stream whose force-output method forwards to a wrapped native stream
    // then failed with no applicable method. Explicit FORCE-OUTPUT and
    // FINISH-OUTPUT reach the gray generics directly (Runtime.IO), so this bridge
    // has nothing to flush.
    public override void Flush()
    {
    }
}

/// <summary>
/// TextReader bridge for Gray input streams (CLOS instances inheriting
/// from fundamental-character-input-stream). Dispatches Read() to
/// the stream-read-char generic function.
/// </summary>
public class GrayStreamTextReader : TextReader
{
    private readonly LispInstance _stream;
    private LispFunction? _readCharFn;
    private LispFunction? _peekCharFn;

    public GrayStreamTextReader(LispInstance stream) => _stream = stream;

    private LispFunction GetReadCharFn()
    {
        if (_readCharFn != null) return _readCharFn;
        _readCharFn = GrayStreamLookup.GrayOrCl("STREAM-READ-CHAR");
        if (_readCharFn == null)
            throw new LispErrorException(new LispError("Gray stream: STREAM-READ-CHAR not defined"));
        return _readCharFn;
    }

    public override int Read()
    {
        var result = Runtime.CallForPrimary(GetReadCharFn(), _stream);
        if (result is LispChar lc) return lc.Value;
        if (result is Symbol s && s.Name == "EOF") return -1;
        return -1;
    }

    public override int Peek()
    {
        if (_peekCharFn == null)
        {
            _peekCharFn = GrayStreamLookup.GrayOrCl("STREAM-PEEK-CHAR");
        }
        if (_peekCharFn != null)
        {
            var result = Runtime.CallForPrimary(_peekCharFn, _stream);
            if (result is LispChar lc) return lc.Value;
            return -1;
        }
        return -1;
    }
}

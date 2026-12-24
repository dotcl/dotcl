namespace DotCL;

/// <summary>TextReader wrapper that tracks how many characters have been read.</summary>
public class PositionTrackingReader : TextReader
{
    private readonly TextReader _inner;
    public int Position { get; set; }

    public PositionTrackingReader(TextReader inner) => _inner = inner;

    public override int Read()
    {
        int ch = _inner.Read();
        if (ch != -1) Position++;
        return ch;
    }

    public override int Peek() => _inner.Peek();

    public override int Read(char[] buffer, int index, int count)
    {
        int n = _inner.Read(buffer, index, count);
        if (n > 0) Position += n;
        return n;
    }

    public override string? ReadLine()
    {
        var line = _inner.ReadLine();
        if (line != null) Position += line.Length + 1; // +1 for newline
        return line;
    }
}


/// <summary>A PositionTrackingReader that reads a string directly: the string stream's reader
/// without a StringReader behind it (one object less per stream, one virtual call less per
/// character).</summary>
public sealed class StringPositionReader : PositionTrackingReader
{
    private readonly string _s;
    private int _i;
    private bool _disposed;

    public StringPositionReader(string s) : base(TextReader.Null) { _s = s; }

    // As StringReader: a closed stream's reader is an error to read, not an empty string.
    protected override void Dispose(bool disposing) { _disposed = true; base.Dispose(disposing); }
    private void CheckOpen() { if (_disposed) throw new ObjectDisposedException(null, "Cannot read from a closed TextReader."); }

    public override int Read()
    {
        CheckOpen();
        if (_i >= _s.Length) return -1;
        Position++;
        return _s[_i++];
    }

    public override int Peek() { CheckOpen(); return _i < _s.Length ? _s[_i] : -1; }

    public override int Read(char[] buffer, int index, int count)
    {
        CheckOpen();
        int n = Math.Min(count, _s.Length - _i);
        if (n <= 0) return 0;
        _s.CopyTo(_i, buffer, index, n);
        _i += n;
        Position += n;
        return n;
    }

    public override string? ReadLine()
    {
        CheckOpen();
        if (_i >= _s.Length) return null;
        int j = _i;
        while (j < _s.Length && _s[j] != '\r' && _s[j] != '\n') j++;
        var line = _s.Substring(_i, j - _i);
        _i = j;
        if (_i < _s.Length)
        {
            char c = _s[_i++];
            if (c == '\r' && _i < _s.Length && _s[_i] == '\n') _i++;
        }
        Position += line.Length + 1; // as PositionTrackingReader counts a line: +1 for the newline
        return line;
    }

    public override string ReadToEnd()
    {
        CheckOpen();
        var rest = _s.Substring(_i);
        Position += rest.Length;
        _i = _s.Length;
        return rest;
    }
}

/// <summary>What #\Newline is in a character file: the external format's line
/// end. Lf is the single LF byte, unchanged, and the default on every OS. Crlf
/// writes CR LF and reads CR LF as #\Newline (a CR or LF on its own is read as
/// itself, as SBCL does); Cr writes CR and reads CR as #\Newline.</summary>
public enum NewlineStyle { Lf, Crlf, Cr }

/// <summary>Character file input that knows its byte offset.
///
/// FILE-POSITION on a character file stream reports where the next character
/// starts, in bytes -- that is what SBCL answers, and what the seek side of
/// FILE-POSITION here has always taken. Asking a StreamReader could not produce
/// it: BaseStream.Position is where the BUFFER was filled to, so one READ-CHAR
/// of a ten-byte file answered 10. It was right only when the buffer happened to
/// be empty (before the first read, right after a seek, at end of file).
///
/// The fix is not to re-encode the characters handed out -- that invents
/// questions about line terminators, byte order marks and surrogate pairs. It is
/// to decode with a Decoder, which reports how many bytes each decode consumed,
/// and to count those. Because the count lives under the decode rather than in
/// the reading API, READLINE and READTOEND need no special case.
///
/// Bytes are read from the file a block at a time; only the decoding is done a
/// character at a time, so this costs no extra system calls.
/// </summary>
public sealed class ByteTrackingReader : TextReader
{
    private readonly System.IO.Stream _stream;
    private readonly System.Text.Decoder _decoder;
    private readonly bool _utf8;
    private readonly bool _latin1;            // ISO-8859-1 (code page 28591): every byte is the character of that code
    private readonly bool _ascii;             // US-ASCII (code page 20127): lines of bytes below 0x80 are taken whole
    private readonly bool _utf16le;               // UTF-16, little-endian (code page 1200)
    private bool _midSequence;            // the decoder holds the start of a multi-byte sequence
    private readonly byte[] _bytes;
    private int _byteLen;                 // bytes in _bytes
    private int _bytePos;                 // consumed within _bytes
    private readonly char[] _pending = new char[2];
    private int _pendingLen, _pendingPos; // chars decoded but not yet handed out
    private long _pendingBytes;           // bytes behind the pending characters
    // A :CRLF reader that looked past a CR and did not find LF keeps what it
    // decoded here, to hand out after the CR.
    private readonly char[] _carry = new char[2];
    private int _carryLen;
    private long _carryBytes;

    /// <summary>The line end of the external format. Anything but Lf makes the
    /// reader translate it to #\Newline (see NewlineStyle).</summary>
    public NewlineStyle Newline { get => _newline; set { _newline = value; UpdatePlainText(); } }
    private NewlineStyle _newline;
    // _utf8 with a plain LF line end and no writer on the stream: the conditions of the ASCII fast paths that
    // change only here, kept as one flag.
    private bool _plainText;
    private void UpdatePlainText() => _plainText = (_utf8 || _latin1) && _newline == NewlineStyle.Lf && !_sharesWithWriter;
    private long _fillEnd;                // where the underlying stream should be
                                          // if only this reader has moved it

    /// <summary>True when a writer shares the underlying stream (an :IO file
    /// stream). A write then moves the stream under this reader, and whatever
    /// the reader holds decoded belongs to the old position.</summary>
    public bool SharesStreamWithWriter { get => _sharesWithWriter; set { _sharesWithWriter = value; UpdatePlainText(); } }
    private bool _sharesWithWriter;

    /// <summary>Byte offset of the next character. Bytes whose characters have been
    /// decoded but not yet handed out are not counted: a surrogate pair reports its
    /// four bytes when its second half is read, so the value only ever lands on a
    /// character boundary.</summary>
    public long BytePosition { get; private set; }

    public System.IO.Stream BaseStream => _stream;
    public System.Text.Encoding CurrentEncoding { get; }

    /// <summary>True when a byte can be read without waiting for the underlying stream.</summary>
    public bool HasReadableData()
    {
        if (_pendingPos < _pendingLen || _carryLen > 0 || _bytePos < _byteLen) return true;
        return _stream.CanSeek && _stream.Position < _stream.Length;
    }

    public ByteTrackingReader(System.IO.Stream stream, System.Text.Encoding encoding,
                              bool skipPreamble)
    {
        _stream = stream;
        // A file is read in blocks of 64 KB (a system call per 4 KB made reading it cost mostly system calls);
        // a pipe or a socket hands over what it has, whatever the size asked.
        _bytes = new byte[stream.CanSeek ? 65536 : 4096];
        CurrentEncoding = encoding;
        _decoder = encoding.GetDecoder();
        _utf8 = encoding.CodePage == 65001;
        _latin1 = encoding.CodePage == 28591;
        _ascii = encoding.CodePage == 20127;
        UpdatePlainText();
        _utf16le = encoding.CodePage == 1200 && System.BitConverter.IsLittleEndian;
        // A stream opened for appending starts at its end, not at 0.
        if (_stream.CanSeek) BytePosition = _fillEnd = _stream.Position;
        if (skipPreamble) SkipPreamble();
    }

    /// <summary>For a reader that shares its stream with a writer: when a write
    /// has moved the stream since this reader last read from it, drop what was
    /// decoded and continue from where the stream now is, which is where the
    /// write ended.</summary>
    /// <summary>For a reader that shares its stream with a writer, before the writer
    /// writes: the write goes where the stream's single file position is (CLHS 21.2).
    /// When the writer moved the stream since the last read, that is where the stream
    /// is; when this reader read last, it is the reader's own position, not the end of
    /// what it read ahead.</summary>
    public void PrepareForWrite()
    {
        if (!SharesStreamWithWriter || !_stream.CanSeek) return;
        long at = _stream.Position;
        if (at != _fillEnd) { ResetTo(at); return; }
        if (at != BytePosition) _stream.Position = BytePosition;
    }

    public void SyncWithWriter()
    {
        if (SharesStreamWithWriter && _stream.CanSeek && _stream.Position != _fillEnd)
            ResetTo(_stream.Position);
    }

    /// <summary>A byte order mark is not part of the text, so the first character
    /// starts after it. StreamReader consumes it invisibly; here it has to be
    /// consumed explicitly or every position would be off by its length.</summary>
    private void SkipPreamble()
    {
        var pre = CurrentEncoding.GetPreamble();
        if (pre.Length == 0 || !_stream.CanSeek) return;
        var head = new byte[pre.Length];
        long at = _stream.Position;
        int got = _stream.Read(head, 0, head.Length);
        bool match = got == pre.Length;
        for (int i = 0; match && i < pre.Length; i++) if (head[i] != pre[i]) match = false;
        if (match) BytePosition = _fillEnd = _stream.Position;
        else _stream.Position = at;
    }

    /// <summary>Called after the owner seeks the underlying stream: everything
    /// decoded so far belongs to the old position.</summary>
    public void ResetTo(long bytePosition)
    {
        _decoder.Reset();
        _midSequence = false;
        _byteLen = _bytePos = 0;
        _pendingLen = _pendingPos = 0;
        _pendingBytes = 0;
        _carryLen = 0;
        _carryBytes = 0;
        BytePosition = _fillEnd = bytePosition;
    }

    /// <summary>How many bytes character <paramref name="c"/> took in the file,
    /// for backing up over a character pushed back with UNREAD-CHAR.</summary>
    public int ByteCountOf(char c) =>
        c == '\n' && Newline == NewlineStyle.Crlf ? CurrentEncoding.GetByteCount("\r\n")
        : CurrentEncoding.GetByteCount(new[] { c == '\n' && Newline == NewlineStyle.Cr ? '\r' : c });

    [System.Runtime.CompilerServices.MethodImpl(
        System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    private bool Fill() => Newline == NewlineStyle.Lf ? FillPending() : FillTranslated();

    /// <summary>FillPending for a reader whose line end is not LF: the line end
    /// comes out as the single character #\Newline, and its bytes are counted
    /// together, so FILE-POSITION never lands inside it.</summary>
    private bool FillTranslated()
    {
        if (_carryLen > 0)
        {
            System.Array.Copy(_carry, _pending, _carryLen);
            _pendingLen = _carryLen;
            _pendingPos = 0;
            _pendingBytes = _carryBytes;
            _carryLen = 0;
            _carryBytes = 0;
        }
        else if (!FillPending()) return false;
        if (_pending[0] != '\r' || _pendingLen != 1) return true;
        if (Newline == NewlineStyle.Cr)
        {
            _pending[0] = '\n';
            return true;
        }
        // CRLF: look at the next character. LF joins the CR as one newline;
        // anything else is kept for after the CR, which stays a CR.
        long crBytes = _pendingBytes;
        _pendingBytes = 0;
        if (FillPending())
        {
            if (_pendingLen == 1 && _pending[0] == '\n')
            {
                _pendingBytes += crBytes;
                return true;
            }
            System.Array.Copy(_pending, _carry, _pendingLen);
            _carryLen = _pendingLen;
            _carryBytes = _pendingBytes;
        }
        _pending[0] = '\r';
        _pendingLen = 1;
        _pendingPos = 0;
        _pendingBytes = crBytes;
        return true;
    }

    // Sequences / units taken whole, counted here (a thread-static count per character costs a TLS lookup) and
    // added to Runtime.Utf8DirectSequences / Utf16DirectUnits when the reader is disposed.
    private long _u8Seqs, _u16Units;

    private bool TryDecodeUtf16Unit(out int chars, out int unitBytes)
    {
        chars = 0; unitBytes = 0;
        if (_bytePos + 1 >= _byteLen) return false;
        char u = (char)(_bytes[_bytePos] | (_bytes[_bytePos + 1] << 8));
        if (u < '\uD800' || u > '\uDFFF')
        {
            _pending[0] = u; chars = 1; unitBytes = 2;
            _u16Units++;
            return true;
        }
        if (u > '\uDBFF' || _bytePos + 3 >= _byteLen) return false;
        char lo = (char)(_bytes[_bytePos + 2] | (_bytes[_bytePos + 3] << 8));
        if (lo < '\uDC00' || lo > '\uDFFF') return false;
        _pending[0] = u; _pending[1] = lo; chars = 2; unitBytes = 4;
        _u16Units++;
        return true;
    }

    /// <summary>The well-formed multi-byte UTF-8 sequence at the front of the buffer, when all of it is buffered:
    /// its characters go to _pending (two for a sequence of four bytes) and the count of bytes is SEQBYTES.
    /// False, with nothing changed, for anything else.</summary>
    private bool TryDecodeUtf8Sequence(out int chars, out int seqBytes)
    {
        chars = 0; seqBytes = 0;
        byte c = _bytes[_bytePos];
        int need; int cp;
        byte lo = 0x80, hi = 0xBF;
        if (c >= 0xC2 && c <= 0xDF) { need = 1; cp = c & 0x1F; }
        else if (c >= 0xE0 && c <= 0xEF)
        {
            need = 2; cp = c & 0x0F;
            if (c == 0xE0) lo = 0xA0; else if (c == 0xED) hi = 0x9F;
        }
        else if (c >= 0xF0 && c <= 0xF4)
        {
            need = 3; cp = c & 0x07;
            if (c == 0xF0) lo = 0x90; else if (c == 0xF4) hi = 0x8F;
        }
        else return false;
        if (_bytePos + need >= _byteLen) return false;
        byte c1 = _bytes[_bytePos + 1];
        if (c1 < lo || c1 > hi) return false;
        cp = (cp << 6) | (c1 & 0x3F);
        for (int k = 2; k <= need; k++)
        {
            byte ck = _bytes[_bytePos + k];
            if ((ck & 0xC0) != 0x80) return false;
            cp = (cp << 6) | (ck & 0x3F);
        }
        seqBytes = need + 1;
        if (cp < 0x10000) { _pending[0] = (char)cp; chars = 1; }
        else
        {
            cp -= 0x10000;
            _pending[0] = (char)(0xD800 + (cp >> 10));
            _pending[1] = (char)(0xDC00 + (cp & 0x3FF));
            chars = 2;
        }
        return true;
    }

    /// <summary>Decode exactly one more character sequence into _pending.
    /// Returns false at end of input.</summary>
    private bool FillPending()
    {
        while (true)
        {
            if (_bytePos >= _byteLen)
            {
                _byteLen = _stream.Read(_bytes, 0, _bytes.Length);
                _bytePos = 0;
                if (_byteLen > 0) _fillEnd += _byteLen;
                if (_byteLen <= 0)
                {
                    // Flush whatever the decoder still holds (an incomplete
                    // sequence at end of file becomes the replacement character).
                    _pendingLen = _decoder.GetChars(System.Array.Empty<byte>(), 0, 0,
                                                    _pending, 0, flush: true);
                    _pendingPos = 0;
                    _pendingBytes = 0;
                    return _pendingLen > 0;
                }
            }
            // A UTF-8 byte below 0x80 is one character on its own. Source files are
            // very nearly all such bytes, and taking them without going through the
            // decoder is what keeps this reader close to a StreamReader: the
            // per-byte Convert call cost about 40% on READ-LINE without it.
            if (_latin1 || (_utf8 && !_midSequence && _bytes[_bytePos] < 0x80))
            {
                _pending[0] = (char)_bytes[_bytePos];
                _bytePos++;
                _pendingBytes += 1;
                _pendingLen = 1;
                _pendingPos = 0;
                return true;
            }
            // A well-formed multi-byte UTF-8 sequence that lies whole in the buffer is decoded here, in one step
            // (the decoder call below takes it a byte at a time). Anything else -- a sequence cut by the end of
            // the buffer, a byte that cannot start or continue one -- goes to the decoder as before, which
            // alone decides what a bad byte becomes.
            if (_utf8 && !_midSequence && TryDecodeUtf8Sequence(out int seqChars, out int seqBytes))
            {
                _u8Seqs++;
                _bytePos += seqBytes;
                _pendingBytes += seqBytes;
                _pendingLen = seqChars;
                _pendingPos = 0;
                return true;
            }
            // UTF-16LE: a unit that is not a surrogate, or a well-formed pair, that lies whole in the buffer is taken
            // as it is; a surrogate left alone, a pair cut by the end of the buffer and an odd last byte go to the
            // decoder as before (which alone decides what an unpaired surrogate becomes).
            if (_utf16le && !_midSequence && TryDecodeUtf16Unit(out int u16Chars, out int u16Bytes))
            {
                _bytePos += u16Bytes;
                _pendingBytes += u16Bytes;
                _pendingLen = u16Chars;
                _pendingPos = 0;
                return true;
            }
            // One byte at a time so the bytes are attributed to exactly the
            // characters they produced. The bytes are already in memory.
            _decoder.Convert(_bytes, _bytePos, 1, _pending, 0, _pending.Length,
                             flush: false, out int bytesUsed, out int charsUsed,
                             out _);
            _bytePos += bytesUsed;
            _pendingBytes += bytesUsed;
            _midSequence = charsUsed == 0;
            if (charsUsed > 0)
            {
                _pendingLen = charsUsed;
                _pendingPos = 0;
                return true;
            }
        }
    }

    /// <summary>Calls answered by TryReadAscii / TryPeekAscii; read by a test to see that the plain path is taken.</summary>
    internal long AsciiFastHits;

    /// <summary>READ-LINE calls that took the ASCII-prefix block path; read by a test.</summary>
    internal long SpanLineHits;

    /// <summary>The next character when the reader is between characters, its line end is LF, nothing is shared with
    /// a writer and the next buffered byte is ASCII: that byte, taken without the pending-character machinery.
    /// Anything else returns false with nothing consumed, and Read() takes it.</summary>
    [System.Runtime.CompilerServices.MethodImpl(
        System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    internal bool TryReadAscii(out char c)
    {
        if (_plainText && !_midSequence
            && _pendingPos >= _pendingLen && _carryLen == 0 && _bytePos < _byteLen)
        {
            byte b = _bytes[_bytePos];
            if (b < 0x80)
            {
                _bytePos++;
                BytePosition++;
                AsciiFastHits++;
                c = (char)b;
                return true;
            }
        }
        c = default;
        return false;
    }

    /// <summary>Count of characters answered by TryReadMultibyte; read by a test.</summary>
    internal long MultibyteFastHits;

    /// <summary>The next character when TryReadAscii does not apply: the second half of a surrogate pair already
    /// decoded, or a well-formed multi-byte UTF-8 sequence / UTF-16LE unit that lies whole in the buffer. The
    /// bookkeeping (pending characters, byte position, file-position) is what Read() leaves after the same
    /// character. Anything else returns false with nothing consumed, and Read() takes it.</summary>
    internal bool TryReadMultibyte(out char c)
    {
        c = default;
        if (!(_utf8 || _utf16le || _latin1) || Newline != NewlineStyle.Lf || SharesStreamWithWriter || _midSequence || _carryLen != 0)
            return false;
        if (_pendingPos < _pendingLen)
        {
            c = _pending[_pendingPos++];
            if (_pendingPos >= _pendingLen)
            {
                BytePosition += _pendingBytes;
                _pendingBytes = 0;
            }
            MultibyteFastHits++;
            return true;
        }
        if (_bytePos >= _byteLen) return false;
        if (_latin1)
        {
            c = (char)_bytes[_bytePos];
            _bytePos++; BytePosition++; MultibyteFastHits++;
            return true;
        }
        if (_utf8)
        {
            // The two- and three-byte sequences inline (the four-byte ones, and E0 / ED with their narrower
            // ranges, take TryDecodeUtf8Sequence below).
            byte b0 = _bytes[_bytePos];
            if (b0 >= 0xC2 && b0 <= 0xDF)
            {
                if (_bytePos + 1 < _byteLen)
                {
                    byte b1 = _bytes[_bytePos + 1];
                    if ((b1 & 0xC0) == 0x80)
                    {
                        c = (char)(((b0 & 0x1F) << 6) | (b1 & 0x3F));
                        _bytePos += 2; BytePosition += 2; _u8Seqs++; MultibyteFastHits++;
                        return true;
                    }
                }
            }
            else if (b0 >= 0xE1 && b0 <= 0xEF && b0 != 0xED && _bytePos + 2 < _byteLen)
            {
                byte b1 = _bytes[_bytePos + 1], b2 = _bytes[_bytePos + 2];
                if ((b1 & 0xC0) == 0x80 && (b2 & 0xC0) == 0x80)
                {
                    c = (char)(((b0 & 0x0F) << 12) | ((b1 & 0x3F) << 6) | (b2 & 0x3F));
                    _bytePos += 3; BytePosition += 3; _u8Seqs++; MultibyteFastHits++;
                    return true;
                }
            }
        }
        int chars, nbytes;
        if (_utf8)
        {
            if (!TryDecodeUtf8Sequence(out chars, out nbytes)) return false;
            _u8Seqs++;
        }
        else if (!TryDecodeUtf16Unit(out chars, out nbytes)) return false;
        _bytePos += nbytes;
        c = _pending[0];
        if (chars == 1) BytePosition += nbytes;
        else { _pendingLen = 2; _pendingPos = 1; _pendingBytes = nbytes; }
        MultibyteFastHits++;
        return true;
    }

    /// <summary>TryReadAscii without consuming the byte.</summary>
    [System.Runtime.CompilerServices.MethodImpl(
        System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    internal bool TryPeekAscii(out char c)
    {
        if (_plainText && !_midSequence
            && _pendingPos >= _pendingLen && _carryLen == 0 && _bytePos < _byteLen)
        {
            byte b = _bytes[_bytePos];
            if (b < 0x80)
            {
                AsciiFastHits++;
                c = (char)b;
                return true;
            }
        }
        c = default;
        return false;
    }

    public override int Read()
    {
        if (SharesStreamWithWriter) SyncWithWriter();
        if (_pendingPos >= _pendingLen && !Fill()) return -1;
        char c = _pending[_pendingPos++];
        if (_pendingPos >= _pendingLen)
        {
            BytePosition += _pendingBytes;
            _pendingBytes = 0;
        }
        return c;
    }

    public override int Peek()
    {
        if (SharesStreamWithWriter) SyncWithWriter();
        if (_pendingPos >= _pendingLen && !Fill()) return -1;
        return _pending[_pendingPos];
    }

    public override int Read(char[] buffer, int index, int count)
    {
        int n = 0;
        while (n < count)
        {
            // Between characters, in LF mode, with ASCII bytes in the buffer: widen them
            // in a block. Everything else (a multi-byte sequence, the end of the buffer,
            // CRLF / CR, a shared writer) goes one character at a time.
            if (Newline == NewlineStyle.Lf && _utf8 && !SharesStreamWithWriter
                && _pendingPos >= _pendingLen && _carryLen == 0 && _bytePos < _byteLen)
            {
                int avail = System.Math.Min(count - n, _byteLen - _bytePos);
                int k = Compat.WidenAscii(_bytes, _bytePos, avail, buffer, index + n);
                if (k > 0)
                {
                    _bytePos += k;
                    BytePosition += k;
                    n += k;
                    continue;
                }
                // A multi-byte character next: the whole characters of well-formed UTF-8 in the buffer, in one call.
                if (!_midSequence)
                {
                    int w = Compat.DecodeUtf8Block(_bytes, _bytePos, _byteLen - _bytePos, buffer, index + n, count - n, out int used);
                    if (w > 0)
                    {
                        Runtime.Utf8BlockChars += w;
                        _bytePos += used;
                        BytePosition += used;
                        n += w;
                        continue;
                    }
                }
            }
            // UTF-16LE between characters with whole units in the buffer: the units up to the next surrogate, copied.
            if (_utf16le && Newline == NewlineStyle.Lf && !SharesStreamWithWriter && !_midSequence
                && _pendingPos >= _pendingLen && _carryLen == 0 && _bytePos + 1 < _byteLen)
            {
                int w16 = Compat.CopyUtf16LeUnits(_bytes, _bytePos, _byteLen - _bytePos, buffer, index + n, count - n);
                if (w16 > 0)
                {
                    _bytePos += 2 * w16;
                    BytePosition += 2 * w16;
                    n += w16;
                    Runtime.Utf16BlockChars += w16;
                    continue;
                }
            }
            int c = Read();
            if (c == -1) break;
            buffer[index + n++] = (char)c;
        }
        return n;
    }

    /// <summary>The rest of the current line, when it lies wholly in the byte buffer.</summary>
    public bool TryReadLineInBuffer(out string line, out bool hadNewline)
    {
        line = "";
        hadNewline = false;
        if (Newline != NewlineStyle.Lf || !(_utf8 || _latin1 || _ascii) || SharesStreamWithWriter) return false;
        if (_pendingPos < _pendingLen || _carryLen > 0 || _bytePos >= _byteLen) return false;
        int nl = System.Array.IndexOf(_bytes, (byte)'\n', _bytePos, _byteLen - _bytePos);
        if (nl < 0) return false;
        int n = nl - _bytePos;
        if (_ascii)
        {
            // Bytes below 0x80 only; a line with any other byte is the decoder's (it replaces them).
            if (!Compat.IsAscii(_bytes, _bytePos, n)) return false;
            line = n == 0 ? "" : System.Text.Encoding.ASCII.GetString(_bytes, _bytePos, n);
            _bytePos = nl + 1;
            BytePosition += n + 1;
            hadNewline = true;
            return true;
        }
        if (_latin1)
        {
            // Every byte is the character of that code: no validation, no decoder.
            line = n == 0 ? "" : CurrentEncoding.GetString(_bytes, _bytePos, n);
            _bytePos = nl + 1;
            BytePosition += n + 1;
            hadNewline = true;
            return true;
        }
        bool ascii = Compat.IsAscii(_bytes, _bytePos, n);
        if (ascii)
            line = n == 0 ? "" : System.Text.Encoding.ASCII.GetString(_bytes, _bytePos, n);
        else
        {
            // The same characters the decoder gives, for bytes that are well-formed; for anything
            // else the decoder path handles the line.
            if (!Compat.IsWellFormedUtf8(_bytes, _bytePos, nl)) return false;
            line = System.Text.Encoding.UTF8.GetString(_bytes, _bytePos, n);
        }
        _bytePos = nl + 1;
        BytePosition += n + 1;
        hadNewline = true;
        return true;
    }

#if !NETSTANDARD2_0
    private char[]? _lineScratch;
#endif

    /// <summary>The rest of the current line as the characters of a new array, when it lies wholly in the byte buffer: the
    /// same preconditions as <see cref="TryReadLineInBuffer"/>, but the bytes are validated and decoded in one pass
    /// straight into the characters (no intermediate string, no second copy). False for a line that is not
    /// well-formed UTF-8, which the decoder path handles.</summary>
    public bool TryReadLineChars(out char[] chars, out bool hadNewline)
    {
        chars = System.Array.Empty<char>();
        hadNewline = false;
#if NETSTANDARD2_0
        return false;
#else
        if (Newline != NewlineStyle.Lf || !(_utf8 || _latin1) || SharesStreamWithWriter) return false;
        if (_pendingPos < _pendingLen || _carryLen > 0 || _bytePos >= _byteLen) return false;
        int nl = System.Array.IndexOf(_bytes, (byte)'\n', _bytePos, _byteLen - _bytePos);
        if (nl < 0) return false;
        int n = nl - _bytePos;
        if (_latin1)
        {
            if (n > 0)
            {
                var lbuf = n <= 4096 ? (_lineScratch ??= new char[4096]) : new char[n];
                int w = CurrentEncoding.GetChars(_bytes, _bytePos, n, lbuf, 0);
                chars = (ReferenceEquals(lbuf, _lineScratch) || w != lbuf.Length)
                    ? new System.ReadOnlySpan<char>(lbuf, 0, w).ToArray()
                    : lbuf;
            }
            _bytePos = nl + 1;
            BytePosition += n + 1;
            hadNewline = true;
            return true;
        }
        if (n > 0)
        {
            var buf = n <= 4096 ? (_lineScratch ??= new char[4096]) : new char[n];
            var status = System.Text.Unicode.Utf8.ToUtf16(new ReadOnlySpan<byte>(_bytes, _bytePos, n),
                                                          new System.Span<char>(buf), out _, out int written,
                                                          replaceInvalidSequences: false);
            if (status != System.Buffers.OperationStatus.Done) return false;
            chars = (ReferenceEquals(buf, _lineScratch) || written != buf.Length)
                ? new System.ReadOnlySpan<char>(buf, 0, written).ToArray()
                : buf;
        }
        _bytePos = nl + 1;
        BytePosition += n + 1;
        hadNewline = true;
        return true;
#endif
    }

    public enum SpanStatus { Complete, PrefixOnly, Eof, NotPlain }

    /// <summary>Append the ASCII prefix of one LF-terminated line, through buffer refills.</summary>
    public SpanStatus ReadAsciiLineInto(System.Text.StringBuilder sb, out bool hadNewline)
    {
        hadNewline = false;
        if (Newline != NewlineStyle.Lf || !(_utf8 || _latin1 || _ascii) || SharesStreamWithWriter
            || _pendingPos < _pendingLen || _carryLen > 0 || _midSequence)
            return SpanStatus.NotPlain;
        SpanLineHits++;
        while (true)
        {
            if (_bytePos >= _byteLen)
            {
                int got = _stream.Read(_bytes, 0, _bytes.Length);
                _bytePos = 0;
                _byteLen = got;
                if (got <= 0) return SpanStatus.Eof;
                _fillEnd += got;
            }
            int avail = _byteLen - _bytePos;
            int nl = System.Array.IndexOf(_bytes, (byte)'\n', _bytePos, avail);
            int end = nl >= 0 ? nl : _byteLen;
            int asciiEnd = _bytePos;
            while (asciiEnd < end && _bytes[asciiEnd] < 0x80) asciiEnd++;
            if (asciiEnd > _bytePos)
            {
                sb.Append(System.Text.Encoding.ASCII.GetString(_bytes, _bytePos, asciiEnd - _bytePos));
                BytePosition += asciiEnd - _bytePos;
                _bytePos = asciiEnd;
            }
            if (_bytePos < end) return SpanStatus.PrefixOnly;
            if (nl >= 0)
            {
                _bytePos = nl + 1;
                BytePosition += 1;
                hadNewline = true;
                return SpanStatus.Complete;
            }
        }
    }

    public override string? ReadLine()
    {
        int first = Read();
        if (first == -1) return null;
        var sb = new System.Text.StringBuilder();
        int c = first;
        while (c != -1 && c != '\n')
        {
            if (c == '\r')
            {
                if (Peek() == '\n') Read();
                return sb.ToString();
            }
            sb.Append((char)c);
            c = Read();
        }
        return sb.ToString();
    }

    public override string ReadToEnd()
    {
        var sb = new System.Text.StringBuilder();
        int c;
        while ((c = Read()) != -1) sb.Append((char)c);
        return sb.ToString();
    }

    protected override void Dispose(bool disposing)
    {
        Runtime.Utf8DirectSequences += _u8Seqs; Runtime.Utf16DirectUnits += _u16Units;
        _u8Seqs = 0; _u16Units = 0;
        if (disposing) _stream.Dispose();
        base.Dispose(disposing);
    }
}

/// <summary>A character writer that knows the column it is at: the number of
/// characters written since the last newline. FORMAT ~T, the pretty printer and
/// DOTCL:CHARPOS ask it, so text that started earlier on the line is counted.</summary>
public interface IColumnWriter
{
    int Column { get; }
}

/// <summary>A writer that can take back the spaces and tabs it was last given, which the pretty
/// printer does before a line break it emits. The writers of console and file streams hold such
/// blanks back until the next character, a flush or the close; a writer on a string simply
/// shortens its string.</summary>
public interface IBlankTrimmingWriter
{
    /// <summary>Drop the blanks at the end of what was written; returns how many.</summary>
    int TrimTrailingBlanks();
}

internal static class BlankSplit
{
    /// <summary>Number of space and tab characters at the end of TEXT.</summary>
    public static int Trailing(ReadOnlySpan<char> text)
    {
        int n = 0;
        while (n < text.Length && (text[text.Length - 1 - n] == ' ' || text[text.Length - 1 - n] == '\t')) n++;
        return n;
    }
}

/// <summary>Column bookkeeping shared by the column-tracking writers.</summary>
internal static class ColumnCount
{
    public static int After(int col, ReadOnlySpan<char> text)
    {
        int nl = text.LastIndexOf('\n');
        return nl < 0 ? col + text.Length : text.Length - nl - 1;
    }
}

/// <summary>StreamWriter of an output file stream that counts its column.
/// A subclass, so the code that flushes or repositions a file stream through
/// its StreamWriter keeps working.</summary>
public sealed class ColumnStreamWriter : StreamWriter, IColumnWriter, IBlankTrimmingWriter
{
    private int _col;
    public int Column => _col;
    // What #\Newline is written as; null while the line end is LF, so the
    // default path does no more than test it.
    private string? _eol;
    // Spaces and tabs written last and not yet passed on (see IBlankTrimmingWriter).
    private string? _held;

    /// <summary>The reader of an :IO file stream, which is told before each write (see
    /// ByteTrackingReader.PrepareForWrite).</summary>
    public ByteTrackingReader? SharedReader;

    public ColumnStreamWriter(System.IO.Stream s) : base(s) { }
    public ColumnStreamWriter(System.IO.Stream s, System.Text.Encoding enc) : base(s, enc) { }

    /// <summary>The line end of the external format (see NewlineStyle).</summary>
    public NewlineStyle Newline
    {
        get => _eol == null ? NewlineStyle.Lf : _eol.Length == 2 ? NewlineStyle.Crlf : NewlineStyle.Cr;
        set
        {
            _eol = value switch { NewlineStyle.Crlf => "\r\n", NewlineStyle.Cr => "\r", _ => null };
            if (_eol != null) NewLine = _eol;
        }
    }

    private string Translate(string text) =>
        text.IndexOf('\n') < 0 ? text : text.Replace("\n", _eol!);

    private void Emit(ReadOnlySpan<char> text, string? whole = null)
    {
        if (text.Length == 0) return;
        SharedReader?.PrepareForWrite();
        if (!Runtime.PprintHoldsBlanks)
        {
            Release();
            WriteText(text, whole);
            _col = ColumnCount.After(_col, text);
            return;
        }
        int blanks = BlankSplit.Trailing(text);
        if (blanks == text.Length)
        {
            _held = _held == null ? text.ToString() : _held + text.ToString();
        }
        else
        {
            Release();
            var body = blanks == 0 ? text : text.Slice(0, text.Length - blanks);
            base.Write(_eol != null ? Translate(body.ToString()) : body.ToString());
            if (blanks > 0) _held = text.Slice(text.Length - blanks).ToString();
        }
        _col = ColumnCount.After(_col, text);
    }

    private void Release()
    {
        if (_held != null) { base.Write(_held); _held = null; }
    }

    private readonly char[] _one = new char[1];

    // The text goes to the base writer as it is: WHOLE when the caller has it as a string, one character
    // through a buffer that stays; before, every write made a string of its span (24 bytes for one char).
    private void WriteText(ReadOnlySpan<char> text, string? whole)
    {
        if (_eol != null) { base.Write(Translate(whole ?? text.ToString())); return; }
        if (whole != null) { base.Write(whole); return; }
        if (text.Length == 1) { _one[0] = text[0]; base.Write(_one, 0, 1); return; }
        base.Write(text.ToString());
    }

    public int TrimTrailingBlanks()
    {
        int n = _held?.Length ?? 0;
        _held = null;
        _col = Math.Max(0, _col - n);
        return n;
    }

    /// <summary>Calls answered by TryWriteCharPlain; read by a test to see that the plain path is taken.</summary>
    internal long PlainHits;

    /// <summary>One character, written as it is, when nothing special is in play: the line end is LF, no reader shares
    /// the stream and no blanks are held back. The caller has checked that no pretty-printer block is open.
    /// Otherwise false with nothing written, and Write(char) takes it.</summary>
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    internal bool TryWriteCharPlain(char c)
    {
        if (_eol != null || SharedReader != null || _held != null) return false;
        base.Write(c);
        _col = c == '\n' ? 0 : _col + 1;
        PlainHits++;
        return true;
    }

    public override void Write(char value) => Emit(stackalloc char[] { value });
    public override void Write(string? value) { if (value != null) Emit(value.AsSpan(), value); }
    public override void Write(char[] buffer, int index, int count) => Emit(new ReadOnlySpan<char>(buffer, index, count));
    public override void Write(char[]? buffer)
    {
        if (buffer == null) return;
        Write(buffer, 0, buffer.Length);
    }
#if !NETSTANDARD2_0
    public override void Write(ReadOnlySpan<char> buffer) => Emit(buffer);
    public override void WriteLine(ReadOnlySpan<char> buffer)
    {
        SharedReader?.PrepareForWrite();
        Release();
        if (_eol != null) { base.Write(Translate(new string(buffer))); base.Write(_eol); }
        else { base.WriteLine(buffer); }
        _col = 0;
    }
#endif
    // NewLine is the line end when one is set, and the base writes it as is.
    public override void WriteLine(string? value)
    {
        SharedReader?.PrepareForWrite();
        Release();
        if (_eol != null) { base.Write(value == null ? "" : Translate(value)); base.Write(_eol); }
        else base.WriteLine(value);
        _col = 0;
    }
    public override void WriteLine()
    {
        SharedReader?.PrepareForWrite();
        Release();
        if (_eol != null) base.Write(_eol); else base.WriteLine();
        _col = 0;
    }
    /// <summary>Flush calls so far, read by a test to see that printing does not flush after every object.</summary>
    internal long FlushCount;
    public override void Flush() { FlushCount++; Release(); base.Flush(); }
    protected override void Dispose(bool disposing)
    {
        if (disposing) Release();
        base.Dispose(disposing);
    }
}

/// <summary>Writer in front of the console (or any host writer) that counts its
/// column, for *STANDARD-OUTPUT* / *TERMINAL-IO* / *ERROR-OUTPUT*.</summary>
public sealed class ColumnTrackingWriter : TextWriter, IColumnWriter, IBlankTrimmingWriter
{
    private readonly TextWriter _inner;
    private int _col;
    // Spaces and tabs written last and not yet passed on (see IBlankTrimmingWriter).
    private string? _held;
    public int Column => _col;
    public TextWriter Inner => _inner;

    public ColumnTrackingWriter(TextWriter inner) : base(inner.FormatProvider)
    {
        _inner = inner;
        CoreNewLine = inner.NewLine.ToCharArray();
    }

    public override System.Text.Encoding Encoding => _inner.Encoding;

    private void Emit(ReadOnlySpan<char> text, string? whole = null)
    {
        if (text.Length == 0) return;
        if (!Runtime.PprintHoldsBlanks)
        {
            Release();
            // As the string it was, or as the one character, not a copy of the span (24 bytes a write).
            if (whole != null) _inner.Write(whole);
            else if (text.Length == 1) _inner.Write(text[0]);
            else _inner.Write(text.ToString());
            _col = ColumnCount.After(_col, text);
            return;
        }
        int blanks = BlankSplit.Trailing(text);
        if (blanks == text.Length)
        {
            _held = _held == null ? text.ToString() : _held + text.ToString();
        }
        else
        {
            if (_held != null) { _inner.Write(_held); _held = null; }
            if (blanks == 0) _inner.Write(text.ToString());
            else
            {
                _inner.Write(text.Slice(0, text.Length - blanks).ToString());
                _held = text.Slice(text.Length - blanks).ToString();
            }
        }
        _col = ColumnCount.After(_col, text);
    }

    private void Release()
    {
        if (_held != null) { _inner.Write(_held); _held = null; }
    }

    public int TrimTrailingBlanks()
    {
        int n = _held?.Length ?? 0;
        _held = null;
        _col = Math.Max(0, _col - n);
        return n;
    }

    public override void Write(char value) => Emit(stackalloc char[] { value });
    public override void Write(string? value) { if (value != null) Emit(value.AsSpan(), value); }
    public override void Write(char[] buffer, int index, int count) => Emit(new ReadOnlySpan<char>(buffer, index, count));
    public override void Write(char[]? buffer) { if (buffer != null) Emit(buffer.AsSpan()); }
#if !NETSTANDARD2_0
    public override void Write(ReadOnlySpan<char> buffer) => Emit(buffer);
    public override void WriteLine(ReadOnlySpan<char> buffer) { Release(); _inner.WriteLine(buffer); _col = 0; }
#endif
    public override void WriteLine(string? value) { Release(); _inner.WriteLine(value); _col = 0; }
    public override void WriteLine() { Release(); _inner.WriteLine(); _col = 0; }
    public override void Flush() { Release(); _inner.Flush(); }
    protected override void Dispose(bool disposing)
    {
        if (disposing) { Release(); _inner.Dispose(); }
        base.Dispose(disposing);
    }
}

public abstract class LispStream : LispObject
{
    public abstract bool IsInput { get; }
    public abstract bool IsOutput { get; }
    /// <summary>Stream type name for ClassOf dispatch (null = "STREAM")</summary>
    public virtual string? StreamTypeName => null;
    /// <summary>True if the stream has been closed.</summary>
    public bool IsClosed { get; set; }
    /// <summary>Pushback buffer for UNREAD-CHAR. -1 means empty.</summary>
    public int UnreadCharValue { get; set; } = -1;
    /// <summary>Element type of the stream. Default is CHARACTER (null means CHARACTER).</summary>
    public LispObject? ElementType { get => _elementType; set { _elementType = value; _charElementState = 0; } }
    private LispObject? _elementType;
    private byte _charElementState;      // 0 not worked out, 1 character, 2 anything else
    /// <summary>True when the element type is a character type (null counts as CHARACTER). The answer is
    /// kept until ElementType is set again, so the per-character READ-CHAR path does not compare names.</summary>
    /// <summary>True when IsCharacterElement has already been worked out and is true: no call, for the per-character path.</summary>
    internal bool IsCharacterElementKnown => _charElementState == 1;

    internal bool IsCharacterElement
    {
        [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
        get => _charElementState == 1 || (_charElementState == 0 && WorkOutCharacterElement());
    }

    private bool WorkOutCharacterElement()
    {
        var et = _elementType;
        bool character = et == null || (et is Symbol sym && sym.Name is "CHARACTER" or "BASE-CHAR" or "STANDARD-CHAR");
        _charElementState = (byte)(character ? 1 : 2);
        return character;
    }
    /// <summary>External format the stream was opened with, as the designator the
    /// caller supplied; null means the implementation default (UTF-8). Reported by
    /// STREAM-EXTERNAL-FORMAT.</summary>
    public LispObject? ExternalFormat { get; set; }
    /// <summary>True if the last character written was a newline (or nothing written yet).</summary>
    /// <summary>True for a file stream opened with :ELEMENT-TYPE :DEFAULT, which takes both
    /// characters and bytes.</summary>
    public bool Bivalent { get; set; }
    public virtual bool AtLineStart { get; set; } = true;
    /// <summary>Cached Reader instance for ReadFromStream, so pushback state is preserved across calls.</summary>
    public Reader? CachedReader { get; set; }
    /// <summary>Shared #n= labels for Reader instances on this stream, so share references work across Reader lifetimes.</summary>
    public Dictionary<int, LispObject>? ShareLabels { get; set; }
    /// <summary>Shared #n# placeholders for Reader instances on this stream.</summary>
    public Dictionary<int, SharePlaceholder>? SharePlaceholders { get; set; }
}

public class LispInputStream : LispStream
{
    public TextReader Reader { get; protected set; }
    public override bool IsInput => true;
    public override bool IsOutput => false;

    public LispInputStream(TextReader reader) => Reader = reader;

    public override string ToString() => "#<INPUT-STREAM>";
}

public class LispOutputStream : LispStream
{
    public TextWriter Writer { get; }
    public override bool IsInput => false;
    public override bool IsOutput => true;

    public LispOutputStream(TextWriter writer) => Writer = writer;

    public override string ToString() => "#<OUTPUT-STREAM>";
}

public class LispBidirectionalStream : LispStream
{
    public TextReader Reader { get; }
    public TextWriter Writer { get; }
    public override bool IsInput => true;
    public override bool IsOutput => true;

    /// <summary>A stream that writes through the same host writer and so shares its
    /// line state: what one has written, the other's FRESH-LINE and ~&amp; account for.</summary>
    public LispStream? LineStateOwner { get; set; }
    public override bool AtLineStart
    {
        get => LineStateOwner?.AtLineStart ?? base.AtLineStart;
        set { if (LineStateOwner != null) LineStateOwner.AtLineStart = value; else base.AtLineStart = value; }
    }

    public LispBidirectionalStream(TextReader reader, TextWriter writer)
    {
        Reader = reader;
        Writer = writer;
    }

    public override string ToString() => "#<BIDIRECTIONAL-STREAM>";
}

public class LispFileStream : LispStream
{
    public string FilePath { get; }
    public TextReader? InputReader { get; }
    public TextWriter? OutputWriter { get; }
    public override bool IsInput => InputReader != null;
    public override bool IsOutput => OutputWriter != null;
    public override string? StreamTypeName => "FILE-STREAM";
    /// <summary>Original Lisp pathname object used to open this stream (may be a logical pathname).</summary>
    public LispPathname? OriginalPathname { get; set; }
    /// <summary>Output file to delete if this stream is closed abortively.</summary>
    internal string? AbortDeletePath { get; set; }
    /// <summary>For an append stream on an existing file: the length to cut back to on an abortive close.</summary>
    internal long AbortTruncateLength { get; set; } = -1;
    /// <summary>Original file moved aside while this stream writes.</summary>
    internal string? BackupPath { get; set; }
    /// <summary>Keep BackupPath on normal close (:if-exists :rename).</summary>
    internal bool KeepBackup { get; set; }

    private LispObject? _u8Verified;

    /// <summary>True when the element type is exactly (UNSIGNED-BYTE 8): READ-BYTE then moves one byte of the
    /// underlying stream per call. The type object last found to be so is kept, so asking is a comparison.</summary>
    internal bool IsPlainU8()
    {
        var et = ElementType;
        if (et == null) return false;
        if (ReferenceEquals(et, _u8Verified)) return true;
        if (et is Cons c && c.Car is Symbol s && s.Name == "UNSIGNED-BYTE"
            && c.Cdr is Cons c2 && c2.Car is Fixnum f && f.Value == 8 && c2.Cdr is Nil)
        {
            _u8Verified = et;
            return true;
        }
        return false;
    }

    // Input file stream
    public LispFileStream(ByteTrackingReader reader, string path)
    {
        InputReader = reader;
        FilePath = path;
    }

    // Output file stream
    public LispFileStream(StreamWriter writer, string path)
    {
        OutputWriter = writer;
        FilePath = path;
    }

    // Bidirectional file stream
    public LispFileStream(ByteTrackingReader reader, StreamWriter writer, string path)
    {
        InputReader = reader;
        OutputWriter = writer;
        FilePath = path;
        reader.SharesStreamWithWriter = ReferenceEquals(reader.BaseStream, writer.BaseStream);
        if (reader.SharesStreamWithWriter && writer is ColumnStreamWriter csw) csw.SharedReader = reader;
    }

    // Probe (no reader or writer, just path)
    public LispFileStream(string path)
    {
        FilePath = path;
    }

    /// <summary>WRITE-BYTE calls this stream took the plain path; added to Runtime.WriteByteFastHits when the stream
    /// closes (a thread-static count on every byte costs a TLS write).</summary>
    internal long WriteByteHits;

    public void Close()
    {
        if (IsClosed) return;
        IsClosed = true;
        Runtime.WriteByteFastHits += WriteByteHits;
        WriteByteHits = 0;
        try { InputReader?.Close(); } catch (ObjectDisposedException) { }
        try { OutputWriter?.Close(); } catch (ObjectDisposedException) { }
    }

    public override string ToString() => $"#<FILE-STREAM \"{FilePath}\">";
}

internal sealed class BaseCharCheckingStringWriter : StringWriter
{
    private static void Check(char c) => Runtime.CheckBaseChar(c);

    private static void Check(string? value)
    {
        if (value == null) return;
        for (int i = 0; i < value.Length; i++) Check(value[i]);
    }

    public override void Write(char value) { Check(value); base.Write(value); }

    public override void Write(string? value) { Check(value); base.Write(value); }

    public override void Write(char[] buffer, int index, int count)
    {
        for (int i = index; i < index + count; i++) Check(buffer[i]);
        base.Write(buffer, index, count);
    }

#if !NETSTANDARD2_0
    public override void Write(ReadOnlySpan<char> buffer)
    {
        for (int i = 0; i < buffer.Length; i++) Check(buffer[i]);
        base.Write(buffer);
    }
#endif
}

public sealed class LispStringOutputStream : LispOutputStream
{
    // The writer is the base class's Writer; it is always a StringWriter.
    private StringWriter _sw => (StringWriter)Writer;
    public string? ElementTypeName { get; set; }

    /// <summary>The StringBuilder behind the writer when the writer is exactly a StringWriter (the plain case), else
    /// null: WRITE-CHAR appends to it directly. GET-OUTPUT-STREAM-STRING clears the same builder.</summary>
    internal readonly System.Text.StringBuilder? PlainBuilder;

    /// <summary>WRITE-CHAR calls that took the direct path (read by a test).</summary>
    internal long DirectCharWrites;

    public LispStringOutputStream(StringWriter sw, string? elementTypeName = null) : base(sw)
    {
        ElementTypeName = elementTypeName;
        if (sw.GetType() == typeof(StringWriter)) PlainBuilder = sw.GetStringBuilder();
    }

    public string GetString() => _sw.ToString();

    /// <summary>True when the text written so far is empty or ends with a newline.</summary>
    public bool EndsAtLineStart()
    {
        var sb = _sw.GetStringBuilder();
        // Empty: at the start of a line unless the text stands for text written after a column.
        return sb.Length == 0 ? _startColumn == 0 : sb[sb.Length - 1] == '\n';
    }

    /// <summary>The column the text of this stream starts at on its first line.
    /// Zero for a stream of its own; the column of the destination for the
    /// buffer a PRINT-OBJECT method is handed while the printer builds the text
    /// it writes there.</summary>
    public int StartColumn
    {
        get => _startColumn;
        set
        {
            _startColumn = value;
            // A buffer that stands for text written after a column (a ~/fn/ function's stream, the
            // stream PRINT-OBJECT is handed) is not at the start of a line while it is empty and the
            // destination was not: FRESH-LINE and ~& on it ask the destination's line, as in SBCL.
            if (_sw.GetStringBuilder().Length == 0) AtLineStart = value == 0;
        }
    }
    private int _startColumn;

    /// <summary>Get the string and reset the stream (for GET-OUTPUT-STREAM-STRING).</summary>
    public string GetStringAndReset()
    {
        var result = _sw.ToString();
        _sw.GetStringBuilder().Clear();
        // The stream is empty again, so it is at the start of a line (FRESH-LINE already
        // reads the column from the now empty buffer; ~& reads this flag).
        AtLineStart = true;
        _startColumn = 0;
        return result;
    }

    public override string? StreamTypeName => "STRING-STREAM";
    public override string ToString() => "#<STRING-OUTPUT-STREAM>";
}

/// <summary>TextWriter that appends characters to a LispVector with fill-pointer using VECTOR-PUSH-EXTEND.</summary>
public class FillPointerStringWriter : TextWriter, IColumnWriter
{
    private readonly LispVector _vector;
    // Where this stream started writing: what the string held before belongs to
    // the caller, and trimming never reaches into it.
    private readonly int _start;

    public FillPointerStringWriter(LispVector vector)
    {
        _vector = vector;
        _start = vector.Length;
    }

    /// <summary>Remove spaces and tabs this stream wrote at the end of the
    /// string, as the pretty printer does before a line break it emits.
    /// Returns how many were removed.</summary>
    public int TrimTrailingBlanks()
    {
        int fp = _vector.Length, n = fp;
        while (n > _start && _vector.ElementAt(n - 1) is LispChar c
               && (c.Value == ' ' || c.Value == '\t'))
            n--;
        if (n != fp) _vector.SetFillPointer(n);
        return fp - n;
    }

    public override System.Text.Encoding Encoding => System.Text.Encoding.Unicode;

    /// <summary>Characters after the last newline in the string, counting what
    /// it held before this stream started writing.</summary>
    public int Column
    {
        get
        {
            int n = _vector.Length, k = n - 1;
            while (k >= 0 && !(_vector.ElementAt(k) is LispChar c && c.Value == '\n')) k--;
            return n - k - 1;
        }
    }

    private void Check(char c)
    {
        if (_vector.IsBaseCharVector) Runtime.CheckBaseChar(c);
    }

    public override void Write(char value)
    {
        Check(value);
        _vector.VectorPushExtend(LispChar.Make(value), 16);
    }

    public override void Write(char[] buffer, int index, int count)
    {
        for (int i = index; i < index + count; i++)
        {
            Check(buffer[i]);
            _vector.VectorPushExtend(LispChar.Make(buffer[i]), 16);
        }
    }

    public override void Write(string? value)
    {
        if (value == null) return;
        for (int i = 0; i < value.Length; i++)
        {
            Check(value[i]);
            _vector.VectorPushExtend(LispChar.Make(value[i]), 16);
        }
    }
}

/// <summary>String output stream that writes to an existing string (LispVector with fill-pointer).</summary>
public class LispFillPointerStringOutputStream : LispOutputStream
{
    public LispFillPointerStringOutputStream(LispVector vector) : base(new FillPointerStringWriter(vector))
    {
        int n = vector.Length;
        AtLineStart = n == 0 || (vector.ElementAt(n - 1) is LispChar c && c.Value == '\n');
    }

    public override string? StreamTypeName => "STRING-STREAM";
    public override string ToString() => "#<STRING-OUTPUT-STREAM>";
}

public class LispStringInputStream : LispInputStream
{
    /// <summary>The starting offset from the original string (for :start parameter).</summary>
    public int StartOffset { get; set; }
    /// <summary>The :start the stream was made with. FILE-POSITION counts from here.</summary>
    public int Origin { get; }
    /// <summary>The position-tracking wrapper for this stream's reader.</summary>
    public PositionTrackingReader? TrackingReader { get; private set; }
    /// <summary>The full original string (before any slicing). Used for repositioning.</summary>
    private readonly string? _fullString;
    /// <summary>The exclusive end offset in the full string.</summary>
    private readonly int _endOffset;

    public LispStringInputStream(StringReader reader) : base(new PositionTrackingReader(reader))
    {
        TrackingReader = (PositionTrackingReader)Reader;
    }
    public LispStringInputStream(StringReader reader, int startOffset, string? fullString = null, int endOffset = 0)
        : base(new PositionTrackingReader(reader))
    {
        StartOffset = Origin = startOffset;
        TrackingReader = (PositionTrackingReader)Reader;
        _fullString = fullString;
        _endOffset = endOffset;
    }
    public LispStringInputStream(PositionTrackingReader trackingReader, int startOffset = 0, string? fullString = null, int endOffset = 0)
        : base(trackingReader)
    {
        StartOffset = Origin = startOffset;
        TrackingReader = trackingReader;
        _fullString = fullString;
        _endOffset = endOffset;
    }

    /// <summary>The exclusive end of the readable text in the original string.</summary>
    public int EndOffset => _endOffset;

    /// <summary>Current position in the original string.</summary>
    public int Position => StartOffset + (TrackingReader?.Position ?? 0);

    /// <summary>Reposition the stream to an absolute position in the original string.
    /// Recreates the underlying StringReader at the target offset.</summary>
    public bool SeekToPosition(int absolutePosition)
    {
        if (_fullString == null) return false;
        // Allow seeking to the end (== _endOffset), the valid EOF position:
        // (file-position s (length s)) leaves the stream at end-of-input. A
        // position past the end is still rejected.
        if (absolutePosition < Origin || absolutePosition > _endOffset) return false;
        var sub = _fullString.Substring(absolutePosition, _endOffset - absolutePosition);
        var newReader = new PositionTrackingReader(new StringReader(sub));
        Reader = newReader;
        TrackingReader = newReader;
        StartOffset = absolutePosition;
        // A Lisp reader cached by an earlier READ wraps the old TextReader, which
        // is now detached from the stream (and may sit at end of input). Point it at
        // the new one: a READ that is still running (a reader macro that repositions
        // the stream, as scribble's column tracking does) would otherwise carry on
        // from the old position and read characters twice.
        CachedReader?.Retarget(newReader);
        return true;
    }

    public override string? StreamTypeName => "STRING-STREAM";
    public override string ToString() => "#<STRING-INPUT-STREAM>";

    // LOAD and COMPILE-FILE read a source file into a string and hand reader macros
    // a stream over it. A reader macro that records where a form starts (eclector,
    // and through it Coalton) asks FILE-POSITION, and expects what a stream opened
    // on the file would answer: a byte offset, as every file stream in dotcl and in
    // SBCL counts. Over a string the answer would be a character offset, which
    // differs as soon as the file holds a character outside ASCII.
    private bool _fileBytes;
    private int _preambleBytes;
    private int[]? _byteAt;

    /// <summary>Make FILE-POSITION count bytes of the UTF-8 file the text came from,
    /// PREAMBLEBYTES (a byte order mark the text no longer holds) included.</summary>
    public void ReportFileBytes(int preambleBytes)
    {
        _fileBytes = true;
        _preambleBytes = preambleBytes;
    }

    public bool ReportsFileBytes => _fileBytes && _fullString != null;

    private int[] ByteTable()
    {
        if (_byteAt != null) return _byteAt;
        var text = _fullString!;
        var table = new int[text.Length + 1];
        int b = _preambleBytes;
        for (int i = 0; i < text.Length; i++)
        {
            table[i] = b;
            char c = text[i];
            if (c < 0x80) b += 1;
            else if (c < 0x800) b += 2;
            else if (char.IsHighSurrogate(c) && i + 1 < text.Length && char.IsLowSurrogate(text[i + 1]))
            {
                b += 4;
                table[++i] = b;   // the low half: no byte boundary of its own
            }
            else b += 3;
        }
        table[text.Length] = b;
        return _byteAt = table;
    }

    /// <summary>The file byte offset of character position CHARPOS.</summary>
    public long FileByteOf(int charPos)
    {
        var t = ByteTable();
        return t[charPos < 0 ? 0 : charPos >= t.Length ? t.Length - 1 : charPos];
    }

    /// <summary>The character position at file byte offset BYTEPOS, or -1 when BYTEPOS
    /// is not the start of a character.</summary>
    public int CharAtFileByte(long bytePos)
    {
        var t = ByteTable();
        int i = Array.BinarySearch(t, (int)bytePos);
        return i >= 0 ? i : -1;
    }

    /// <summary>The length of a UTF-8 byte order mark at the start of PATH, or 0. A
    /// preamble of another encoding answers -1: those files are not counted in
    /// UTF-8 bytes.</summary>
    public static int Utf8Preamble(string path)
    {
        try
        {
            using var f = System.IO.File.OpenRead(path);
            var head = new byte[3];
            int n = f.Read(head, 0, 3);
            if (n >= 3 && head[0] == 0xEF && head[1] == 0xBB && head[2] == 0xBF) return 3;
            if (n >= 2 && ((head[0] == 0xFF && head[1] == 0xFE) || (head[0] == 0xFE && head[1] == 0xFF)))
                return -1;
            return 0;
        }
        catch { return -1; }
    }
}

/// <summary>TextWriter that multiplexes writes to multiple writers (for broadcast streams).</summary>
public class BroadcastTextWriter : TextWriter
{
    private readonly TextWriter[] _writers;
    public BroadcastTextWriter(TextWriter[] writers) => _writers = writers;
    public override System.Text.Encoding Encoding => _writers.Length > 0 ? _writers[^1].Encoding : System.Text.Encoding.Unicode;
    public override void Write(char value) { foreach (var w in _writers) w.Write(value); }
    public override void Write(string? value) { foreach (var w in _writers) w.Write(value); }
    public override void Write(char[] buffer, int index, int count) { foreach (var w in _writers) w.Write(buffer, index, count); }
    public override void WriteLine(string? value) { foreach (var w in _writers) w.WriteLine(value); }
    public override void Flush() { foreach (var w in _writers) w.Flush(); }
    /// <summary>The column of the first component that knows it.</summary>
    public int? Column
    {
        get
        {
            foreach (var w in _writers)
                if (Runtime.WriterColumn(w) is int c) return c;
            return null;
        }
    }
}

/// <summary>Broadcast stream: output goes to all component streams.</summary>
public class LispBroadcastStream : LispStream
{
    /// <summary>The component streams: native streams, and Gray output streams (CLOS
    /// instances), which a broadcast stream may hold as well.</summary>
    public LispObject[] Streams { get; }
    public override bool IsInput => false;
    public override bool IsOutput => true;
    public override string? StreamTypeName => "BROADCAST-STREAM";

    public LispBroadcastStream(LispObject[] streams) => Streams = streams;

    // The line state belongs to the components: a write to a component directly is
    // seen by FRESH-LINE on the broadcast stream, and a write through the broadcast
    // stream is seen by FRESH-LINE on a component. The first component answers, as in SBCL.
    public override bool AtLineStart
    {
        get
        {
            if (Streams.Length == 0) return base.AtLineStart;
            var last = Streams[0];
            if (last is LispStringOutputStream sout) return sout.EndsAtLineStart();
            if (last is LispStream ls) return ls.AtLineStart;
            return base.AtLineStart;
        }
        set
        {
            base.AtLineStart = value;
            foreach (var c in Streams)
                if (c is LispStream ls && c is not LispStringOutputStream) ls.AtLineStart = value;
        }
    }

    public override string ToString() => "#<BROADCAST-STREAM>";
}

/// <summary>Concatenated stream: reads from component streams in sequence.</summary>
public class LispConcatenatedStream : LispStream
{
    // LispObject[] components: see LispTwoWayStream (Gray stream support).
    public LispObject[] Streams { get; }
    public int CurrentIndex { get; set; } = 0;
    public override bool IsInput => true;
    public override bool IsOutput => false;
    public override string? StreamTypeName => "CONCATENATED-STREAM";

    public LispConcatenatedStream(LispObject[] streams) => Streams = streams;

    public override string ToString() => "#<CONCATENATED-STREAM>";
}

/// <summary>Echo stream: reads from input, echoes to output.</summary>
public class LispEchoStream : LispStream
{
    // LispObject components: see LispTwoWayStream for why (Gray stream support +
    // accessor identity).
    public LispObject InputStream { get; }
    public LispObject OutputStream { get; }
    // See LispTwoWayStream.ResolvedInputCache.
    internal LispStream? ResolvedInputCache;
    // The echoing reader made for the last call, reused while the input stream hands out
    // the same reader (a plain string or file stream does; a concatenated one does not).
    internal EchoingTextReader? EchoReader;
    public override bool IsInput => true;
    public override bool IsOutput => true;
    public override string? StreamTypeName => "ECHO-STREAM";

    public LispEchoStream(LispObject input, LispObject output)
    {
        InputStream = input;
        OutputStream = output;
    }

    public override string ToString() => "#<ECHO-STREAM>";
}

/// <summary>Synonym stream: delegates to the stream stored in a symbol.</summary>
public class LispSynonymStream : LispStream
{
    public Symbol Symbol { get; }
    public override bool IsInput
    {
        get
        {
            if (DynamicBindings.TryGet(Symbol, out var val) && val is LispStream s) return s.IsInput;
            return true; // default if can't resolve
        }
    }
    public override bool IsOutput
    {
        get
        {
            if (DynamicBindings.TryGet(Symbol, out var val) && val is LispStream s) return s.IsOutput;
            return true; // default if can't resolve
        }
    }
    public override string? StreamTypeName => "SYNONYM-STREAM";

    public LispSynonymStream(Symbol sym) => Symbol = sym;

    public override string ToString() => $"#<SYNONYM-STREAM {Symbol.Name}>";
}

/// <summary>Two-way stream: separate input and output streams.</summary>
public class LispTwoWayStream : LispStream
{
    // LispObject (not LispStream) so a Gray CLOS stream (a LispInstance, not a
    // LispStream subclass) can be a component. GetTextReader/GetTextWriter and the
    // byte helpers already resolve composite components and dispatch Gray at the
    // leaf, so holding the original object also preserves accessor identity
    // (two-way-stream-input-stream returns the exact object given).
    public LispObject InputStream { get; }
    public LispObject OutputStream { get; }
    // Native adapter cached when InputStream is a Gray stream, so the char-level
    // read path (which needs a LispStream with a persistent unread-char slot)
    // reads through the Gray protocol. Null when InputStream is already a LispStream.
    internal LispStream? ResolvedInputCache;
    public override bool IsInput => true;
    public override bool IsOutput => true;
    public override string? StreamTypeName => "TWO-WAY-STREAM";

    public LispTwoWayStream(LispObject input, LispObject output)
    {
        InputStream = input;
        OutputStream = output;
    }

    public override string ToString() => "#<TWO-WAY-STREAM>";
}

/// <summary>Binary stream wrapping a raw System.IO.Stream for byte-level I/O.</summary>
public class LispBinaryStream : LispStream
{
    public System.IO.Stream BaseStream { get; }
    public override bool IsInput => BaseStream.CanRead;
    public override bool IsOutput => BaseStream.CanWrite;
    public override string? StreamTypeName => "BINARY-STREAM";

    public LispBinaryStream(System.IO.Stream stream)
    {
        BaseStream = stream;
        ElementType = new Cons(Startup.Sym("UNSIGNED-BYTE"),
                        new Cons(new Fixnum(8), Nil.Instance));
    }

    public override string ToString() => $"#<BINARY-STREAM>";
}

/// <summary>TextReader over a raw byte Stream that does NOT read ahead, so the same
/// stream can serve both character I/O (read-char/read-line) and raw byte I/O
/// (read-byte) without losing buffered bytes: a "bivalent" stream, as SBCL's socket
/// streams are. Characters are decoded one UTF-8 codepoint at a time, pulling only the
/// bytes that codepoint needs; ReadRawByte / PeekRawByte draw from the same byte source
/// (a tiny pushback ring), so char and byte reads stay coordinated.</summary>
public sealed class BivalentStreamReader : System.IO.TextReader
{
    private readonly System.IO.Stream _s;
    // pushback ring for raw bytes (max lookahead = 4 bytes for one UTF-8 codepoint)
    private readonly int[] _pb = new int[8];
    private int _pbHead, _pbCount;

    public BivalentStreamReader(System.IO.Stream s) => _s = s;
    public System.IO.Stream BaseStream => _s;
    /// <summary>The writer on the same .NET stream, when there is one. Its
    /// buffered output is sent before this reader reads, so a program that
    /// writes a request and reads the reply without FORCE-OUTPUT is not left
    /// waiting for a reply to a request that was never sent.</summary>
    internal BivalentStreamWriter? Partner { get; set; }

    private int NextByte()
    {
        if (_pbCount > 0) { int v = _pb[_pbHead]; _pbHead = (_pbHead + 1) % _pb.Length; _pbCount--; return v; }
        if (Partner is { HasPending: true } w) w.Flush();
        return _s.ReadByte();
    }
    private void PushFront(int b)
    {
        _pbHead = (_pbHead - 1 + _pb.Length) % _pb.Length;
        _pb[_pbHead] = b; _pbCount++;
    }

    /// <summary>Raw byte read (read-byte). -1 on EOF.</summary>
    public int ReadRawByte() => NextByte();
    /// <summary>Raw byte peek without consuming. -1 on EOF.</summary>
    public int PeekRawByte()
    {
        int b = NextByte();
        if (b >= 0) PushFront(b);
        return b;
    }

    // Decode one UTF-8 codepoint. When consume is false, the bytes read are pushed back
    // so a peek does not advance the byte position (keeps byte/char reads coordinated).
    private int ReadCodepoint(bool consume)
    {
        int b0 = NextByte();
        if (b0 < 0) return -1;
        if (b0 < 0x80) { if (!consume) PushFront(b0); return b0; }

        int extra, cp;
        if ((b0 & 0xE0) == 0xC0) { extra = 1; cp = b0 & 0x1F; }
        else if ((b0 & 0xF0) == 0xE0) { extra = 2; cp = b0 & 0x0F; }
        else if ((b0 & 0xF8) == 0xF0) { extra = 3; cp = b0 & 0x07; }
        else { if (!consume) PushFront(b0); return 0xFFFD; } // invalid lead byte

        Span<int> got = stackalloc int[4];
        got[0] = b0; int n = 1;
        for (int i = 0; i < extra; i++)
        {
            int bi = NextByte();
            if (bi < 0 || (bi & 0xC0) != 0x80) // truncated / invalid continuation
            {
                if (bi >= 0) PushFront(bi);
                for (int k = n - 1; k >= 1; k--) PushFront(got[k]); // restore consumed continuation bytes
                if (!consume) PushFront(b0);
                return 0xFFFD;
            }
            got[n++] = bi; cp = (cp << 6) | (bi & 0x3F);
        }
        if (!consume) for (int k = n - 1; k >= 0; k--) PushFront(got[k]);
        return cp;
    }

    public override int Read() => ReadCodepoint(true);
    public override int Peek() => ReadCodepoint(false);

    // CLOSE on the Lisp stream closes the stream under it: for a socket that is
    // what ends the connection, and the Lisp stream is all a caller may hold.
    protected override void Dispose(bool disposing)
    {
        if (disposing) _s.Dispose();
        base.Dispose(disposing);
    }

    /// <summary>For LISTEN: false when reading now would wait for the peer. Peek
    /// blocks on a socket until a byte arrives, which is what READ-CHAR does and
    /// what LISTEN must not. Null when the source can not tell without reading.</summary>
    public bool? DataReady()
    {
        if (_pbCount > 0) return true;
        if (Partner is { HasPending: true } w) w.Flush();
#if !NETSTANDARD2_0
        if (_s is InterruptibleSocketStream ns)
        {
            if (ns.DataAvailable) return true;
            // Readable with nothing buffered means the peer has closed: Peek then
            // answers end of file at once, so let it.
            try
            {
                if (ns.Socket.Poll(0, System.Net.Sockets.SelectMode.SelectRead)) return null;
            }
            catch (System.ObjectDisposedException) { return null; }
            return false;
        }
#else
        if (_s is System.Net.Sockets.NetworkStream ns)
            return ns.DataAvailable;
#endif
        return null;
    }
}

/// <summary>TextWriter over a raw byte Stream that writes UTF-8 directly (no buffering,
/// no BOM). Companion to BivalentStreamReader: WriteRawByte emits a raw byte to the same
/// stream, so character and byte output share one sink.</summary>
public sealed class BivalentStreamWriter : System.IO.TextWriter
{
    private readonly System.IO.Stream _s;
    private static readonly System.Text.UTF8Encoding Utf8NoBom = new(false);
    // Output is buffered, as SBCL's socket streams are, and goes out on
    // FORCE-OUTPUT / FINISH-OUTPUT / CLOSE, when the buffer fills, or when the
    // paired reader is about to wait for input. Unbuffered, every WRITE-BYTE
    // and every piece of a protocol message was its own send: a reply went out
    // in as many TCP segments as it had writes.
    private readonly byte[] _buf = new byte[8192];
    private int _len;
    // The buffer is shared with the paired reader, which sends it before it
    // reads, usually from another thread than the writer's (a server reading
    // the next request while a worker writes the reply). Every touch of the
    // buffer holds this lock; without it the two copied into and sent the
    // same bytes at once and the output came out garbled.
    private readonly object _lock = new();

    public BivalentStreamWriter(System.IO.Stream s) => _s = s;
    public System.IO.Stream BaseStream => _s;
    public override System.Text.Encoding Encoding => Utf8NoBom;
    internal bool HasPending => System.Threading.Volatile.Read(ref _len) > 0;

    private void Put(byte[] bytes, int offset, int count)
    {
        lock (_lock)
        {
            if (count > _buf.Length - _len)
            {
                FlushBuffer();
                if (count > _buf.Length) { _s.Write(bytes, offset, count); return; }
            }
            System.Buffer.BlockCopy(bytes, offset, _buf, _len, count);
            _len += count;
        }
    }

    // Callers hold _lock.
    private void FlushBuffer()
    {
        if (_len == 0) return;
        int n = _len;
        _len = 0;
        _s.Write(_buf, 0, n);
    }

    public override void Write(char c)
    {
        var bytes = Utf8NoBom.GetBytes(new[] { c });
        Put(bytes, 0, bytes.Length);
    }
    public override void Write(string? value)
    {
        if (string.IsNullOrEmpty(value)) return;
        var bytes = Utf8NoBom.GetBytes(value);
        Put(bytes, 0, bytes.Length);
    }
    /// <summary>Raw byte write (write-byte).</summary>
    public void WriteRawByte(int b)
    {
        lock (_lock)
        {
            if (_len == _buf.Length) FlushBuffer();
            _buf[_len++] = (byte)b;
        }
    }
    /// <summary>Raw octets (write-sequence of a byte vector).</summary>
    public void WriteRawBytes(byte[] buffer, int offset, int count) => Put(buffer, offset, count);
    public override void Flush()
    {
        lock (_lock)
        {
            FlushBuffer();
            _s.Flush();
        }
    }

    // See BivalentStreamReader.Dispose.
    protected override void Dispose(bool disposing)
    {
        if (disposing)
        {
            try { Flush(); } catch (System.IO.IOException) { } catch (System.ObjectDisposedException) { }
            _s.Dispose();
        }
        base.Dispose(disposing);
    }
}

/// <summary>Buffers the output of a binary stream from DOTNET:TO-STREAM, as
/// SBCL's socket streams do: bytes go out on FINISH-OUTPUT / FORCE-OUTPUT /
/// CLOSE, when the buffer fills, or before a read on the same stream.</summary>
public sealed class WriteBufferedStream : System.IO.Stream
{
    private readonly System.IO.Stream _s;
    private const int BufferSize = 8192;
    // Allocated by the first write: a stream that is only read never needs it.
    private byte[]? _buf;
    private int _len;
    private readonly object _lock = new();

    public WriteBufferedStream(System.IO.Stream s) => _s = s;

    /// <summary>The stream this one buffers writes for.</summary>
    internal System.IO.Stream Inner => _s;

    public override bool CanRead => _s.CanRead;
    public override bool CanWrite => _s.CanWrite;
    public override bool CanSeek => false;
    public override long Length => throw new System.NotSupportedException();
    public override long Position
    {
        get => throw new System.NotSupportedException();
        set => throw new System.NotSupportedException();
    }
    public override long Seek(long offset, System.IO.SeekOrigin origin) => throw new System.NotSupportedException();
    public override void SetLength(long value) => throw new System.NotSupportedException();

    // Callers hold _lock.
    private void FlushBuffer()
    {
        if (_len == 0) return;
        int n = _len;
        _len = 0;
        _s.Write(_buf!, 0, n);
    }

    private void FlushPending()
    {
        if (System.Threading.Volatile.Read(ref _len) == 0) return;
        lock (_lock) FlushBuffer();
    }

    public override int Read(byte[] buffer, int offset, int count)
    {
        FlushPending();
        return _s.Read(buffer, offset, count);
    }

    public override int ReadByte()
    {
        FlushPending();
        return _s.ReadByte();
    }

    public override void Write(byte[] buffer, int offset, int count)
    {
        lock (_lock)
        {
            if (count > BufferSize - _len)
            {
                FlushBuffer();
                if (count > BufferSize) { _s.Write(buffer, offset, count); return; }
            }
            _buf ??= new byte[BufferSize];
            System.Buffer.BlockCopy(buffer, offset, _buf, _len, count);
            _len += count;
        }
    }

    public override void WriteByte(byte value)
    {
        lock (_lock)
        {
            if (_len == BufferSize) FlushBuffer();
            _buf ??= new byte[BufferSize];
            _buf[_len++] = value;
        }
    }

    public override void Flush()
    {
        lock (_lock)
        {
            FlushBuffer();
            _s.Flush();
        }
    }

    protected override void Dispose(bool disposing)
    {
        if (disposing)
        {
            try { Flush(); } catch (System.IO.IOException) { } catch (System.ObjectDisposedException) { }
            _s.Dispose();
        }
        base.Dispose(disposing);
    }
}

#if !NETSTANDARD2_0
/// <summary>Reads wait in Socket.Poll slices and run queued INTERRUPT-THREAD
/// functions in between: a blocking Socket.Receive never sees Thread.Interrupt.</summary>
public sealed class InterruptibleSocketStream : System.IO.Stream
{
    private const int SliceMicroseconds = 10_000;
    private readonly System.Net.Sockets.NetworkStream _s;

    // Bytes received but not yet read. A byte-at-a-time reader (a request line or header read
    // with READ-BYTE) would otherwise cost a poll and a receive call for every byte; this takes
    // what the socket has in one receive, as SBCL's socket streams do with their buffer.
    private readonly byte[] _rb = new byte[16384];
    private int _rpos, _rlen;

    public InterruptibleSocketStream(System.Net.Sockets.NetworkStream s) => _s = s;
    public System.Net.Sockets.Socket Socket => _s.Socket;
    public bool DataAvailable => _rpos < _rlen || _s.DataAvailable;

    private bool Fill()
    {
        WaitReadable();
        _rpos = 0;
        _rlen = _s.Read(_rb, 0, _rb.Length);
        return _rlen > 0;
    }

    public override bool CanRead => _s.CanRead;
    public override bool CanWrite => _s.CanWrite;
    public override bool CanSeek => false;
    public override long Length => throw new System.NotSupportedException();
    public override long Position
    {
        get => throw new System.NotSupportedException();
        set => throw new System.NotSupportedException();
    }
    public override long Seek(long offset, System.IO.SeekOrigin origin) => throw new System.NotSupportedException();
    public override void SetLength(long value) => throw new System.NotSupportedException();

    private void WaitReadable() => WaitReadable(_s.Socket);

    /// <summary>Wait until SOCK can be read (data, a pending connection on a listening socket, or the
    /// other end closing), in Poll slices that run the functions INTERRUPT-THREAD queued, so DESTROY-THREAD
    /// and INTERRUPT-THREAD reach a thread waiting here. Honours the socket's ReceiveTimeout.</summary>
    public static void WaitReadable(System.Net.Sockets.Socket sock)
    {
        try { if (sock.Available > 0) return; } catch (System.Net.Sockets.SocketException) { }   // a listening socket has no byte count
        int timeoutMs = sock.ReceiveTimeout;
        long deadline = timeoutMs > 0 ? System.Environment.TickCount64 + timeoutMs : long.MaxValue;
        while (true)
        {
            if (System.Threading.Volatile.Read(ref Runtime.SafepointInterruptsPending) != 0)
            {
                int mvCount = CallTls.MvCount;
                Runtime.RunPendingInterruptsAtSafepoint();
                CallTls.MvCount = mvCount;
            }
            long left = deadline - System.Environment.TickCount64;
            if (left <= 0)
                throw new System.IO.IOException("Unable to read data from the transport connection: timed out.",
                    new System.Net.Sockets.SocketException((int)System.Net.Sockets.SocketError.TimedOut));
            int slice = left >= SliceMicroseconds / 1000 ? SliceMicroseconds : (int)left * 1000;
            if (sock.Poll(slice, System.Net.Sockets.SelectMode.SelectRead)) return;
        }
    }

    /// <summary>Socket.Select on READ for TIMEOUTMICROSECONDS (negative: no limit), in the same slices as WaitReadable,
    /// running the functions INTERRUPT-THREAD queued between them. Leaves only the readable sockets in READ, as
    /// Socket.Select does.</summary>
    public static void SelectReadable(System.Collections.Generic.List<System.Net.Sockets.Socket> read, long timeoutMicroseconds)
    {
        var all = new System.Collections.Generic.List<System.Net.Sockets.Socket>(read);
        long start = System.Diagnostics.Stopwatch.GetTimestamp();
        while (true)
        {
            if (System.Threading.Volatile.Read(ref Runtime.SafepointInterruptsPending) != 0)
            {
                int mvCount = CallTls.MvCount;
                Runtime.RunPendingInterruptsAtSafepoint();
                CallTls.MvCount = mvCount;
            }
            long left = long.MaxValue;
            if (timeoutMicroseconds >= 0)
            {
                long elapsed = (System.Diagnostics.Stopwatch.GetTimestamp() - start) * 1000000L
                               / System.Diagnostics.Stopwatch.Frequency;
                left = System.Math.Max(0L, timeoutMicroseconds - elapsed);
            }
            int slice = (int)System.Math.Min(left, (long)SliceMicroseconds);
            var probe = new System.Collections.Generic.List<System.Net.Sockets.Socket>(all);
            System.Net.Sockets.Socket.Select(probe, null, null, slice);
            if (probe.Count > 0 || left <= slice)
            {
                read.Clear();
                read.AddRange(probe);
                return;
            }
        }
    }

    public override int Read(byte[] buffer, int offset, int count)
        => Read(new System.Span<byte>(buffer, offset, count));

    public override int Read(System.Span<byte> buffer)
    {
        if (buffer.Length == 0) return 0;
        if (_rpos >= _rlen)
        {
            if (buffer.Length >= _rb.Length)
            {
                WaitReadable();
                return _s.Read(buffer);
            }
            if (!Fill()) return 0;
        }
        int n = System.Math.Min(buffer.Length, _rlen - _rpos);
        new System.ReadOnlySpan<byte>(_rb, _rpos, n).CopyTo(buffer);
        _rpos += n;
        return n;
    }

    public override int ReadByte()
    {
        if (_rpos >= _rlen && !Fill()) return -1;
        return _rb[_rpos++];
    }

    public override void Write(byte[] buffer, int offset, int count) => _s.Write(buffer, offset, count);
    public override void Write(System.ReadOnlySpan<byte> buffer) => _s.Write(buffer);
    public override void WriteByte(byte value) => _s.WriteByte(value);
    public override void Flush() => _s.Flush();

    protected override void Dispose(bool disposing)
    {
        if (disposing) _s.Dispose();
        base.Dispose(disposing);
    }
}
#endif

#if !NETSTANDARD2_0
/// <summary>Standard output when it is a file or a pipe: line buffered, as SBCL's is. A line goes out in one
/// write when its newline is written; a partial line waits for FINISH-OUTPUT / FORCE-OUTPUT, for the process to
/// wait on standard input, to start a child or to write to standard error (FlushPending), and for exit.
/// This was a StreamWriter with AutoFlush, one system call per Write call, and WRITE-LINE is two.</summary>
public sealed class StdoutLineWriter : TextWriter
{
    private static StdoutLineWriter? s_current;
    private readonly StreamWriter _w;
    private readonly object _lock = new();
    // Something was written since the last flush.
    private volatile bool _dirty;

    public StdoutLineWriter(StreamWriter w) { _w = w; s_current = this; }

    public override System.Text.Encoding Encoding => _w.Encoding;
    [System.Diagnostics.CodeAnalysis.AllowNull]
    public override string NewLine { get => _w.NewLine; set => _w.NewLine = value ?? "\n"; }

    /// <summary>Send what is waiting, if anything. Cheap when nothing is.</summary>
    public static void FlushPending()
    {
        var c = s_current;
        if (c == null || !c._dirty) return;
        try { lock (c._lock) c.FlushLocked(); } catch (Exception) { }
    }

    private void FlushLocked() { _w.Flush(); _dirty = false; }

    public override void Write(char value)
    {
        lock (_lock)
        {
            _w.Write(value);
            if (value == '\n') FlushLocked(); else _dirty = true;
        }
    }

    public override void Write(string? value)
    {
        if (value == null) return;
        lock (_lock)
        {
            _w.Write(value);
            if (value.Contains('\n')) FlushLocked(); else _dirty = true;
        }
    }

    public override void Write(char[] buffer, int index, int count)
    {
        lock (_lock)
        {
            _w.Write(buffer, index, count);
            if (Array.IndexOf(buffer, '\n', index, count) >= 0) FlushLocked(); else _dirty = true;
        }
    }

    public override void Write(char[]? buffer)
    {
        if (buffer != null) Write(buffer, 0, buffer.Length);
    }

    public override void Write(ReadOnlySpan<char> buffer)
    {
        lock (_lock)
        {
            _w.Write(buffer);
            if (buffer.IndexOf('\n') >= 0) FlushLocked(); else _dirty = true;
        }
    }

    public override void WriteLine(string? value)
    {
        lock (_lock)
        {
            _w.WriteLine(value);
            FlushLocked();
        }
    }

    public override void WriteLine()
    {
        lock (_lock)
        {
            _w.WriteLine();
            FlushLocked();
        }
    }

    public override void Flush()
    {
        lock (_lock) FlushLocked();
    }

    protected override void Dispose(bool disposing)
    {
        if (disposing) { try { Flush(); } catch (Exception) { } }
        base.Dispose(disposing);
    }
}

/// <summary>Standard error when standard output is a StdoutLineWriter: what is waiting on standard output goes
/// first, so the two reach a shared file or pipe in the order they were written.</summary>
public sealed class FlushStdoutFirstWriter : TextWriter
{
    private readonly TextWriter _inner;
    public FlushStdoutFirstWriter(TextWriter inner) { _inner = inner; }

    public override System.Text.Encoding Encoding => _inner.Encoding;
    [System.Diagnostics.CodeAnalysis.AllowNull]
    public override string NewLine { get => _inner.NewLine; set => _inner.NewLine = value ?? "\n"; }

    public override void Write(char value) { StdoutLineWriter.FlushPending(); _inner.Write(value); }
    public override void Write(string? value) { StdoutLineWriter.FlushPending(); _inner.Write(value); }
    public override void Write(char[] buffer, int index, int count) { StdoutLineWriter.FlushPending(); _inner.Write(buffer, index, count); }
    public override void Write(ReadOnlySpan<char> buffer) { StdoutLineWriter.FlushPending(); _inner.Write(buffer); }
    public override void WriteLine(string? value) { StdoutLineWriter.FlushPending(); _inner.WriteLine(value); }
    public override void WriteLine() { StdoutLineWriter.FlushPending(); _inner.WriteLine(); }
    public override void Flush() { StdoutLineWriter.FlushPending(); _inner.Flush(); }
}

#endif

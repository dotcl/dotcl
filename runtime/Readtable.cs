namespace DotCL;

/// <summary>Character syntax types as defined by CLHS 2.1.4.</summary>
public enum SyntaxType
{
    Constituent,
    Whitespace,
    TerminatingMacro,
    NonTerminatingMacro,
    SingleEscape,
    MultipleEscape,
    Invalid
}

/// <summary>Readtable case modes as defined by CLHS 23.1.2.</summary>
public enum ReadtableCase
{
    Upcase,
    Downcase,
    Preserve,
    Invert
}

/// <summary>
/// CL readtable object (CLHS 2.1.4, 23.2).
/// Maps characters to syntax types and reader macro functions.
/// </summary>
public class LispReadtable : LispObject
{
    // Syntax type for each character. Characters not in this map are Constituent by default.
    private readonly CharSyntaxMap _syntaxTypes = new();

    // Reader macro functions: char -> C# delegate (stream, char) -> LispObject?
    // null return means "no value produced" (re-enter step 1)
    private readonly CharMap<Func<Reader, char, LispObject?>> _macroFunctions = new();

    // Which macro characters are non-terminating
    private readonly CharBitSet _nonTerminating = new();

    // Original Lisp function objects for user-set macro characters
    // Used by GET-MACRO-CHARACTER to return the function the user passed to SET-MACRO-CHARACTER
    private readonly CharMap<LispObject> _lispMacroFunctions = new();

    // Dispatch tables: dispatching-char -> (sub-char -> dispatch function(stream, sub-char, numarg))
    private readonly CharMap<CharMap<Func<Reader, char, int, LispObject?>>> _dispatchTables = new();

    // Original Lisp function objects for user-set dispatch macro sub-characters
    // Used by GET-DISPATCH-MACRO-CHARACTER to return the function the user passed to SET-DISPATCH-MACRO-CHARACTER
    private readonly CharMap<CharMap<LispObject>> _lispDispatchFunctions = new();

    // The inner tables of _dispatchTables / _lispDispatchFunctions are objects shared with the readtable
    // this one was cloned from (or that was cloned from this one): a write to one of them first replaces
    // them all with copies of this readtable's own (OwnInnerTables).
    private bool _innerShared;

    // The reader macro function of every dispatching macro character, in every
    // readtable. One object rather than one per readtable: the dispatcher is the
    // same in all of them and resolves the dispatch table from the readtable in
    // force, so what a readtable owns is the table, not the function. Sharing it
    // is what lets GET-MACRO-CHARACTER answer EQ for # in two copies of a
    // readtable, which is how a merge decides the two agree (ReaderMacroWrappers).
    private static readonly Func<Reader, char, LispObject?> _dispatchMacroFunction =
        (reader, c) => reader.DispatchMacro(c);

    public ReadtableCase Case { get; set; } = ReadtableCase.Upcase;

    /// <summary>Get the syntax type of a character.</summary>
    public SyntaxType GetSyntaxType(char ch)
    {
        if (_syntaxTypes.TryGetValue(ch, out var st))
            return st;
        // Default: printable characters are Constituent, control chars are Invalid
        if (ch >= ' ' && ch <= '~') return SyntaxType.Constituent;
        if (ch == '\x7F') return SyntaxType.Invalid; // Rubout/DEL is invalid
        if (ch > '~') return SyntaxType.Constituent; // extended chars
        return SyntaxType.Invalid;
    }

    /// <summary>Set the syntax type of a character.</summary>
    public void SetSyntaxType(char ch, SyntaxType type)
    {
        _syntaxTypes.Set(ch, type);
        SyntaxVersion++;
    }

    /// <summary>Counts every change to the syntax types of this readtable (the printer keeps
    /// per-symbol answers that depend on them).</summary>
    public int SyntaxVersion;

    /// <summary>Check if a character is a macro character (terminating or non-terminating).</summary>
    public bool IsMacroCharacter(char ch)
    {
        var st = GetSyntaxType(ch);
        return st == SyntaxType.TerminatingMacro || st == SyntaxType.NonTerminatingMacro;
    }

    /// <summary>Check if a macro character is non-terminating.</summary>
    public bool IsNonTerminating(char ch) => _nonTerminating.Contains(ch);

    /// <summary>Get the reader macro function for a character, or null.</summary>
    public Func<Reader, char, LispObject?>? GetMacroFunction(char ch)
    {
        return _macroFunctions.TryGetValue(ch, out var fn) ? fn : null;
    }

    /// <summary>Set a reader macro function for a character.</summary>
    public void SetMacroCharacter(char ch, Func<Reader, char, LispObject?> fn, bool nonTerminating, LispObject? lispFn = null)
    {
        _macroFunctions[ch] = fn;
        if (lispFn != null)
            _lispMacroFunctions[ch] = lispFn;
        else
            _lispMacroFunctions.Remove(ch);
        SetSyntaxType(ch, nonTerminating ? SyntaxType.NonTerminatingMacro : SyntaxType.TerminatingMacro);
        if (nonTerminating)
            _nonTerminating.Add(ch);
        else
            _nonTerminating.Remove(ch);
    }

    /// <summary>Make a character an ordinary constituent again: no macro function, not a
    /// dispatching character. What SET-MACRO-CHARACTER with a NIL function asks for, as SBCL
    /// does, so that restoring the value GET-MACRO-CHARACTER gave for a non-macro character works.</summary>
    public void ClearMacroCharacter(char ch)
    {
        _macroFunctions.Remove(ch);
        _lispMacroFunctions.Remove(ch);
        _dispatchTables.Remove(ch);
        _nonTerminating.Remove(ch);
        SetSyntaxType(ch, SyntaxType.Constituent);
    }

    /// <summary>Get the Lisp function object for a macro character, or null if built-in.</summary>
    public LispObject? GetLispMacroFunction(char ch)
    {
        return _lispMacroFunctions.TryGetValue(ch, out var fn) ? fn : null;
    }

    /// <summary>Make a character into a dispatching macro character.</summary>
    public void MakeDispatchMacroCharacter(char ch, bool nonTerminating)
    {
        SetSyntaxType(ch, nonTerminating ? SyntaxType.NonTerminatingMacro : SyntaxType.TerminatingMacro);
        if (nonTerminating) _nonTerminating.Add(ch); else _nonTerminating.Remove(ch);
        if (!_dispatchTables.ContainsKey(ch))
            _dispatchTables[ch] = new CharMap<Func<Reader, char, int, LispObject?>>();
        // The shared dispatcher, not a closure over this readtable.
        _macroFunctions[ch] = _dispatchMacroFunction;
    }

    /// <summary>Get the dispatch table for a dispatching macro character.</summary>
    internal CharMap<Func<Reader, char, int, LispObject?>>? GetDispatchTable(char ch)
    {
        return _dispatchTables.TryGetValue(ch, out var table) ? table : null;
    }

    /// <summary>Set a dispatch sub-character function.</summary>
    public void SetDispatchMacroCharacter(char dispChar, char subChar, Func<Reader, char, int, LispObject?> fn, LispObject? lispFn = null)
    {
        OwnInnerTables();
        if (!_dispatchTables.TryGetValue(dispChar, out var table))
            // PROGRAM-ERROR is the right class here (calling this on a character
            // that was never made dispatching is a program bug), but a raw
            // System.Exception reaches the user as one only by accident, via the
            // CLR-exception mapping.
            throw new LispErrorException(new LispProgramError(
                $"SET-DISPATCH-MACRO-CHARACTER: {dispChar} is not a dispatching macro character"));
        var upper = CharCase.SimpleUpper(subChar);
        table[upper] = fn;
        if (lispFn != null)
        {
            if (!_lispDispatchFunctions.TryGetValue(dispChar, out var lispTable))
            {
                lispTable = new CharMap<LispObject>();
                _lispDispatchFunctions[dispChar] = lispTable;
            }
            lispTable[upper] = lispFn;
        }
        else if (_lispDispatchFunctions.TryGetValue(dispChar, out var lispTable2))
        {
            lispTable2.Remove(upper);
        }
    }

    /// <summary>Remove the function of a dispatch sub-character.</summary>
    public void ClearDispatchMacroCharacter(char dispChar, char subChar)
    {
        OwnInnerTables();
        if (!_dispatchTables.TryGetValue(dispChar, out var table))
            throw new LispErrorException(new LispProgramError(
                $"SET-DISPATCH-MACRO-CHARACTER: {dispChar} is not a dispatching macro character"));
        var upper = CharCase.SimpleUpper(subChar);
        table.Remove(upper);
        if (_lispDispatchFunctions.TryGetValue(dispChar, out var lispTable))
            lispTable.Remove(upper);
    }

    /// <summary>Get a dispatch sub-character C# function, or null.</summary>
    public Func<Reader, char, int, LispObject?>? GetDispatchMacroCharacter(char dispChar, char subChar)
    {
        if (!_dispatchTables.TryGetValue(dispChar, out var table)) return null;
        return table.TryGetValue(CharCase.SimpleUpper(subChar), out var fn) ? fn : null;
    }

    /// <summary>Get the Lisp function object for a dispatch sub-character, or null if built-in or unset.</summary>
    public LispObject? GetLispDispatchMacroFunction(char dispChar, char subChar)
    {
        if (!_lispDispatchFunctions.TryGetValue(dispChar, out var lispTable)) return null;
        return lispTable.TryGetValue(CharCase.SimpleUpper(subChar), out var fn) ? fn : null;
    }

    /// <summary>
    /// Copy syntax from one character to another (set-syntax-from-char).
    /// Copies syntax type and reader macro function. For dispatching macro chars,
    /// copies the entire dispatch table.
    /// </summary>
    public void CopySyntax(char toChar, char fromChar, LispReadtable fromReadtable)
    {
        var st = fromReadtable.GetSyntaxType(fromChar);
        SetSyntaxType(toChar, st);

        // Copy macro function if any
        var fn = fromReadtable.GetMacroFunction(fromChar);
        if (fn != null)
            _macroFunctions[toChar] = fn;
        else
            _macroFunctions.Remove(toChar);

        // Copy Lisp function object if any
        var lispFn = fromReadtable.GetLispMacroFunction(fromChar);
        if (lispFn != null)
            _lispMacroFunctions[toChar] = lispFn;
        else
            _lispMacroFunctions.Remove(toChar);

        // Copy non-terminating status
        if (fromReadtable._nonTerminating.Contains(fromChar))
            _nonTerminating.Add(toChar);
        else
            _nonTerminating.Remove(toChar);

        // Copy dispatch table if dispatching macro character
        if (fromReadtable._dispatchTables.TryGetValue(fromChar, out var srcTable))
        {
            var newTable = new CharMap<Func<Reader, char, int, LispObject?>>();
            newTable.CopyFrom(srcTable);
            _dispatchTables[toChar] = newTable;
            _macroFunctions[toChar] = _dispatchMacroFunction;
        }
        else
        {
            _dispatchTables.Remove(toChar);
        }
    }

    /// <summary>Copy all data from source readtable into this readtable (in-place).</summary>
    public void CopyFrom(LispReadtable source)
    {
        Case = source.Case;
        _syntaxTypes.CopyFrom(source._syntaxTypes);
        SyntaxVersion++;
        _macroFunctions.Clear();
        _macroFunctions.CopyFrom(source._macroFunctions);
        _lispMacroFunctions.Clear();
        _lispMacroFunctions.CopyFrom(source._lispMacroFunctions);
        _nonTerminating.CopyFrom(source._nonTerminating);
        _dispatchTables.Clear();
        source._dispatchTables.ForEach((k, v) =>
        {
            var t = new CharMap<Func<Reader, char, int, LispObject?>>();
            t.CopyFrom(v);
            _dispatchTables[k] = t;
        });
        _lispDispatchFunctions.Clear();
        source._lispDispatchFunctions.ForEach((k, v) =>
        {
            var t = new CharMap<LispObject>();
            t.CopyFrom(v);
            _lispDispatchFunctions[k] = t;
        });
        // The dispatcher is shared, so a copied entry already points at it; the
        // dispatch tables above are what had to be copied.
    }

    /// <summary>Gives this readtable inner dispatch tables of its own when it shares them (see _innerShared).</summary>
    private void OwnInnerTables()
    {
        if (!_innerShared) return;
        _innerShared = false;
        // Parallel lists, not a list of (char, table) tuples: a value-type tuple over a
        // reference type is generic code the runtime has to compile at every start-up.
        var ownKeys = new List<char>();
        var own = new List<CharMap<Func<Reader, char, int, LispObject?>>>();
        _dispatchTables.ForEach((k, v) =>
        {
            var t = new CharMap<Func<Reader, char, int, LispObject?>>();
            t.CopyFrom(v);
            ownKeys.Add(k);
            own.Add(t);
        });
        for (int i = 0; i < own.Count; i++) _dispatchTables[ownKeys[i]] = own[i];
        var ownLispKeys = new List<char>();
        var ownLisp = new List<CharMap<LispObject>>();
        _lispDispatchFunctions.ForEach((k, v) =>
        {
            var t = new CharMap<LispObject>();
            t.CopyFrom(v);
            ownLispKeys.Add(k);
            ownLisp.Add(t);
        });
        for (int i = 0; i < ownLisp.Count; i++) _lispDispatchFunctions[ownLispKeys[i]] = ownLisp[i];
    }

    /// <summary>Create a deep copy of this readtable.</summary>
    public LispReadtable Clone()
    {
        var copy = new LispReadtable();
        copy.Case = Case;
        copy._syntaxTypes.CopyFrom(_syntaxTypes);
        copy._macroFunctions.CopyFrom(_macroFunctions);
        copy._lispMacroFunctions.CopyFrom(_lispMacroFunctions);
        copy._nonTerminating.CopyFrom(_nonTerminating);
        // The tables of the dispatching characters are shared until either readtable writes to one.
        copy._dispatchTables.CopyFrom(_dispatchTables);
        copy._lispDispatchFunctions.CopyFrom(_lispDispatchFunctions);
        if (copy._dispatchTables.HasEntries || copy._lispDispatchFunctions.HasEntries)
            copy._innerShared = _innerShared = true;
        // The dispatcher is shared, so the copied entries already point at it.
        return copy;
    }

    /// <summary>Apply case conversion to a constituent character per readtable-case.</summary>
    public char ApplyCase(char ch)
    {
        return Case switch
        {
            ReadtableCase.Upcase => CharCase.SimpleUpper(ch),
            ReadtableCase.Downcase => CharCase.SimpleLower(ch),
            ReadtableCase.Preserve => ch,
            ReadtableCase.Invert => ch, // Invert is applied after full token is read
            _ => ch
        };
    }

    public override string ToString() => "#<READTABLE>";

    /// <summary>
    /// Create the standard readtable with default CL syntax (CLHS 2.1.4 Figure 2-7).
    /// Reader macro functions are NOT set here: they must be registered after Reader is available.
    /// </summary>
    public static LispReadtable CreateStandard()
    {
        var rt = new LispReadtable();

        // Whitespace (CLHS 2.1.4): Tab, Newline, Linefeed, Page, Return, Space
        rt.SetSyntaxType('\t', SyntaxType.Whitespace);
        rt.SetSyntaxType('\n', SyntaxType.Whitespace);  // Newline/Linefeed
        rt.SetSyntaxType('\f', SyntaxType.Whitespace);  // Page
        rt.SetSyntaxType('\r', SyntaxType.Whitespace);  // Return
        rt.SetSyntaxType(' ', SyntaxType.Whitespace);

        // Single escape
        rt.SetSyntaxType('\\', SyntaxType.SingleEscape);

        // Multiple escape
        rt.SetSyntaxType('|', SyntaxType.MultipleEscape);

        // Terminating macro characters: " ' ( ) , ; `
        rt.SetSyntaxType('"', SyntaxType.TerminatingMacro);
        rt.SetSyntaxType('\'', SyntaxType.TerminatingMacro);
        rt.SetSyntaxType('(', SyntaxType.TerminatingMacro);
        rt.SetSyntaxType(')', SyntaxType.TerminatingMacro);
        rt.SetSyntaxType(',', SyntaxType.TerminatingMacro);
        rt.SetSyntaxType(';', SyntaxType.TerminatingMacro);
        rt.SetSyntaxType('`', SyntaxType.TerminatingMacro);

        // Non-terminating macro character: #
        rt.SetSyntaxType('#', SyntaxType.NonTerminatingMacro);

        // All other printable ASCII are Constituent by default (handled by GetSyntaxType fallback)

        return rt;
    }
}

/// <summary>
/// The Lisp callable that stands for a reader macro written in C#.
///
/// GET-MACRO-CHARACTER has to hand back something a Lisp caller can FUNCALL,
/// and for the built-in macros there is no Lisp function to hand back -- only a
/// C# delegate -- so one is wrapped around it. Wrapping on every call made the
/// answer a different object every time, which breaks callers that compare what
/// they got: named-readtables decides whether two readtables agree on a
/// character by EQ on the two functions, so merging any two readtables reported
/// a conflict on every character with a built-in macro (the standard " among
/// them) and DEFREADTABLE (:merge :standard) could not run.
///
/// Keyed by the delegate, so the identity of the answer follows the identity of
/// the macro function: COPY-READTABLE shares the delegates it copies, and two
/// copies of the standard readtable therefore agree. Dispatching characters are
/// the exception on purpose -- each readtable gets its own closure over itself,
/// so # differs between copies, which is what SBCL does too.
/// </summary>
public static class ReaderMacroWrappers
{
    private static readonly System.Runtime.CompilerServices.ConditionalWeakTable<object, LispObject> _wrappers = new();

    public static LispObject ForDelegate(object csFn, Func<LispObject> make)
        => _wrappers.GetValue(csFn, _ => make());
}

namespace DotCL;

public static partial class Runtime
{
    // --- I/O ---

    /// <summary>
    /// Applies *PRINT-CASE* to a symbol name string, respecting readtable-case
    /// per CLHS 22.1.3.3.2.
    /// </summary>
    // The printer's control variables, looked up once: Startup.Sym is a dictionary
    // lookup by name, and these are read for every object printed.
    private static Symbol? _symReadtable, _symPrintCase, _symPrintReadably, _symPrintBase,
        _symPrintRadix, _symPrintPretty, _symPprintDispatch, _symStandardOutput;
    private static Symbol SymReadtable => _symReadtable ??= Startup.Sym("*READTABLE*");
    private static Symbol SymPrintCase => _symPrintCase ??= PrintSyms.Case;
    private static Symbol SymPrintReadably => _symPrintReadably ??= PrintSyms.Readably;
    private static Symbol SymPrintBase => _symPrintBase ??= PrintSyms.Base;
    private static Symbol SymPrintRadix => _symPrintRadix ??= PrintSyms.Radix;
    private static Symbol SymPrintPretty => _symPrintPretty ??= PrintSyms.Pretty;
    private static Symbol SymPprintDispatch => _symPprintDispatch ??= PrintSyms.PprintDispatch;
    private static Symbol SymStandardOutput => _symStandardOutput ??= Startup.Sym("*STANDARD-OUTPUT*");

    public static string ApplyPrintCase(string name)
    {
        // Get readtable-case
        var rtSym = SymReadtable;
        LispObject rtVal;
        if (!DynamicBindings.TryGet(rtSym, out rtVal))
            rtVal = rtSym?.Value ?? Nil.Instance;
        ReadtableCase rtCase = ReadtableCase.Upcase;
        if (rtVal is LispReadtable rt) rtCase = rt.Case;
        if (GetPrintReadably()) rtCase = ReadtableCase.Upcase; // must read back under the standard readtable

        // Get *print-case*
        var pcSym = SymPrintCase;
        LispObject pcVal;
        if (!DynamicBindings.TryGet(pcSym, out pcVal))
        {
            if (pcSym.IsBound) pcVal = pcSym.Value!;
            else return name;
        }
        string printCase = (pcVal is Symbol kw) ? kw.Name : "UPCASE";

        switch (rtCase)
        {
            case ReadtableCase.Preserve:
                return name; // No conversion

            case ReadtableCase.Invert:
            {
                // All uppercase -> all lowercase; all lowercase -> all uppercase; mixed -> as-is
                // *print-case* is ignored for :invert
                bool hasUpper = false, hasLower = false;
                foreach (char c in name)
                {
                    if (char.IsUpper(c)) hasUpper = true;
                    if (char.IsLower(c)) hasLower = true;
                }
                if (hasUpper && !hasLower)
                    return CharCase.SimpleLower(name);
                if (hasLower && !hasUpper)
                    return CharCase.SimpleUpper(name);
                return name; // mixed
            }

            case ReadtableCase.Upcase:
                // The uppercase letters of a name printed in :UPCASE stay as they are: the name itself.
                if (printCase == "UPCASE") return name;
                // Apply *print-case* to uppercase chars, leave lowercase as-is
                return ApplyPrintCaseToChars(name, printCase, char.IsUpper);

            case ReadtableCase.Downcase:
                if (printCase == "DOWNCASE") return name;
                // Apply *print-case* to lowercase chars, leave uppercase as-is
                return ApplyPrintCaseToChars(name, printCase, char.IsLower);

            default:
                return name;
        }
    }

    /// <summary>
    /// Apply *print-case* conversion to characters matching the predicate.
    /// Non-matching characters are left as-is.
    /// </summary>
    private static string ApplyPrintCaseToChars(string name, string printCase, Func<char, bool> isAffected)
    {
        switch (printCase)
        {
            case "DOWNCASE":
            case "UPCASE":
            {
                bool up = printCase == "UPCASE";
                // Symbol names are stored upcased and *print-case* defaults to
                // :upcase, so this conversion usually produces the very string it
                // was given -- and it was building a new one for every symbol
                // printed. Scan first; only a name that actually changes is rebuilt.
                int firstDiff = -1;
                for (int i = 0; i < name.Length; i++)
                {
                    char c = name[i];
                    if (!isAffected(c)) continue;
                    char t = up ? CharCase.SimpleUpper(c) : CharCase.SimpleLower(c);
                    if (t != c) { firstDiff = i; break; }
                }
                if (firstDiff < 0) return name;
                var sb = new System.Text.StringBuilder(name.Length);
                sb.Append(name, 0, firstDiff);
                for (int i = firstDiff; i < name.Length; i++)
                {
                    char c = name[i];
                    sb.Append(isAffected(c)
                              ? (up ? CharCase.SimpleUpper(c) : CharCase.SimpleLower(c))
                              : c);
                }
                return sb.ToString();
            }
            case "CAPITALIZE":
            {
                var sb = new System.Text.StringBuilder(name.Length);
                bool newWord = true;
                foreach (char c in name)
                {
                    if (!char.IsLetterOrDigit(c))
                    {
                        newWord = true;
                        sb.Append(isAffected(c) ? CharCase.SimpleLower(c) : c);
                    }
                    else if (newWord && char.IsLetter(c))
                    {
                        sb.Append(isAffected(c) ? CharCase.SimpleUpper(c) : c);
                        newWord = false;
                    }
                    else
                    {
                        sb.Append(isAffected(c) ? CharCase.SimpleLower(c) : c);
                        newWord = false;
                    }
                }
                return sb.ToString();
            }
            default:
                return name;
        }
    }

    /// <summary>
    /// True if the bare token NAME would read back, in *PACKAGE*, as the
    /// COMMON-LISP symbol of that name. NIL and T are their own object types
    /// here, so they skip the accessibility check FormatSymbol does for every
    /// other symbol: and CLHS 22.1.3.3 grants them no exemption. Printed bare
    /// in a package that does not inherit COMMON-LISP they read back as a
    /// DIFFERENT symbol of the same name, breaking print/read consistency
    /// silently: coalton prints a form and re-reads it in a package that uses
    /// only its own, so the () in (fn () ...) came back as a foreign NIL and
    /// its parser rejected the argument list.
    /// </summary>
    private static bool ReadsBackAsCl(string name)
    {
        var currentPkg = DynamicBindings.Get(Startup.Sym("*PACKAGE*")) as Package;
        if (currentPkg == null) return true;
        var (found, status) = currentPkg.FindSymbol(name);
        return status != SymbolStatus.None
               && found?.HomePackage != null
               && found.HomePackage.Name == "COMMON-LISP";
    }

    /// <summary>COMMON-LISP-qualified form of NAME, with *PRINT-CASE* applied to
    /// each part the way FormatSymbol does.</summary>
    private static string EscapedQualifiedCl(string name)
    {
        string pkg = SymbolNeedsEscaping("COMMON-LISP") ? "|COMMON-LISP|" : ApplyPrintCase("COMMON-LISP");
        return $"{pkg}:|{name}|";
    }

    private static string QualifiedCl(string name) =>
        $"{ApplyPrintCase("COMMON-LISP")}:{ApplyPrintCase(name)}";

    /// <summary>
    /// Format a symbol for printing with *PRINT-CASE* applied.
    /// escape=true: prin1-like (with package prefix and escape chars as needed)
    /// escape=false: princ-like (no escape chars)
    /// </summary>
    public static string FormatSymbol(Symbol sym, bool escape)
    {
        string name = ApplyPrintCase(sym.Name);
        // *print-readably* overrides *print-escape*: must produce readable output
        bool effectiveEscape = escape || GetPrintReadably();

        if (!effectiveEscape)
        {
            // princ: print the symbol name only. The package prefix, including
            // the keyword colon and the #: for uninterned symbols, is printed
            // only when *print-escape* / *print-readably* is true (CLHS 22.1.3.3).
            // SBCL: (princ-to-string :foo) => "FOO", not ":FOO".
            return name;
        }

        // escape=true (or *print-readably*): check if name needs escaping for round-trip readability
        string escapedName = SymbolNeedsEscapingCached(sym) ? EscapeSymbolName(sym.Name) : name;

        if (sym.HomePackage == null)
        {
            // Printing a fasl literal: an uninterned symbol becomes an index into
            // the file's symbol table rather than a name. #:NAME would read back as
            // a FRESH symbol every time, which is why the reader route used to
            // refuse any literal containing one -- and in a Coalton fasl that is
            // 97% of the emitted IL. The index reads back as the one Symbol the
            // table holds, so EQ survives both inside one literal and across
            // literals in the same file, which is what the inline route's static
            // field bought.
            if (UninternedSymbolIndexer != null)
                return $"#{UninternedSymbolIndexer(sym)}U";
            // Per CLHS 22.1.3.3.1: #: prefix only when *print-gensym* is true
            // *print-readably* overrides: always show prefix
            if (GetPrintGensym() || GetPrintReadably())
                return $"#:{escapedName}";
            return escapedName;
        }
        if (sym.HomePackage.Name == "KEYWORD")
            return $":{escapedName}";

        // Check if symbol is accessible in *package*
        var currentPkg = CurrentPackage("PRIN1");
        var (found, status) = currentPkg.FindSymbol(sym.Name);
        if (status != SymbolStatus.None && ReferenceEquals(found, sym))
            return escapedName;  // Accessible in current package; no prefix needed

        // Need package prefix. A local nickname of the home package in the
        // package being printed FROM wins over the physical name: that is the
        // name this package can read back, and the reason the nickname was
        // declared. *PRINT-READABLY* does not change this -- the text stays
        // readable, in the package it would be read in.
        string homeName = currentPkg.LocalNicknameFor(sym.HomePackage)
                          ?? sym.HomePackage.VisibleName;
        string pkgName = SymbolNeedsEscaping(homeName)
            ? EscapeSymbolName(homeName)
            : ApplyPrintCase(homeName);
        var (_, homeStatus) = sym.HomePackage.FindSymbol(sym.Name);
        if (homeStatus == SymbolStatus.External && !ForceInternalSymbolSyntax)
            return $"{pkgName}:{escapedName}";
        else
            return $"{pkgName}::{escapedName}";
    }

    /// <summary>While set, a package-qualified symbol always prints with `::`, whether
    /// or not it is external right now.
    ///
    /// Whether a symbol is external is state of the image doing the printing, but a fasl
    /// literal is read back in a different one. A file that quotes the very symbols its
    /// own toplevel EXPORT makes external -- cl+ssl's package.lisp is the shape -- got a
    /// literal printed with single colons by an image where cl+ssl happened to be loaded,
    /// and that text cannot be read at the point in the fasl where the export has not run
    /// yet. `::` reads either way, so the fasl says what it means rather than what its
    /// author's image happened to know.</summary>
    [ThreadStatic] public static bool ForceInternalSymbolSyntax;

    /// <summary>While set, an uninterned symbol prints as `#<index>U` instead of
    /// `#:NAME`, the index being what this function assigns it in the fasl's
    /// uninterned-symbol table. Set only while printing a fasl literal; the
    /// syntax is read back by ReadConstantFromString, which binds the matching
    /// table, and by nothing else.</summary>
    [ThreadStatic] public static Func<Symbol, int>? UninternedSymbolIndexer;

    /// <summary>
    /// Check if a symbol name needs escaping for round-trip readability.
    /// Per CLHS 22.1.3.3.2.
    /// </summary>
    private static Symbol? _symReadtableP;
    private static readonly object NoReadtable = new();

    /// <summary>SymbolNeedsEscaping(sym.Name), remembered on the symbol with what the answer
    /// depends on: the readtable (identity and syntax version), the effective readtable-case,
    /// *print-base*, and the name itself (immutable). Anything else the test reads is a function
    /// of those.</summary>
    private static bool SymbolNeedsEscapingCached(Symbol sym)
    {
        var rtSym = _symReadtableP ??= Startup.CL.FindSymbol("*READTABLE*").symbol;
        LispObject rtVal;
        if (!DynamicBindings.TryGet(rtSym, out rtVal))
            rtVal = rtSym?.Value ?? Nil.Instance;
        LispReadtable? rt = rtVal as LispReadtable;
        ReadtableCase rtCase = rt?.Case ?? ReadtableCase.Upcase;
        if (GetPrintReadably()) rtCase = ReadtableCase.Upcase;
        long key = ((long)(rt?.SyntaxVersion ?? 0) << 20) | ((long)GetPrintBase() << 4) | (long)(int)rtCase;
        object rtKey = (object?)rt ?? NoReadtable;
        var c = sym.EscapeCached;
        if (c != null && ReferenceEquals(c.Readtable, rtKey) && c.Key == key)
            return c.NeedsEscaping;
        bool r = SymbolNeedsEscaping(sym.Name);
        sym.EscapeCached = new Symbol.EscapeCache(rtKey, key, r);
        return r;
    }

    private static bool SymbolNeedsEscaping(string name)
    {
        if (name.Length == 0) return true; // empty name -> ||

        // Get current readtable and its case
        var rtSym = Startup.CL.FindSymbol("*READTABLE*").symbol;
        LispObject rtVal;
        if (!DynamicBindings.TryGet(rtSym, out rtVal))
            rtVal = rtSym?.Value ?? Nil.Instance;
        LispReadtable? rt = rtVal as LispReadtable;
        ReadtableCase rtCase = rt?.Case ?? ReadtableCase.Upcase;

        // When *print-readably* is T, output must be readable by the standard
        // readtable which uses :upcase.  Force :upcase rules for escaping.
        if (GetPrintReadably())
            rtCase = ReadtableCase.Upcase;

        // Check if name is all dots (would be read as dotted-pair notation)
        bool allDots = true;
        foreach (char c in name)
            if (c != '.') { allDots = false; break; }
        if (allDots) return true;

        // Check each character
        foreach (char c in name)
        {
            // Get syntax type from current readtable
            var st = rt?.GetSyntaxType(c) ?? (c >= ' ' && c <= '~' ? SyntaxType.Constituent : SyntaxType.Invalid);

            // Non-constituent chars need escaping
            if (st != SyntaxType.Constituent) return true;

            // Package marker
            if (c == ':') return true;

            // Check if readtable-case would change this character
            switch (rtCase)
            {
                case ReadtableCase.Upcase:
                    if (CharCase.SimpleUpper(c) != c) return true; // the reader would upcase it
                    break;
                case ReadtableCase.Downcase:
                    if (CharCase.SimpleLower(c) != c) return true; // the reader would downcase it
                    break;
                case ReadtableCase.Invert:
                    // Invert: all-upper -> all-lower, all-lower -> all-upper, mixed -> preserve
                    // The printer also inverts in ApplyPrintCase, so it should round-trip.
                    break;
                case ReadtableCase.Preserve:
                    break;
            }
        }

        // Check if name looks like a number (would be read as number instead of symbol)
        // Simple check: try to see if it starts with digit, +digit, -digit, or .digit
        if (CouldBeNumber(name)) return true;
        // A decimal float or "123." reads as a number whatever *read-base* is.
        if (IsDecimalNumberSyntax(name)) return true;

        return false;
    }

    /// <summary>
    /// True when NAME is a decimal float (1.5, .5, 1e5, 1.5d0) or an integer with a
    /// trailing decimal point (1.). Those read as numbers in every *read-base*.
    /// </summary>
    private static bool IsDecimalNumberSyntax(string name)
    {
        int i = 0, n = name.Length;
        if (i < n && (name[i] == '+' || name[i] == '-')) i++;
        int d1 = 0, d2 = 0;
        while (i < n && name[i] >= '0' && name[i] <= '9') { i++; d1++; }
        bool dot = false;
        if (i < n && name[i] == '.')
        {
            dot = true; i++;
            while (i < n && name[i] >= '0' && name[i] <= '9') { i++; d2++; }
        }
        bool exp = false;
        if (i < n && "esfdlESFDL".IndexOf(name[i]) >= 0)
        {
            int j = i + 1;
            if (j < n && (name[j] == '+' || name[j] == '-')) j++;
            int d3 = 0;
            while (j < n && name[j] >= '0' && name[j] <= '9') { j++; d3++; }
            if (d3 == 0) return false;
            exp = true; i = j;
        }
        if (i != n) return false;
        if (dot && d2 >= 1) return true;                // 1.5  .5  1.5e3
        if (!dot && exp && d1 >= 1) return true;        // 1e5
        if (dot && d2 == 0 && d1 >= 1) return true;     // 1.  1.e5
        return false;
    }

    /// <summary>
    /// Check if a character is a digit in the given radix (2-36).
    /// </summary>
    private static bool IsDigitInBase(char c, int radix)
    {
        char upper = CharCase.SimpleUpper(c);
        if (upper >= '0' && upper <= '9')
            return (upper - '0') < radix;
        if (upper >= 'A' && upper <= 'Z')
            return (upper - 'A' + 10) < radix;
        return false;
    }

    /// <summary>
    /// Check if a string could be read as a number (requiring symbol escaping).
    /// Per CLHS 2.3.1.1 (Potential Numbers) and 22.1.3.3.1 (Printing Symbols).
    /// Must consider the current *print-base* since letters A-Z are digits in bases > 10.
    /// </summary>
    private static bool CouldBeNumber(string name)
    {
        if (name.Length == 0) return false;

        int radix = GetPrintBase();

        // Check if name could be an integer in the current base:
        // Optional sign followed by one or more digits, or digits/digits (ratio)
        string body = name;
        if ((body[0] == '+' || body[0] == '-') && body.Length > 1)
            body = body.Substring(1);

        // Check for ratio: digits/digits
        int slashPos = body.IndexOf('/');
        if (slashPos > 0 && slashPos < body.Length - 1)
        {
            string num = body.Substring(0, slashPos);
            string den = body.Substring(slashPos + 1);
            bool numOk = num.Length > 0;
            bool denOk = den.Length > 0;
            foreach (char c in num) if (!IsDigitInBase(c, radix)) { numOk = false; break; }
            foreach (char c in den) if (!IsDigitInBase(c, radix)) { denOk = false; break; }
            if (numOk && denOk) return true;
        }

        // Check for plain integer in current base: all chars are valid digits
        if (body.Length > 0)
        {
            bool allDigits = true;
            foreach (char c in body)
            {
                if (!IsDigitInBase(c, radix)) { allDigits = false; break; }
            }
            if (allDigits) return true;
        }

        // A potential number never ends with a sign (CLHS 2.3.1.1), so 1+ and
        // 1- read back as symbols and need no escape. The checks below only
        // look at how the name starts.
        char last = name[name.Length - 1];
        if (last == '+' || last == '-') return false;

        // Potential number (CLHS 2.3.1.1): the token consists only of digits, signs,
        // ratio markers, decimal points, extension characters (^ _) and number
        // markers (letters that are not digits in the current base), contains at
        // least one digit, starts with a digit, sign, decimal point or extension
        // character, and does not end with a sign (checked above). No letter that is
        // adjacent to another letter is a number marker, so 1AB or 3D-VECTORS is
        // not a potential number and reads back as a symbol unescaped, while 1A,
        // 1E5X and 1.2.3 are. A character outside these (1!3) makes it a plain
        // symbol too. SBCL prints the same way.
        bool hasDigit = false;
        bool prevMarker = false;
        foreach (char c in name)
        {
            if (IsDigitInBase(c, radix)) { hasDigit = true; prevMarker = false; continue; }
            if (c == '+' || c == '-' || c == '/' || c == '.' || c == '^' || c == '_')
            { prevMarker = false; continue; }
            if (char.IsLetter(c))
            {
                if (prevMarker) return false;
                prevMarker = true;
                continue;
            }
            return false;
        }
        if (!hasDigit) return false;
        char first = name[0];
        return IsDigitInBase(first, radix) || first == '+' || first == '-' || first == '.'
            || first == '^' || first == '_';
    }

    /// <summary>
    /// Escape a symbol name using |...| notation.
    /// Chars | and \ inside are escaped with \.
    /// </summary>
    private static string EscapeSymbolName(string name)
    {
        var sb = new System.Text.StringBuilder("|");
        foreach (char c in name)
        {
            if (c == '|' || c == '\\') sb.Append('\\');
            sb.Append(c);
        }
        sb.Append('|');
        return sb.ToString();
    }

    /// <summary>A key for a type specifier in which every symbol is named by its
    /// package, so same-named symbols of two package units stay apart.</summary>
    internal static string TypeSpecKey(LispObject spec)
    {
        if (spec is Symbol s) return TypeExpanderKey(s);
        if (spec is not Cons) return FormatObjectNoDispatch(spec);
        var sb = new System.Text.StringBuilder("(");
        LispObject rest = spec;
        for (; rest is Cons c; rest = c.Cdr)
        {
            if (!ReferenceEquals(rest, spec)) sb.Append(' ');
            sb.Append(TypeSpecKey(c.Car));
        }
        if (rest is not Nil) sb.Append(" . ").Append(TypeSpecKey(rest));
        return sb.Append(')').ToString();
    }

    /// <summary>
    /// Format any LispObject for printing with *PRINT-CASE* applied to symbol names.
    /// escape=true: prin1-like; escape=false: princ-like
    /// </summary>
    /// <summary>Format object with dispatch disabled (for consistent key generation).</summary>
    public static string FormatObjectNoDispatch(LispObject obj)
    {
        bool saved = _inPprintDispatch;
        _inPprintDispatch = true;
        try { return FormatObject(obj, true); }
        finally { _inPprintDispatch = saved; }
    }

    /// <summary>The objects whose printing is in progress in a collecting pass (CollectPrintedParts,
    /// FormatTop's instance pass): meeting one again is a cycle.</summary>
    [System.ThreadStatic] private static HashSet<object>? _collectActive;

    /// <summary>Above zero while a collecting pass prints an object only to get its text, its parts
    /// having been recorded already.</summary>
    [System.ThreadStatic] private static int _collectReplay;

    public static string FormatObject(LispObject obj, bool escape)
    {
        // A collecting pass only needs to see each part once. An object met again while its own
        // printing is still going is a cycle: record it as shared (the next pass labels it) and
        // do not follow it, or a structure whose slot leads back to itself printed forever.
        if (_circleCollect != null && _circleTable == null && !InObjectBody(obj)
            && (obj is Cons || obj is LispInstance || (obj is LispVector cv && !cv.IsCharVector) || LispStruct.TryAs(obj, out _)))
        {
            var active = _collectActive ??= new HashSet<object>(ReferenceEqualityComparer.Instance);
            if (!active.Add(obj)) { ScanCircle(obj, _circleCollect); return ""; }
            try { return FormatObjectInner(obj, escape); }
            finally { active.Remove(obj); }
        }
        return FormatObjectInner(obj, escape);
    }

    private static string FormatObjectInner(LispObject obj, bool escape)
    {
#if DEBUG
        AssertNotTableTNil(obj);
#endif
        // A PRINT-OBJECT method of the program on a built-in class or on an EQL value
        // takes the object over; until there is one this is a single static read.
        if (PrintObjectMayOverrideAtom(obj) && TryPrintObjectOverride(obj, escape) is { } overridden)
            return overridden;
        // The default PRINT-OBJECT method prints a body whose label is already out.
        if (_circleTable != null && (obj is Cons || obj is LispVector || obj is LispString || obj is LispPathname || LispStruct.TryAs(obj, out _))
            && !InObjectBody(obj))
        {
            if (_circleTable.TryGetValue(obj, out int circState))
            {
                if (circState < 0) return $"#{-circState}#"; // back-reference
                if (circState == 0) // first occurrence; assign label
                {
                    bool isAtomicPrint = obj is LispString || obj is LispPathname
                                         || (obj is LispVector av && (av.IsCharVector || av.IsBitVector))
                                         || HasUserPrintMethod(obj);
                    var lvl = GetPrintLevel();
                    if (!isAtomicPrint && lvl.HasValue && PrintLevelDepth >= lvl.Value)
                    {
                        int truncatedLabel = ++_circleLabelCounter;
                        _circleTable[obj] = -truncatedLabel;
                        return $"#{truncatedLabel}=#";
                    }
                    int label = ++_circleLabelCounter;
                    _circleTable[obj] = -label;
                    _pprintDispatchedDirect = false;
                    s_dispatchLabelPrefix = $"#{label}=";
                    s_dispatchLabelObj = obj;
                    string? dispatchResult0;
                    try { dispatchResult0 = TryPprintDispatch(obj, escape, $"#{label}=".Length); }
                    finally { s_dispatchLabelPrefix = null; s_dispatchLabelObj = null; }
                    if (_pprintDispatchedDirect) return string.Empty;
                    string content;
                    if (dispatchResult0 != null)
                        content = dispatchResult0;
                    else if (obj is Cons c0)
                        content = FormatCons(c0, escape);
                    else if (obj is LispString || obj is LispPathname || (obj is LispVector sv && sv.IsCharVector))
                    {
                        // A string or pathname is atomic: print it as it is, with the label
                        // already out (the object is in the set of bodies being printed).
                        var bodies = _printObjectBodies ??= new HashSet<object>(ReferenceEqualityComparer.Instance);
                        bodies.Add(obj);
                        try { content = FormatObject(obj, escape); }
                        finally { bodies.Remove(obj); }
                    }
                    else
                        content = FormatCompound(obj, escape);
                    return $"#{label}={content}";
                }
            }
        }

        // Check pprint dispatch table when *print-pretty* is true
        var dispatchResult = TryPprintDispatch(obj, escape, 0);
        if (dispatchResult != null) return dispatchResult;

        // For conditions when escape is false (princ/~a), print the condition report.
        if (!escape && obj is LispCondition condReport)
        {
            // A user define-condition with :report generates a print-object method on the
            // condition class; under *print-escape*=NIL it produces the report. The
            // condition is a LispInstanceCondition wrapping the CLOS instance, so it never
            // reaches the LispInstance print-object dispatch below: route it here, else the
            // native FormatControl/Message fallback prints "#<TYPE>".
            if (condReport is LispInstanceCondition lic)
            {
                var poSym = PrintObjectSymbol;
                if (poSym?.Function is GenericFunction gf
                    && HasSpecializedPrintObjectMethodForInstance(gf, lic.Instance, orAuxiliary: true)
                    && EnterPrintObject(lic.Instance))
                {
                    // The generated print-object method branches on the dynamic *PRINT-ESCAPE*
                    // (call-next-method when set, the report otherwise). We're on the
                    // escape=false path; InvokePrintObjectBound binds it to NIL.
                    // No catch: a real error inside the user's print-object (e.g. a TYPE-ERROR
                    // in a parser-library report) must propagate, not be swallowed into
                    // "#<TYPE>": that hid the true cause during debugging.
                    try { return InvokePrintObjectBound(gf, lic.Instance, false); }
                    finally { ExitPrintObject(lic.Instance); }
                }
            }
            return GetConditionReport(condReport);
        }

        switch (obj)
        {
            case LispString s:
            {
                bool effectiveEscape = escape || GetPrintReadably();
                return PprintPrefixLiteralNewlines(effectiveEscape ? s.ToString() : s.Value);
            }
            case LispVector vec when vec.IsCharVector && vec.Rank == 1:
            {
                // Character vectors are strings
                var str = vec.ToCharString();
                bool effectiveEscape = escape || GetPrintReadably();
                return PprintPrefixLiteralNewlines(
                    effectiveEscape ? $"\"{str.Replace("\\", "\\\\").Replace("\"", "\\\"")}\"" : str);
            }
            case LispChar c:
                // When *print-readably* is T, characters must be printed readably
                // even when escape is false (CLHS 22.1.3.2)
                if (!escape && !GetPrintReadably()) return c.Value.ToString();
                // CLHS 22.1.3.2: When *print-escape* is true, named characters use their name.
                // Non-named graphic characters (except Space, which is named) use the char itself.
                if (!GetPrintReadably())
                {
                    char ch = c.Value;
                    // Space: use literal "#\ " form (ANSI test PRINT.CHAR.4 expects this)
                    if (ch == ' ') return "#\\ ";
                    // Other graphic non-named characters: print as #\<char>
                    if (ch > ' ' && ch < 127) return $"#\\{ch}";
                }
                // Named characters and readably mode: use LispChar.ToString()
                return c.ToString();
            case T:
                // When escape/readably and T could be read as a number
                // (e.g. base >= 30 where T is a digit), escape it
                if ((escape || GetPrintReadably()) && (CouldBeNumber("T") || SymbolNeedsEscaping("T")))
                    return ReadsBackAsCl("T") ? "|T|" : EscapedQualifiedCl("T");
                if ((escape || GetPrintReadably()) && !ReadsBackAsCl("T"))
                    return QualifiedCl("T");
                return ApplyPrintCase("T");
            case Nil:
                // When escape/readably and NIL could be read as a number
                // (e.g. base >= 24 where N,I,L are all digits), escape it as any symbol
                // is (CLHS 22.1.3.3; SBCL prints |NIL|)
                if ((escape || GetPrintReadably()) && (CouldBeNumber("NIL") || SymbolNeedsEscaping("NIL")))
                    return ReadsBackAsCl("NIL") ? "|NIL|" : EscapedQualifiedCl("NIL");
                if ((escape || GetPrintReadably()) && !ReadsBackAsCl("NIL"))
                    return QualifiedCl("NIL");
                return ApplyPrintCase("NIL");
            case Symbol sym:
                // *print-circle* check for uninterned symbols
                if (_circleTable != null && sym.HomePackage == null
                    && _circleTable.TryGetValue(sym, out int symState))
                {
                    if (symState < 0) return $"#{-symState}#"; // back-reference
                    if (symState == 0) // shared, first print; assign label
                    {
                        int label = ++_circleLabelCounter;
                        _circleTable[sym] = -label;
                        return $"#{label}={FormatSymbol(sym, escape)}";
                    }
                }
                return FormatSymbol(sym, escape);
            case Cons cons:
            {
                // *print-circle* check
                if (_circleTable != null && _circleTable.TryGetValue(cons, out int cState))
                {
                    if (cState < 0) return $"#{-cState}#"; // back-reference
                    if (cState == 0) // shared, first print; assign label
                    {
                        int label = ++_circleLabelCounter;
                        _circleTable[cons] = -label;
                        var lvl = GetPrintLevel();
                        if (lvl.HasValue && PrintLevelDepth >= lvl.Value) return $"#{label}=#";
                        return $"#{label}={FormatCons(cons, escape)}";
                    }
                }
                var level = GetPrintLevel();
                if (level.HasValue && PrintLevelDepth >= level.Value) return "#";
                return FormatCons(cons, escape);
            }
            case Fixnum fix:
                return FormatInteger(fix.Value, escape);
            case Bignum big:
                return FormatBigInteger(big.Value, escape);
            case Ratio rat:
                return FormatRatio(rat, escape);
            case LispComplex cx:
                return "#C(" + FormatObject(cx.Real, escape) + " " + FormatObject(cx.Imaginary, escape) + ")";
            case SingleFloat sf:
                return FormatSingleFloat(sf.Value);
            case DoubleFloat df:
                return FormatDoubleFloat(df.Value);
            case LispDecimal dec:
                // <digits>m0: round-trippable, scale preserved, whatever *PRINT-BASE* is.
                return LispDecimal.FormatLiteral(dec.Value);
            case LispPathname pn:
            {
                var ns = pn.ToNamestring();
                bool effectiveEscape = escape || GetPrintReadably();
                // When *print-readably* is true, check if the pathname can roundtrip
                if (GetPrintReadably())
                {
                    var roundtripped = LispPathname.FromString(ns);
                    if (!IsTruthy(Equal(pn, roundtripped)))
                    {
                        var err = new LispError($"Cannot print pathname readably: {pn}");
                        err.ConditionTypeName = "PRINT-NOT-READABLE";
                        err.PrintNotReadableObjectRef = pn;
                        throw new LispErrorException(err);
                    }
                }
                if (effectiveEscape)
                {
                    // CLHS 22.1.3.11: #P followed by escaped namestring
                    var escapedNs = ns.Replace("\\", "\\\\").Replace("\"", "\\\"");
                    return $"#P\"{escapedNs}\"";
                }
                return ns;
            }
            case LispRestart restart:
                return escape ? restart.ToString() : restart.Report();
            case LispRandomState rs:
                return RandomStateForm(rs);
            case LispSimdPack simd:
                return SimdInfo.Print(simd);
            case LispWeakPointer:
                return "#<WEAK-POINTER>";
            default:
                if (obj is LispInstanceCondition licDefault)
                    return FormatConditionInstance(licDefault, escape);
                if (obj is LispVector || LispStruct.TryAs(obj, out _) || obj is LispInstance)
                {
                    // Bit-vectors and strings are atomic for *print-level* purposes (CLHS 22.1.3.6)
                    bool isAtomicPrint = obj is LispVector av && (av.IsCharVector || av.IsBitVector);
                    // *print-circle* check for vectors/structs/instances
                    if (_circleTable != null && !(obj is LispVector cv && cv.IsCharVector)
                        && !InObjectBody(obj)
                        && _circleTable.TryGetValue(obj, out int vState))
                    {
                        if (vState < 0) return $"#{-vState}#";
                        if (vState == 0)
                        {
                            int label = ++_circleLabelCounter;
                            _circleTable[obj] = -label;
                            if (!isAtomicPrint && !HasUserPrintMethod(obj))
                            {
                                var lvl = GetPrintLevel();
                                if (lvl.HasValue && PrintLevelDepth >= lvl.Value) return $"#{label}=#";
                            }
                            return $"#{label}={FormatCompound(obj, escape)}";
                        }
                    }
                    if (!isAtomicPrint && !HasUserPrintMethod(obj))
                    {
                        var level = GetPrintLevel();
                        if (level.HasValue && PrintLevelDepth >= level.Value) return "#";
                    }
                    return FormatCompound(obj, escape);
                }
                // A funcallable instance (or an instance of a user subclass of
                // STANDARD-GENERIC-FUNCTION) is a GenericFunction whose StoredClass
                // is the user's class. PRINT-OBJECT dispatches on that class like
                // on any other instance; without this every such object printed
                // as the built-in #<GENERIC-FUNCTION ...>.
                if (obj is GenericFunction ufgf && ufgf.StoredClass is { } ufCls)
                {
                    var poSym = PrintObjectSymbol;
                    if (poSym?.Function is GenericFunction poGf
                        && HasSpecializedPrintObjectMethodForClass(poGf, ufCls)
                        && EnterPrintObject(ufgf))
                    {
                        try { return InvokePrintObjectBound(poGf, ufgf, escape); }
                        finally { ExitPrintObject(ufgf); }
                    }
                }
                if (GetPrintReadably() && IsUnreadableBuiltin(obj))
                    return SignalPrintNotReadable(obj, escape);
                return obj.ToString();
        }
    }

    /// <summary>
    /// Get the condition report string for use with ~a / princ.
    /// Uses :format-control/:format-arguments if available, otherwise the Message field.
    /// </summary>
    private static LispObject? InstanceFormatControl(LispInstance inst)
    {
        inst.EnsureCurrent();
        return inst.Class.SlotIndex.TryGetValue("FORMAT-CONTROL", out int idx)
           && idx < inst.Slots.Length ? inst.Slots[idx] : null;
    }

    private static LispObject[] InstanceFormatArguments(LispInstance inst)
    {
        inst.EnsureCurrent();
        return inst.Class.SlotIndex.TryGetValue("FORMAT-ARGUMENTS", out int idx)
           && idx < inst.Slots.Length && inst.Slots[idx] is Cons args
            ? Startup.ListToArray(args) : Array.Empty<LispObject>();
    }

    private static string GetConditionReport(LispCondition cond)
    {
        // An instance MAKE-INSTANCE made and ERROR / SIGNAL wrapped afterwards
        // carries its format control in the slot only.
        if (cond.FormatControl is Nil && cond is LispInstanceCondition lic
            && InstanceFormatControl(lic.Instance) is LispObject ifc)
        {
            if (FormatControlText(ifc) is string ifcText)
            {
                try { return FormatString(ifcText, InstanceFormatArguments(lic.Instance)); }
                catch { }
            }
            else if (ifc is LispFunction ifn)
                return RenderFormatControlFunctionStrict(ifn, InstanceFormatArguments(lic.Instance));
        }
        if (cond.FormatControl is not Nil)
        {
            if (FormatControlText(cond.FormatControl) is string fcs)
            {
                if (cond.RawFormatArgs is LispObject[] rawArgs)
                    return RenderErrorCondition(fcs, rawArgs);
                if (cond.FormatArguments is Nil or Cons)
                {
                    if (TryFormatSimpleStringList(fcs, cond.FormatArguments) is string fastList) return fastList;
                }
                var fmtArgs = cond.FormatArguments is Cons fac
                    ? Startup.ListToArray(fac)
                    : Array.Empty<LispObject>();
                try { return FormatString(fcs, fmtArgs); }
                catch { }
            }
            else if (cond.FormatControl is LispFunction ffn)
            {
                var fmtArgs = cond.FormatArguments is Cons fac
                    ? Startup.ListToArray(fac)
                    : Array.Empty<LispObject>();
                return RenderFormatControlFunctionStrict(ffn, fmtArgs);
            }
        }
        // A condition of a user class with no :REPORT and no format control: the
        // default report names the condition, as SBCL's does (CLHS leaves the text
        // to the implementation).
        if (cond is LispInstanceCondition dflt && cond.Message.StartsWith("#<", StringComparison.Ordinal))
        {
            var cname = dflt.Instance.Class.Name;
            return $"Condition {ConditionClassNameText(cname)} was signalled.";
        }
        return cond.Message;
    }

    /// <summary>
    /// Get the current value of *READ-DEFAULT-FLOAT-FORMAT*.
    /// Returns "SINGLE-FLOAT" by default.
    /// </summary>
    internal static string GetReadDefaultFloatFormat()
    {
        LispObject val;
        var sym = Startup.Sym("*READ-DEFAULT-FLOAT-FORMAT*");
        if (DynamicBindings.TryGet(sym, out val) && val is Symbol s)
            return s.Name;
        if (sym.IsBound && sym.Value is Symbol s2)
            return s2.Name;
        return "SINGLE-FLOAT";
    }

    /// <summary>
    /// Format a float respecting *READ-DEFAULT-FLOAT-FORMAT* per CLHS 22.1.3.1.3.2.
    /// When the float type matches the default format, print without exponent marker.
    /// When it differs, include the appropriate marker (f for single, d for double).
    /// </summary>
    private static string FormatFloat(Number num, bool escape)
    {
        var fmt = GetReadDefaultFloatFormat();
        // short-float = single-float, long-float = double-float in this impl
        bool defaultIsSingle = (fmt == "SINGLE-FLOAT" || fmt == "SHORT-FLOAT");
        bool defaultIsDouble = (fmt == "DOUBLE-FLOAT" || fmt == "LONG-FLOAT");

        if (num is SingleFloat sf)
        {
            float v = sf.Value;
            if (float.IsPositiveInfinity(v)) return NonFiniteFloatForm(num, "SINGLE-FLOAT-POSITIVE-INFINITY");
            if (float.IsNegativeInfinity(v)) return NonFiniteFloatForm(num, "SINGLE-FLOAT-NEGATIVE-INFINITY");
            if (float.IsNaN(v)) return NonFiniteFloatForm(num, "SINGLE-FLOAT-NAN");

            if (defaultIsSingle)
            {
                // Matches default: no marker needed
                var s = NormalizePrinterFloat(FloatText.R(v), Math.Abs((double)v));
                if (s.Contains('E') || s.Contains('e'))
                    return s;
                if (!s.Contains('.'))
                    return s + ".0";
                return s;
            }
            else
            {
                // Doesn't match default: need "f" marker
                var s = NormalizePrinterFloat(FloatText.R(v), Math.Abs((double)v));
                if (s.Contains('E') || s.Contains('e'))
                    return s.Replace("E", "f").Replace("e", "f");
                if (!s.Contains('.'))
                    return s + ".0f0";
                return s + "f0";
            }
        }
        else if (num is DoubleFloat df)
        {
            double v = df.Value;
            if (double.IsPositiveInfinity(v)) return NonFiniteFloatForm(num, "DOUBLE-FLOAT-POSITIVE-INFINITY");
            if (double.IsNegativeInfinity(v)) return NonFiniteFloatForm(num, "DOUBLE-FLOAT-NEGATIVE-INFINITY");
            if (double.IsNaN(v)) return NonFiniteFloatForm(num, "DOUBLE-FLOAT-NAN");

            if (defaultIsDouble)
            {
                // Matches default: no marker needed (like single-float formatting)
                var s = NormalizePrinterFloat(FloatText.R(v), Math.Abs(v));
                if (s.Contains('E') || s.Contains('e'))
                    return s;
                if (!s.Contains('.'))
                    return s + ".0";
                return s;
            }
            else
            {
                // Doesn't match default: need "d" marker (current behavior)
                var s = NormalizePrinterFloat(FloatText.R(v), Math.Abs(v));
                if (s.Contains('E') || s.Contains('e'))
                    return s.Replace("E", "d").Replace("e", "d");
                if (!s.Contains('.'))
                    return s + ".0d0";
                return s + "d0";
            }
        }

        // Fallback (shouldn't reach here)
        return num.ToString();
    }

    private static int? GetPrintLength()
    {
        // Per CLHS 22.1.3.10: *print-readably* overrides *print-length*
        if (GetPrintReadably()) return null;
        LispObject val;
        if (DynamicBindings.TryGet(PrintSyms.Length, out val))
        {
            if (val is Nil) return null;
            if (val is Fixnum f) return ClampIndex(f.Value);
        }
        var sym = PrintSyms.Length;
        if (sym.IsBound && sym.Value is Fixnum f2) return ClampIndex(f2.Value);
        return null; // default: no limit
    }

    private static int? GetPrintLevel()
    {
        // Per CLHS 22.1.3.10: *print-readably* overrides *print-level*
        if (GetPrintReadably()) return null;
        LispObject val;
        if (DynamicBindings.TryGet(PrintSyms.Level, out val))
        {
            if (val is Nil) return null;
            if (val is Fixnum f) return ClampIndex(f.Value);
        }
        var sym = PrintSyms.Level;
        if (sym.IsBound && sym.Value is Fixnum f2) return ClampIndex(f2.Value);
        return null; // default: no limit
    }

    public static bool GetPrintEscapePublic() => GetPrintEscape();

    private static bool GetPrintEscape()
    {
        LispObject val;
        if (DynamicBindings.TryGet(PrintSyms.Escape, out val))
            return !(val is Nil);
        var sym = PrintSyms.Escape;
        if (sym.IsBound && sym.Value != null) return !(sym.Value is Nil);
        return true; // default: escape on
    }

    /// <summary>How an infinity or NaN prints. There is no standard token for these,
    /// so the readable form names a constant and evaluates it with #.; which only
    /// works if the name exists (it does now, in DOTCL) and *READ-EVAL* is true.
    /// With read-eval off the value cannot be printed readably at all: emit the
    /// unreadable #&lt;...&gt; form, or signal PRINT-NOT-READABLE if the caller asked for
    /// readable output. This is the behaviour SBCL has.</summary>
    /// <summary>SBCL's form: #S(RANDOM-STATE :STATE #.(MAKE-ARRAY 627 ...)), which
    /// the #S reader turns back into a random state.</summary>
    private static string RandomStateForm(LispRandomState rs)
    {
        if (GetPrintReadably() && !GetReadEval())
        {
            var err = new LispError("cannot print a RANDOM-STATE readably with *READ-EVAL* NIL");
            err.ConditionTypeName = "PRINT-NOT-READABLE";
            err.PrintNotReadableObjectRef = rs;
            throw new LispErrorException(err);
        }
        LispObject contents = Nil.Instance;
        var words = rs.StateWords();
        for (int i = words.Length - 1; i >= 0; i--)
            contents = new Cons(Fixnum.Make(words[i]), contents);
        var quote = Startup.Sym("QUOTE");
        var make = Runtime.List(Startup.Sym("MAKE-ARRAY"), Fixnum.Make(words.Length),
            Startup.Keyword("ELEMENT-TYPE"),
            Runtime.List(quote, Runtime.List(Startup.Sym("UNSIGNED-BYTE"), Fixnum.Make(32))),
            Startup.Keyword("INITIAL-CONTENTS"),
            Runtime.List(quote, contents));
        return "#S(" + FormatObject(Startup.Sym("RANDOM-STATE"), true) + " "
            + FormatObject(Startup.Keyword("STATE"), true) + " #."
            + FormatObject(make, true) + ")";
    }

    private static string NonFiniteFloatForm(LispObject value, string constantName)
    {
        if (GetReadEval()) return $"#.DOTCL:{constantName}";

        if (GetPrintReadably())
        {
            var err = new LispError(
                $"cannot print {constantName} readably with *READ-EVAL* NIL");
            err.ConditionTypeName = "PRINT-NOT-READABLE";
            err.PrintNotReadableObjectRef = value;
            throw new LispErrorException(err);
        }
        return $"#<DOTCL:{constantName}>";
    }

    /// <summary>The same choice without the signal, for LispObject.ToString; which
    /// diagnostics call and which therefore must not throw.</summary>
    internal static string NonFiniteFloatFormSafe(string constantName)
        => GetReadEval() ? $"#.DOTCL:{constantName}" : $"#<DOTCL:{constantName}>";

    private static bool GetReadEval()
    {
        if (DynamicBindings.TryGet(Startup.Sym("*READ-EVAL*"), out var re))
            return re is not Nil;
        var reSym = Startup.Sym("*READ-EVAL*");
        if (reSym.IsBound && reSym.Value != null) return reSym.Value is not Nil;
        return true;
    }

    private static bool GetPrintReadably()
    {
        LispObject val;
        if (DynamicBindings.TryGet(SymPrintReadably, out val))
            return !(val is Nil);
        var sym = SymPrintReadably;
        if (sym.IsBound && sym.Value != null) return !(sym.Value is Nil);
        return false; // default: not readably
    }

    private static bool IsUnreadableBuiltin(LispObject obj)
        => obj is LispHashTable or Package or LispFunction or LispStream
           or LispReadtable or LispClass or LispCondition;

    private static LispError PrintNotReadableError(LispObject obj, string message)
    {
        var err = new LispError(message);
        err.ConditionTypeName = "PRINT-NOT-READABLE";
        err.PrintNotReadableObjectRef = obj;
        return err;
    }

    /// <summary>Signal PRINT-NOT-READABLE; a USE-VALUE replacement prints in OBJ's place.</summary>
    private static string SignalPrintNotReadable(LispObject obj, bool escape)
    {
        var err = PrintNotReadableError(obj, $"The object {obj} cannot be printed readably.");
        var useValue = new LispRestart("USE-VALUE", _ => Nil.Instance);
        var printUnreadably = new LispRestart("PRINT-UNREADABLY", _ => Nil.Instance);
        RestartClusterStack.PushCluster(new[] { useValue, printUnreadably });
        try
        {
            throw new LispErrorException(err);
        }
        catch (RestartInvocationException rie) when (ReferenceEquals(rie.Tag, useValue.Tag))
        {
            return FormatTop(rie.Arguments.Length > 0 ? rie.Arguments[0] : Nil.Instance, escape);
        }
        catch (RestartInvocationException rie) when (ReferenceEquals(rie.Tag, printUnreadably.Tag))
        {
            return obj.ToString() ?? "#<>";
        }
        finally
        {
            RestartClusterStack.PopCluster();
        }
    }

    private static bool GetPrintGensym()
    {
        LispObject val;
        if (DynamicBindings.TryGet(PrintSyms.Gensym, out val))
            return !(val is Nil);
        var sym = PrintSyms.Gensym;
        if (sym.IsBound && sym.Value != null) return !(sym.Value is Nil);
        return true; // default: print gensym prefix
    }

    private static int GetPrintBase()
    {
        LispObject val;
        if (DynamicBindings.TryGet(SymPrintBase, out val) && val is Fixnum f)
            return ClampIndex(f.Value);
        var sym = SymPrintBase;
        if (sym.Value is Fixnum f2) return ClampIndex(f2.Value);
        return 10;
    }

    private static bool GetPrintRadix()
    {
        LispObject val;
        if (DynamicBindings.TryGet(SymPrintRadix, out val))
            return !(val is Nil);
        var sym = PrintSyms.Radix;
        if (sym.Value != null) return !(sym.Value is Nil);
        return false;
    }

    private static string AddRadixPrefix(string digits, int radix)
    {
        switch (radix)
        {
            case 2: return "#b" + digits;
            case 8: return "#o" + digits;
            case 10: return digits + ".";
            case 16: return "#x" + digits;
            default: return $"#{radix}r" + digits;
        }
    }

    private static string FormatInteger(long value, bool escape)
    {
        int radix = GetPrintBase();
        string digits = (radix == 10) ? value.ToString() : ToRadixString(value, radix);
        if (GetPrintRadix())
            digits = AddRadixPrefix(digits, radix);
        return digits;
    }

    private static string FormatBigInteger(System.Numerics.BigInteger value, bool escape)
    {
        int radix = GetPrintBase();
        string digits = BigIntToRadixString(value, radix);
        if (GetPrintRadix())
            digits = AddRadixPrefix(digits, radix);
        return digits;
    }

    private static string FormatRatio(Ratio rat, bool escape)
    {
        int radix = GetPrintBase();
        string num = BigIntToRadixString(rat.Numerator, radix);
        string den = BigIntToRadixString(rat.Denominator, radix);
        string result = num + "/" + den;
        // CLHS: ratios use a leading #10r in base ten; the trailing dot is for integers.
        if (GetPrintRadix())
            result = (radix == 10) ? "#10r" + result : AddRadixPrefix(result, radix);
        return result;
    }

    /// <summary>
    /// Convert a float string from .NET "R" format to CL convention:
    /// - Strip "+" from exponent (CL uses E20 not E+20)
    /// - If the value is outside (10^-3, 10^7), force scientific notation
    ///   (CLHS 22.1.3.1.3: fixed notation only for magnitudes in (10^-3, 10^7))
    /// </summary>
    private static string NormalizePrinterFloat(string s, double absVal)
    {
        // Strip the positive exponent sign (E+7 -> e7) and settle on a lower-case
        // marker. Lower case is what the other markers here already use -- 1.0d10,
        // 1.0f-5 -- and what every other implementation prints; an upper-case E
        // for single floats was the odd one out.
        if (s.Contains("E+") || s.Contains("e+"))
            s = s.Replace("E+", "e").Replace("e+", "e");
        if (s.Contains("E"))
            s = s.Replace("E", "e");

        // If already in scientific notation, normalize it (add decimal point, strip exp leading zeros)
        bool hasExponent = s.IndexOf('e') >= 0;
        if (hasExponent)
        {
            int eIdx = s.IndexOf('e');
            string sigPart = s.Substring(0, eIdx);
            string expStr = s.Substring(eIdx + 1); // e.g. "8" or "-4" or "08"
            // Add decimal point to significand if missing
            if (!sigPart.Contains('.'))
                sigPart += ".0";
            // Strip leading zeros from exponent magnitude (keep sign)
            bool expNeg = expStr.StartsWith("-", System.StringComparison.Ordinal);
            string expMag = expNeg ? expStr.Substring(1) : expStr;
            expMag = expMag.TrimStart('0');
            if (expMag.Length == 0) expMag = "0";
            expStr = (expNeg ? "-" : "") + expMag;
            s = sigPart + "e" + expStr;
            return s; // already scientific, done
        }

        // Check if .NET gave fixed notation (no E) but we need scientific
        if (absVal != 0.0 && (absVal >= 1e7 || absVal < 1e-3))
        {
            // Force scientific notation via pure string manipulation to avoid FP rounding errors.
            bool negative = s.StartsWith("-", System.StringComparison.Ordinal);
            string mag = negative ? s.Substring(1) : s;
            // Split at decimal point
            int dotPos = mag.IndexOf('.');
            string intPart = dotPos < 0 ? mag : mag.Substring(0, dotPos);
            string fracPart = dotPos < 0 ? "" : mag.Substring(dotPos + 1);

            int exp;
            string allDigits; // significant digits, decimal-point-free
            if (intPart == "0" || intPart == "")
            {
                // Small number (e.g. "0.00012345"): exponent is negative
                int firstNZ = -1;
                for (int i = 0; i < fracPart.Length; i++)
                    if (fracPart[i] != '0') { firstNZ = i; break; }
                if (firstNZ < 0) return s; // all zeros, leave unchanged
                exp = -(firstNZ + 1);
                allDigits = fracPart.Substring(firstNZ).TrimEnd('0');
            }
            else
            {
                // Large number (e.g. "12345678.9"): exponent is positive
                exp = intPart.Length - 1;
                allDigits = (intPart + fracPart).TrimEnd('0');
            }
            if (allDigits.Length == 0) allDigits = "0";

            // Build mantissa: one leading digit, dot, rest of significant digits
            string mantissa;
            if (allDigits.Length <= 1)
                mantissa = allDigits + ".0";
            else
            {
                string rest = allDigits.Substring(1).TrimEnd('0');
                mantissa = allDigits[0] + "." + (rest.Length > 0 ? rest : "0");
            }
            s = (negative ? "-" : "") + mantissa + "e" + exp.ToString();
        }
        return s;
    }

    /// <summary>
    /// Format a single-float for prin1, respecting *read-default-float-format*.
    /// Per CLHS 22.1.3.1.3.1: if the float type matches *read-default-float-format*,
    /// use exponent marker E (or omit for non-exponent). Otherwise use 'f' marker.
    /// </summary>
    private static string FormatSingleFloat(float value)
    {
        if (float.IsPositiveInfinity(value)) return NonFiniteFloatForm(new SingleFloat(value), "SINGLE-FLOAT-POSITIVE-INFINITY");
        if (float.IsNegativeInfinity(value)) return NonFiniteFloatForm(new SingleFloat(value), "SINGLE-FLOAT-NEGATIVE-INFINITY");
        if (float.IsNaN(value)) return NonFiniteFloatForm(new SingleFloat(value), "SINGLE-FLOAT-NAN");
        var s = FloatText.R(value);
        s = NormalizePrinterFloat(s, Math.Abs((double)value));
        var defaultFormat = GetReadDefaultFloatFormat();
        bool isDefault = (defaultFormat == "SINGLE-FLOAT" || defaultFormat == "SHORT-FLOAT");
        if (s.Contains('E') || s.Contains('e'))
        {
            if (isDefault)
                return s;
            else
                return s.Replace("E", "f").Replace("e", "f");
        }
        if (!s.Contains('.'))
            s += ".0";
        if (!isDefault)
            s += "f0";
        return s;
    }

    /// <summary>
    /// Format a double-float for prin1, respecting *read-default-float-format*.
    /// Per CLHS 22.1.3.1.3.1: if the float type matches *read-default-float-format*,
    /// use exponent marker E (or omit for non-exponent). Otherwise use 'd' marker.
    /// </summary>
    private static string FormatDoubleFloat(double value)
    {
        if (double.IsPositiveInfinity(value)) return NonFiniteFloatForm(new DoubleFloat(value), "DOUBLE-FLOAT-POSITIVE-INFINITY");
        if (double.IsNegativeInfinity(value)) return NonFiniteFloatForm(new DoubleFloat(value), "DOUBLE-FLOAT-NEGATIVE-INFINITY");
        if (double.IsNaN(value)) return NonFiniteFloatForm(new DoubleFloat(value), "DOUBLE-FLOAT-NAN");
        var s = FloatText.R(value);
        s = NormalizePrinterFloat(s, Math.Abs(value));
        var defaultFormat = GetReadDefaultFloatFormat();
        bool isDefault = (defaultFormat == "DOUBLE-FLOAT" || defaultFormat == "LONG-FLOAT");
        if (s.Contains('E') || s.Contains('e'))
        {
            if (isDefault)
                return s;
            else
                return s.Replace("E", "d").Replace("e", "d");
        }
        if (!s.Contains('.'))
            s += ".0";
        if (!isDefault)
            s += "d0";
        return s;
    }

    // Per thread: it is bumped and restored around every nested print, and threads
    // printing at the same time must not see (or lose) each other's updates.
    [ThreadStatic] private static int _formatConsDepth;
    private const int MaxFormatConsDepth = 10000;
    // Depth the printer has entered only to call a program's PRINT-OBJECT method: it counts for the
    // column bookkeeping but not for *PRINT-LEVEL*, which the method's own output starts afresh from.
    [ThreadStatic] private static int _userMethodDepth;
    /// <summary>Counts the logical blocks begun on this thread (PPRINT-LOGICAL-BLOCK, FORMAT ~<..~:>, the standard pretty printer): tells text that used none from text laid out by one.</summary>
    [ThreadStatic] internal static int PprintStructureCount;
    private static int PrintLevelDepth => Math.Max(0, _formatConsDepth - _userMethodDepth);

    /// <summary>True when the printer must stop nesting: a ceiling, and the stack itself
    /// (looked at every 64 levels, which is cheap and leaves the margin Compat keeps). The old
    /// ceiling was 256, which cut an ordinary deeply nested list short with "(...)". The
    /// ceiling is still needed: a structure that contains itself (printed without
    /// *print-circle*) nests without end, and each level copies the string of the levels
    /// below it, so the work grows with the square of the depth.</summary>
    private static bool PrintDepthExceeded()
        => _formatConsDepth >= MaxFormatConsDepth
           || ((_formatConsDepth & 63) == 63 && !Compat.TryEnsureSufficientExecutionStackWithMargin());

    /// <summary>What to emit when the nesting guard trips. The guard exists to keep
    /// a deeply nested object from overflowing the printer's own stack, and eliding
    /// is a reasonable answer for ordinary printing. It is not one for readable
    /// printing: CLHS 22.1.3 gives *print-readably* priority over everything that
    /// would lose information, so a caller that asked for readable output must get
    /// an error rather than a shorter object that reads back wrong. A .fasl asks
    /// for exactly that when it stores a literal as its printed representation.</summary>
    private static string DepthGuardForm(string elided, LispObject? obj = null)
    {
        if (GetPrintReadably())
        {
            var err = new LispError(
                "cannot print an object this deeply nested readably");
            err.ConditionTypeName = "PRINT-NOT-READABLE";
            err.PrintNotReadableObjectRef = obj;
            throw new LispErrorException(err);
        }
        return elided;
    }

    // *print-circle* support: two-pass algorithm (scan then format)
    // Table states: 1=seen once, 0=seen twice+ (shared), negative=assigned label
    [ThreadStatic] private static Dictionary<object, int>? _circleTable;
    [ThreadStatic] private static object? _dispatchRootConsumed;
    [ThreadStatic] private static int _circleLabelCounter;
    // Set while a PRINT-OBJECT method runs to find out what it prints: every
    // object printed by a separate call on its stream is scanned into it.
    [ThreadStatic] private static Dictionary<object, int>? _circleCollect;
    [ThreadStatic] private static Dictionary<object, int>? _circlePrescanned;

    private static bool GetPrintCircle()
    {
        LispObject val;
        if (DynamicBindings.TryGet(PrintSyms.Circle, out val))
            return !(val is Nil);
        var sym = PrintSyms.Circle;
        if (sym.IsBound && sym.Value != null) return !(sym.Value is Nil);
        return false;
    }

    [ThreadStatic] private static bool _inPprintDispatch;
    [ThreadStatic] private static bool _pprintIntegrate;
    [ThreadStatic] private static bool _pprintDispatchedDirect;

    /// <summary>Objects whose dispatch function is currently running.
    ///
    /// A dispatch function prints the parts of its object with WRITE or PRINC, and
    /// those parts have to reach the table too -- a table with an entry for CONS
    /// and one for STRING must apply the STRING entry to the strings inside the
    /// cons. Disabling dispatch for everything printed inside a dispatch function
    /// (which is what a single in-progress flag did) made every such table print
    /// its own top level and then fall back to the ordinary printer underneath,
    /// so strings came out unescaped and nested conses lost their custom syntax.
    ///
    /// What must not happen is a function re-entering itself on the SAME object,
    /// so the guard is per object rather than global.</summary>
    [ThreadStatic] private static List<LispObject>? _pprintDispatchInProgress;

    /// <summary>The operator symbols a CONS type's car type names: (EQL op), (MEMBER op ...), and
    /// (OR ...) of those. A type with any other part names none of that part.</summary>
    private static void CollectHeadSymbols(LispObject carType, HashSet<LispObject> into)
    {
        if (carType is not Cons c || c.Car is not Symbol head) return;
        if (head.Name == "EQL" && c.Cdr is Cons { Car: Symbol eqSym, Cdr: Nil })
            into.Add(eqSym);
        else if (head.Name == "MEMBER")
        {
            for (var m = c.Cdr; m is Cons mc; m = mc.Cdr)
                if (mc.Car is Symbol msym) into.Add(msym);
        }
        else if (head.Name == "OR")
        {
            for (var m = c.Cdr; m is Cons mc; m = mc.Cdr)
                CollectHeadSymbols(mc.Car, into);
        }
    }

    /// <summary>The "#n=" of the shared object FormatObjectInner is about to dispatch, for a user
    /// dispatch function that writes into the enclosing pretty stream directly.</summary>
    [ThreadStatic] private static string? s_dispatchLabelPrefix;
    [ThreadStatic] private static LispObject? s_dispatchLabelObj;

    /// <summary>Try pprint dispatch table: a user entry, else a standard entry
    /// (lists and vectors, printed starting COLBIAS columns after where the
    /// object's text starts). Returns formatted string or null.</summary>
    private static string? TryPprintDispatch(LispObject obj, bool escape, int colBias)
    {
        if (_inPprintDispatch) return null; // dispatch switched off outright
        if (_pprintDispatchInProgress != null)
        {
            for (int i = 0; i < _pprintDispatchInProgress.Count; i++)
                if (ReferenceEquals(_pprintDispatchInProgress[i], obj))
                    return null; // this object's own function is running
        }
        // Check *print-pretty*
        LispObject prettyVal;
        bool pretty = false;
        if (DynamicBindings.TryGet(PrintSyms.Pretty, out prettyVal))
            pretty = !(prettyVal is Nil);
        else
        {
            var sym = PrintSyms.Pretty;
            if (sym.IsBound && sym.Value != null) pretty = !(sym.Value is Nil);
        }
        if (!pretty) return null;

        // Get dispatch table
        LispObject tableVal;
        LispPprintDispatchTable? table = null;
        if (DynamicBindings.TryGet(PrintSyms.PprintDispatch, out tableVal))
            table = tableVal as LispPprintDispatchTable;
        if (table == null) return null;
        if (table.Entries.Count > 0)
        {
            var user = RunUserPprintDispatch(obj, table, escape, integrate: true);
            if (user != null) return user;
        }
        // Standard entries need a known column: top level or an active block.
        if (table.Standard
            && (_formatConsDepth == 0 || _formatConsDepth == _printObjectTopDepth || _pprintActive)
            && IsStdPprintObject(obj))
        {
            bool hasObjectText = false;
            if (_pprintIntegrate && _pprintActive && _pprintBuffering
                && _pprintStream is System.IO.StringWriter buffer)
            {
                int pprintStart = Math.Max(PprintAnticipatedColumn(), 0);
                var printer = new StdPprinter(escape, table);
                printer.Obj(obj, checkCircle: false);
                // The text of an element's own PRINT-OBJECT has newlines the queued layout cannot
                // take over (it is laid out here, from where it starts): print it as finished text.
                if (printer.HasObjectText) { hasObjectText = true; goto finished; }
                int layoutStart = pprintStart + colBias;
                string probe = printer.Layout(layoutStart);
                if (PprintPendingFill(out int breakCol) && breakCol < pprintStart
                    && (probe.IndexOf('\n') >= 0
                        || pprintStart + colBias + probe.Length > GetPrintRightMargin()))
                {
                    layoutStart = breakCol + colBias;
                    probe = printer.Layout(layoutStart);
                }
                if (colBias > 0 && _circleTable != null
                    && _circleTable.TryGetValue(obj, out int state) && state < 0)
                    buffer.Write($"#{-state}=");
                printer.EmitFlat(buffer);
                int lastNl = probe.LastIndexOf('\n');
                _pprintColumn = lastNl < 0 ? layoutStart + probe.Length : probe.Length - lastNl - 1;
                _pprintDispatchedDirect = true;
                return string.Empty;
            }
            finished:
            int startCol = _pprintActive ? Math.Max(PprintAnticipatedColumn(), 0)
                                         : Math.Max(PrintStartColumn(), 0);
            var text = StdPprintTop(obj, escape, startCol + colBias, table);
            // A fill newline before the object may yet break. Lay the object out
            // from the fill indent when its first line would not fit here.
            if (_pprintActive && PprintPendingFill(out int fillCol) && fillCol < startCol
                && (text.IndexOf('\n') >= 0
                    || startCol + colBias + text.Length > GetPrintRightMargin()))
            {
                text = StdPprintTop(obj, escape, fillCol + colBias, table);
                // The newline before an object with a forced newline in its text breaks.
                if (hasObjectText) PprintForcePendingFill();
            }
            return text;
        }
        return null;
    }

    /// <summary>The output of the highest-priority user entry of TABLE matching
    /// OBJ, or null when none matches. ESCAPE is the printer's escape mode,
    /// bound to *PRINT-ESCAPE* while the entry's function runs: the printer
    /// carries it as a parameter, so under PRINC or ~A the variable would
    /// otherwise still say T to a function that asks it.</summary>
    [ThreadStatic] private static bool t_matchingPprintEntry;

    /// <summary>Whether RunUserPprintDispatch would find an entry of TABLE for OBJ (the same search, without running it).</summary>
    private static bool UserPprintEntryMatches(LispObject obj, LispPprintDispatchTable table)
    {
        if (_pprintDispatchInProgress != null)
            for (int i = 0; i < _pprintDispatchInProgress.Count; i++)
                if (ReferenceEquals(_pprintDispatchInProgress[i], obj)) return false;
        if (t_matchingPprintEntry) return false;
        t_matchingPprintEntry = true;
        try
        {
            foreach (var entry in table.Entries.Values)
            {
                if (IsUnknownTypeSymbol(entry.TypeSpec is Cons ec ? ec.Car : entry.TypeSpec)) continue;
                if (MatchesTypeSpec(obj, entry.TypeSpec)) return true;
            }
        }
        finally { t_matchingPprintEntry = false; }
        return false;
    }

    private static string? RunUserPprintDispatch(LispObject obj, LispPprintDispatchTable table, bool escape,
                                                 bool integrate = false)
    {
        if (_pprintDispatchInProgress != null)
        {
            for (int i = 0; i < _pprintDispatchInProgress.Count; i++)
                if (ReferenceEquals(_pprintDispatchInProgress[i], obj))
                    return null;
        }
        // Matching an entry can fail (a type nobody has defined), and the failure
        // prints the specifier. Printed through this table again it matched again,
        // failed again, and the stack ran out, so a print made while an entry is
        // being matched does not consult the table.
        if (t_matchingPprintEntry) return null;
        // Find highest priority matching entry
        (LispObject TypeSpec, LispObject Function, double Priority)? best = null;
        t_matchingPprintEntry = true;
        try
        {
            foreach (var entry in table.Entries.Values)
            {
                // An entry for a type that is not defined (yet) matches nothing,
                // as in SBCL, instead of making every print fail.
                if (IsUnknownTypeSymbol(entry.TypeSpec is Cons ec ? ec.Car : entry.TypeSpec)) continue;
                if (MatchesTypeSpec(obj, entry.TypeSpec))
                {
                    if (best == null || entry.Priority > best.Value.Priority)
                        best = entry;
                }
            }
        }
        finally { t_matchingPprintEntry = false; }
        if (best == null) return null;

        // Call the dispatch function with a string-output-stream and the object
        (_pprintDispatchInProgress ??= new List<LispObject>()).Add(obj);
        _dispatchRootConsumed = null;
        try
        {
            // The dispatch function may be a function designator: a function object
            // OR a symbol naming one (set-pprint-dispatch accepts either). Coerce a
            // symbol to its function so a symbol-named handler still runs (ANSI
            // PPRINT-DISPATCH.9).
            var fn = best.Value.Function as LispFunction
                     ?? (best.Value.Function is Symbol fsym ? fsym.Function as LispFunction : null);
            var peSym = PrintSyms.Escape;
            var escapeVal = escape ? (LispObject)T.Instance : Nil.Instance;

            // The user function is part of the enclosing pretty stream: its own
            // logical blocks must see the text after them on the same line.
            bool share = integrate && _pprintIntegrate && _pprintActive && _pprintBuffering
                         && _pprintStream is System.IO.StringWriter
                         && StagedBuffersAreEmpty();
            // The label of a shared object goes out before its text: a function that writes
            // into the pretty stream straight away has no later point to carry it.
            var labelPrefix = ReferenceEquals(s_dispatchLabelObj, obj) ? s_dispatchLabelPrefix : null;
            s_dispatchLabelPrefix = null;
            s_dispatchLabelObj = null;
            if (share)
            {
                if (labelPrefix != null)
                {
                    ((System.IO.StringWriter)_pprintStream!).Write(labelPrefix);
                    _pprintDispatchedDirect = true;
                }
                DynamicBindings.Push(peSym, escapeVal);
                try { if (fn != null) CallForPrimary(fn, new LispOutputStream(_pprintStream!), obj); }
                finally { DynamicBindings.Pop(peSym); }
                return string.Empty;
            }

            var sw = new System.IO.StringWriter();
            var stream = new LispOutputStream(sw);
            bool wrap = integrate && !_pprintActive;
            if (wrap)
            {
                int startCol = Math.Max(PrintStartColumn(), 0);
                PprintStartBlock(sw, 0, null, startCol);
            }
            // The block must be closed when the dispatch function exits non-locally
            // too, or the printer stays "inside a logical block" and swallows the
            // text of every later FORMAT.
            try
            {
                if (fn != null)
                {
                    DynamicBindings.Push(peSym, escapeVal);
                    if (!wrap) PprintPushStaged(sw.GetStringBuilder());
                    try { CallForPrimary(fn, stream, obj); }
                    finally
                    {
                        if (!wrap) PprintPopStaged(sw.GetStringBuilder());
                        DynamicBindings.Pop(peSym);
                    }
                }
            }
            finally
            {
                if (wrap) PprintEndBlock();
            }
            return sw.ToString();
        }
        finally { _pprintDispatchInProgress!.RemoveAt(_pprintDispatchInProgress.Count - 1); }
    }

    /// <summary>True when every FORMAT/PRINT-OBJECT staging buffer already reached
    /// the pretty stream, so writing there now keeps source order.</summary>
    private static bool StagedBuffersAreEmpty()
    {
        var st = _pprintStaged;
        if (st == null) return true;
        for (int k = 0; k < st.Count; k++)
            if (st[k].sb.Length != 0) return false;
        return true;
    }

    /// <summary>Check if obj matches a type specifier (basic support for EQL and symbol types).</summary>
    private static bool MatchesTypeSpec(LispObject obj, LispObject typeSpec)
    {
        // (EQL value) type specifier
        if (typeSpec is Cons c && c.Car is Symbol sym && sym.Name == "EQL" && c.Cdr is Cons c2)
        {
            return IsTrueEql(obj, c2.Car);
        }
        // The type specifier T matches every object; it is not a Symbol here.
        if (typeSpec is T) return true;
        // Symbol type specifier - use typep
        if (typeSpec is Symbol typeSym)
        {
            return DispatchTypep(obj, typeSym);
        }
        // Any other (compound) type specifier: (MEMBER ...), (AND ...), (OR ...),
        // (SATISFIES ...), (NOT ...), etc. Delegate to TYPEP so set-pprint-dispatch
        // can key on the full set of type specifiers (ANSI PPRINT-DISPATCH.7-9: a
        // (MEMBER x y) entry must match both x and y).
        if (typeSpec is Cons)
        {
            return DispatchTypep(obj, typeSpec);
        }
        return false;
    }

    /// <summary>TYPEP for a dispatch entry; an entry whose type specifier is not a valid type
    /// (unknown, malformed) matches nothing instead of failing the print.</summary>
    private static bool DispatchTypep(LispObject obj, LispObject typeSpec)
    {
        LispErrorException.QuietDepth++;
        try { return IsTruthy(Typep(obj, typeSpec)); }
        catch (LispErrorException) { return false; }
        finally { LispErrorException.QuietDepth--; }
    }

    /// <summary>
    /// Pass 1: Walk the object graph and mark shared objects.
    /// After this, table entries with value 0 are shared (seen 2+ times).
    /// </summary>
    private static void ScanCircle(LispObject obj, Dictionary<object, int> table, int depth = 0, int position = 0)
    {
        int? level = GetPrintLevel();
        bool truncated = level.HasValue && depth >= level.Value;
        if (obj is Cons cons)
        {
            if (table.TryGetValue(cons, out int state))
            {
                if (state == 1) table[cons] = 0; // mark as shared
                return; // don't recurse again
            }
            table[cons] = 1;
            if (truncated) return;
            ScanCircle(cons.Car, table, depth + 1);
            // Elements past *print-length* are not printed, so what they share does not count.
            if (GetPrintLength() is int lengthLimit && position + 1 >= lengthLimit)
            {
                // An atom tail is still printed (". tail"), a cons tail is "..."
                if (cons.Cdr is not Cons and not Nil) ScanCircle(cons.Cdr, table, depth + 1);
                return;
            }
            // A vector that is the tail of a dotted list is printed one level down, like an
            // element; the rest of the list spine is at this level.
            ScanCircle(cons.Cdr, table, cons.Cdr is LispVector { IsCharVector: false } ? depth + 1 : depth, position + 1);
        }
        else if (obj is Symbol sym && sym.HomePackage == null)
        {
            // Track uninterned symbols for *print-circle*
            if (table.TryGetValue(sym, out int state))
            {
                if (state == 1) table[sym] = 0;
                return;
            }
            table[sym] = 1;
        }
        else if (obj is LispString || obj is LispPathname || (obj is LispVector cvec && cvec.IsCharVector))
        {
            // Atomic, but shared ones are labelled too (CLHS 22.1.3: *PRINT-CIRCLE*
            // does not limit which objects).
            if (table.TryGetValue(obj, out int astate))
            {
                if (astate == 1) table[obj] = 0;
                return;
            }
            table[obj] = 1;
        }
        else if (obj is LispVector vec && !vec.IsCharVector)
        {
            if (table.TryGetValue(vec, out int state))
            {
                if (state == 1) table[vec] = 0;
                return;
            }
            table[vec] = 1;
            if (truncated) return;
            int total = vec.Capacity;
            if (GetPrintLength() is int vecLimit && vecLimit < total) total = vecLimit;
            for (int i = 0; i < total; i++)
                ScanCircle(vec.ElementAt(i), table, depth + 1);
        }
        else if (LispStruct.TryAs(obj, out var st))
        {
            // Structure slots are part of the graph. Leaving them out meant a cycle
            // closing through a slot was never detected, and FormatStruct printed the
            // object again at every turn: unbounded output at full CPU rather than
            // #1=#S(...  #1#). The format side already looks structures up here; only
            // this pass was missing them.
            if (table.TryGetValue(st, out int state))
            {
                if (state == 1) table[st] = 0;
                return;
            }
            table[st] = 1;
            if (truncated) return;
            // A structure with a PRINT-OBJECT method of the program's own prints what the method
            // prints, not its slots: record those parts, as FormatTop does for a top-level instance.
            if (UserPrintObjectApplies(st)) { CollectPrintedParts(st, table); return; }
            // Slots past *print-length* are not printed ("..."), so what they share does not count.
            // (A structure with a PRINT-OBJECT method of its own was handled above: what its method
            // prints is not cut by *PRINT-LENGTH*.)
            int slotLimit = GetPrintLength() is int sl ? sl : int.MaxValue;
            int slotIndex = 0;
            foreach (var slot in st.SlotsSnapshot())
            {
                if (slotIndex++ >= slotLimit) break;
                ScanCircle(slot, table, depth + 1);
            }
        }
        else if (obj is LispInstance inst)
        {
            if (table.TryGetValue(inst, out int state))
            {
                if (state == 1) table[inst] = 0;
                return;
            }
            table[inst] = 1;
            if (truncated) return;
            // While collecting what a PRINT-OBJECT method prints, the instance
            // reports its own parts as it prints them.
            if (_circleCollect != null) return;
            // What an instance prints is decided by its PRINT-OBJECT method, not by its slots: run
            // the method and record the parts it prints. An instance printed by the default method
            // shows no slot.
            if (UserPrintObjectApplies(inst)) CollectPrintedParts(inst, table);
        }
    }

    /// <summary>True when a PRINT-OBJECT method of the program's own applies to the instance or
    /// structure OBJ.</summary>
    private static bool UserPrintObjectApplies(LispObject obj)
    {
        if (PrintObjectSymbol?.Function is not GenericFunction gf) return false;
        if (obj is LispInstance inst) return HasSpecializedPrintObjectMethodForInstance(gf, inst, orAuxiliary: true);
        return LispStruct.TryAs(obj, out var st) && HasSpecializedPrintObjectMethod(gf, st);
    }

    /// <summary>Print OBJ once, discarding the text, so that every part its PRINT-OBJECT method
    /// prints with a call of its own is recorded in TABLE (CLHS 22.1.3: those calls share the
    /// numbering of the outermost one).</summary>
    private static void CollectPrintedParts(LispObject obj, Dictionary<object, int> table)
    {
        var saved = _circleCollect;
        _circleCollect = table;
        try { FormatObject(obj, true); }
        finally { _circleCollect = saved; }
    }

    /// <summary>
    /// Start circle detection for a pprint-logical-block's list.
    /// Returns true if this call set up the circle table (caller must call PprintCircleEnd).
    /// Returns false if circle detection was already active.
    /// </summary>
    public static bool PprintCircleScan(LispObject list)
    {
        if (!GetPrintCircle()) return false;
        if (_circleCollect != null && _circleTable == null)
        {
            ScanCircle(list, _circleCollect);
            // The elements are printed one by one afterwards, and each print scans
            // its own object: do not count the same print twice.
            int n = 0;
            for (LispObject pcur = list; pcur is Cons pc && n < 100000; pcur = pc.Cdr, n++)
            {
                _circlePrescanned ??= new Dictionary<object, int>(ReferenceEqualityComparer.Instance);
                _circlePrescanned.TryGetValue(pc.Car, out int cnt);
                _circlePrescanned[pc.Car] = cnt + 1;
            }
            return false;
        }
        if (_circleTable != null) return false; // already scanning
        if (!(list is Cons)) return false;

        var table = new Dictionary<object, int>(ReferenceEqualityComparer.Instance);

        // Walk list structure respecting *print-length* to avoid labeling objects
        // that won't actually appear in truncated output
        int? printLength = GetPrintLength();
        int count = 0;
        LispObject cur = list;
        while (cur is Cons c)
        {
            if (printLength.HasValue && count >= printLength.Value) break;
            ScanCircle(c.Car, table); // scan each element's subtree
            // Track the cons cell itself
            if (table.TryGetValue(c, out int st))
            {
                if (st == 1) table[c] = 0; // circular list
                break;
            }
            table[c] = 1;
            cur = c.Cdr;
            count++;
        }
        // If not truncated by *print-length*, scan the final CDR (for dotted/circular tails)
        if (!(printLength.HasValue && count >= printLength.Value) && cur is not Nil)
        {
            ScanCircle(cur, table);
        }

        bool hasShared = false;
        foreach (var kv in table)
            if (kv.Value == 0) { hasShared = true; break; }

        if (!hasShared) return false;

        _circleTable = table;
        _circleLabelCounter = 0;
        return true;
    }

    /// <summary>End circle detection started by PprintCircleScan.</summary>
    public static void PprintCircleEnd()
    {
        _circleTable = null;
    }

    /// <summary>
    /// Format the content of a Cons that has already been labeled in the circle table
    /// (state < 0). Bypasses the top-level label-assignment check so we can print
    /// "#n=CONTENT" after emitting the "#n=" prefix ourselves.
    /// For non-Cons objects falls back to FormatObject.
    /// </summary>
    public static string FormatCircleContent(LispObject obj, bool escape)
    {
        if (obj is Cons cons)
            return FormatCons(cons, escape);
        return FormatObject(obj, escape);
    }

    /// <summary>Whether circle detection is currently active.</summary>
    public static bool HasCircleTable => _circleTable != null;

    /// <summary>Check if an object is marked as shared or already labeled in the circle table.</summary>
    public static bool IsCircleShared(object obj)
    {
        return _circleTable != null && _circleTable.TryGetValue(obj, out int st) && (st == 0 || st < 0);
    }

    /// <summary>Check a block's root without assigning a first-occurrence label.</summary>
    public static string? PprintCircleCheckRoot(LispObject list)
    {
        if (_circleTable == null || list is not Cons cons) return null;
        if (!_circleTable.TryGetValue(cons, out int state)) return null;
        // The block a user dispatch function opens on the object being dispatched is that
        // object's own body: the printer has already written its label, so this is not a
        // back-reference. Its tail, where the cycle closes, is.
        if (state < 0 && _pprintDispatchInProgress is { Count: > 0 } inProgress
            && ReferenceEquals(inProgress[inProgress.Count - 1], cons)
            && !ReferenceEquals(_dispatchRootConsumed, cons))
        {
            _dispatchRootConsumed = cons;
            return null;
        }
        if (state < 0) return $"#{-state}#";
        // A one-cell cycle (a list whose cdr is itself) has no remainder to label: the root takes the
        // label, as for any other shared list.
        if (state != 0 || !CdrChainCircular(cons) || ReferenceEquals(cons.Cdr, cons)) return PprintCircleCheckList(list);
        // A circular block prints its root without a label; the remainder is
        // where the cycle is first seen again, so pprint-pop labels it there.
        _circleTable[cons] = 1;
        // With a *print-length* the remainder is labeled only when the output gets as far as the
        // back-reference: the cycle's cells plus one are printed before the length cuts it off.
        if (cons.Cdr is Cons next && (GetPrintLength() is not int pl || pl > CdrChainDistinctLength(cons) + 1))
            _circleTable[next] = 0;
        return null;
    }

    /// <summary>The number of distinct conses on the cdr chain from START (a circular chain).</summary>
    private static int CdrChainDistinctLength(Cons start)
    {
        var seen = new HashSet<Cons>(ReferenceEqualityComparer.Instance);
        for (LispObject cur = start; cur is Cons c && seen.Add(c); cur = c.Cdr) { }
        return seen.Count;
    }

    private static bool CdrChainCircular(Cons start)
    {
        Cons? slow = start, fast = start;
        while (fast != null)
        {
            fast = fast.Cdr as Cons;
            if (fast == null) return false;
            fast = fast.Cdr as Cons;
            slow = slow!.Cdr as Cons;
            if (fast != null && ReferenceEquals(slow, fast)) return true;
        }
        return false;
    }

    /// <summary>
    /// Check if a list object has a circle label. Returns:
    /// - null if no circle detection or object not shared
    /// - "#n=" string if this is the first print of the object (caller should print prefix + content)
    /// - "#n#" string if this is a back-reference (caller should print this and skip content)
    /// </summary>
    public static string? PprintCircleCheckList(LispObject list)
    {
        if (_circleTable == null || !(list is Cons cons)) return null;
        if (!_circleTable.TryGetValue(cons, out int state)) return null;

        if (state == 0)
        {
            // First print of shared object: assign label
            _circleLabelCounter++;
            int label = _circleLabelCounter;
            _circleTable[cons] = -label;
            return $"#{label}=";
        }
        else if (state < 0)
        {
            // Back-reference: already printed
            return $"#{-state}#";
        }
        return null;
    }

    /// <summary>
    /// Top-level format entry point that handles *print-circle*.
    /// All public print functions should call this instead of FormatObject.
    /// </summary>
    public static string FormatTop(LispObject obj, bool escape)
    {
        // Collecting pass of an enclosing PRINT-OBJECT method (below): record
        // what this call prints, and print it without labels.
        if (_circleCollect != null && _circleTable == null)
        {
            if (GetPrintCircle() && _collectReplay == 0)
            {
                if (_circlePrescanned != null && _circlePrescanned.TryGetValue(obj, out int pre) && pre > 0)
                    _circlePrescanned[obj] = pre - 1;
                else if (!(_printObjectBodies?.Contains(obj) ?? false))
                {
                    // Something this collecting pass has already seen is printed once more: it
                    // is shared, and printing it again would only follow the cycle again.
                    bool seen = _circleCollect.ContainsKey(obj);
                    // (An instance is not recorded by the scan while a pass is collecting: it reports
                    // its parts as it prints, so it must not be printed in the quiet mode.)
                    bool ownPrinter = !seen && LispStruct.TryAs(obj, out _) && UserPrintObjectApplies(obj);
                    // The depth is the printer's own, so what the scan reaches is what pass 2 prints.
                    ScanCircle(obj, _circleCollect, _formatConsDepth);
                    if (seen) return "";
                    if (ownPrinter)
                    {
                        // The scan just ran this object's PRINT-OBJECT method and recorded its
                        // parts. Print it again only for its text: counting the parts a second
                        // time would make everything in a ring look shared.
                        _collectReplay++;
                        try { return FormatObject(obj, escape); }
                        finally { _collectReplay--; }
                    }
                }
            }
            return FormatObject(obj, escape);
        }
        // If circle detection already active (recursive call) or disabled, delegate
        if (!GetPrintCircle() || _circleTable != null)
            return FormatObject(obj, escape);

        // A standard object is printed by its PRINT-OBJECT method, which prints
        // its parts with separate calls on the stream it is handed; those calls
        // share the labels of the outermost one (CLHS 22.1.3). Run the method
        // once to collect what the calls print, then, only when something was
        // printed more than once, again with labels.
        if (obj is LispInstance)
        {
            var ctable = new Dictionary<object, int>(ReferenceEqualityComparer.Instance);
            ctable[obj] = 1;
            string first;
            _circleCollect = ctable;
            _circlePrescanned = null;
            try { first = FormatObject(obj, escape); }
            finally { _circleCollect = null; _circlePrescanned = null; }
            bool shared = false;
            foreach (var kv in ctable)
                if (kv.Value == 0) { shared = true; break; }
            if (!shared) return first;
            _circleTable = ctable;
            _circleLabelCounter = 0;
            try { return FormatObject(obj, escape); }
            finally { _circleTable = null; }
        }

        // Only compound objects need circle detection
        if (!(obj is Cons || (obj is LispVector v && !v.IsCharVector) || LispStruct.TryAs(obj, out _)))
            return FormatObject(obj, escape);

        // Pass 1: scan for shared objects
        var table = new Dictionary<object, int>(ReferenceEqualityComparer.Instance);
        ScanCircle(obj, table);

        // Check if any shared objects found (state == 0)
        bool hasShared = false;
        foreach (var kv in table)
            if (kv.Value == 0) { hasShared = true; break; }

        if (!hasShared) return FormatObject(obj, escape);

        // Pass 2: format with circle labels
        _circleTable = table;
        _circleLabelCounter = 0;
        try { return FormatObject(obj, escape); }
        finally { _circleTable = null; }
    }

    /// <summary>True when *PRINT-PRETTY* is in effect.</summary>
    private static bool GetPrintPretty()
    {
        var sym = PrintSyms.Pretty;
        if (DynamicBindings.TryGet(sym, out var v)) return v is not Nil;
        return sym.IsBound && sym.Value != null && sym.Value is not Nil;
    }

    /// <summary>
    /// "'X" for (QUOTE X) and "#'CAR" for (FUNCTION CAR), per CLHS 22.1.3.4 --
    /// only under *PRINT-PRETTY*, and only for the exact two-element form, so
    /// (QUOTE X Y) and (QUOTE) still print as lists. Returns null when the
    /// abbreviation does not apply.
    ///
    /// Not abbreviating made every printed macroexpansion and every quoted datum
    /// in a report read as (QUOTE ...), which is both noisier and unlike what any
    /// other implementation shows.
    /// </summary>
    private static string? QuoteAbbreviation(Cons cons, bool escape)
    {
        if (cons.Car is not Symbol head) return null;
        string prefix;
        if (ReferenceEquals(head, Startup.Sym("QUOTE"))) prefix = "'";
        else if (ReferenceEquals(head, Startup.Sym("FUNCTION"))) prefix = "#'";
        else return null;
        if (cons.Cdr is not Cons rest || rest.Cdr is not Nil) return null;
        // A shared or circular cons needs its label, which the abbreviation has
        // nowhere to carry.
        if (_circleTable != null
            && (_circleTable.ContainsKey(cons) || _circleTable.ContainsKey(rest)))
            return null;
        if (!GetPrintPretty()) return null;
        return prefix + FormatObject(rest.Car, escape);
    }

    private static string FormatCons(Cons cons, bool escape)
    {
        if (PrintDepthExceeded()) return DepthGuardForm("(...)", cons);
        var abbrev = QuoteAbbreviation(cons, escape);
        if (abbrev != null) return abbrev;
        var sb0 = new System.Text.StringBuilder();
        FormatConsInto(sb0, cons, escape);
        return sb0.ToString();
    }

    /// <summary>Append OBJ's printed representation to SB. A nested list goes
    /// straight into the same builder instead of building its own string for the
    /// parent to copy in -- which is what made printing a tree cost per NODE
    /// rather than per character.</summary>
    private static void FormatObjectInto(System.Text.StringBuilder sb, LispObject obj, bool escape)
    {
        // Only the plain-cons case can shortcut: a *print-circle* table means the
        // object may need a #n= label (FormatObject's preamble), and the pprint
        // dispatch table can replace the whole rendering.
        if (obj is Cons c && _circleTable == null)
        {
            var dispatched = TryPprintDispatch(obj, escape, 0);
            if (dispatched != null) { sb.Append(dispatched); return; }
            // *print-level*: the same cut FormatObject's cons case makes.
            var level = GetPrintLevel();
            if (level.HasValue && PrintLevelDepth >= level.Value) { sb.Append('#'); return; }
            if (PrintDepthExceeded()) { sb.Append(DepthGuardForm("(...)", c)); return; }
            FormatConsInto(sb, c, escape);
            return;
        }
        sb.Append(FormatObject(obj, escape));
    }

    private static void FormatConsInto(System.Text.StringBuilder sb, Cons cons, bool escape)
    {
        // Same abbreviation as FormatCons, for lists reached as an element of
        // another list: (list 'a b) rather than (LIST (QUOTE A) B).
        var abbrev = QuoteAbbreviation(cons, escape);
        if (abbrev != null) { sb.Append(abbrev); return; }
        _formatConsDepth++;
        try
        {
            var printLength = GetPrintLength();
            // Was: a List<string> of the printed elements joined at the end, plus a
            // HashSet of every cons in the chain for the runaway guard. Both were
            // allocated per list AND per sublist, which is most of what printing a
            // tree cost (a 100-element list ran to ~10 KB). The pieces go straight
            // into a builder, and the guard is Floyd's two pointers -- no table.
            int listStart = sb.Length;
            sb.Append('(');
            LispObject current = cons;
            LispObject slow = cons;
            bool moveSlow = false;
            int count = 0;
            while (current is Cons c)
            {
                // *print-circle*: check CDR for circularity (skip first element: handled by caller)
                if (_circleTable != null && count > 0 && _circleTable.TryGetValue(c, out int cdrState))
                {
                    if (cdrState < 0) // back-reference
                    {
                        sb.Append(" . #").Append(-cdrState).Append("#)");
                        return;
                    }
                    if (cdrState == 0) // shared CDR, first print; assign label
                    {
                        int label = ++_circleLabelCounter;
                        _circleTable[c] = -label;
                        var lvl = GetPrintLevel();
                        if (lvl.HasValue && PrintLevelDepth >= lvl.Value)
                        {
                            sb.Append(" . #").Append(label).Append("=#)");
                            return;
                        }
                        string rest = FormatCons(c, escape);
                        sb.Append(" . #").Append(label).Append('=').Append(rest).Append(')');
                        return;
                    }
                }
                if (printLength.HasValue && count >= printLength.Value)
                {
                    if (count > 0) sb.Append(' ');
                    sb.Append("...");
                    break;
                }
                if (count > 0) sb.Append(' ');
                FormatObjectInto(sb, c.Car, escape);
                current = c.Cdr;
                count++;
                // Runaway guard: with *print-circle* off a circular CDR chain would
                // print forever. The meeting point is inside the cycle rather than at
                // its entry, so a few more elements appear before the "..." than the
                // per-cons table used to give -- printing a circular list this way is
                // outside what the standard defines, and terminating is the point.
                //
                // Only when there is no circle table: with *print-circle* on, the
                // table above is what terminates the walk, and it must be reached to
                // emit the #n# back-reference (ANSI PRINT.CONS.7 prints
                // #1=(17 . #1#), whose cycle closes after a single element).
                if (_circleTable == null)
                {
                    if (moveSlow) slow = ((Cons)slow).Cdr;
                    moveSlow = !moveSlow;
                    if (ReferenceEquals(current, slow))
                    {
                        // A circular list cannot be printed readably without
                        // *print-circle*: "..." reads back as something else (CLHS
                        // *print-readably*). Only checked here, once the cycle is known,
                        // so printing with *print-readably* NIL pays nothing.
                        if (GetPrintReadably())
                        {
                            var replacement = SignalPrintNotReadable(cons, escape);
                            sb.Length = listStart;
                            sb.Append(replacement);
                            return;
                        }
                        sb.Append(" ...");
                        current = Nil.Instance;
                        break;
                    }
                }
            }
            if (current is Nil || (current is Cons))
            {
                sb.Append(')');
                return;
            }
            sb.Append(" . ");
            FormatObjectInto(sb, current, escape);
            sb.Append(')');
        }
        finally { _formatConsDepth--; }
    }

    // Objects currently inside their own print-object dispatch, tracked by reference
    // identity. Re-entering the SAME object falls back to the default printer (guards
    // against self-recursion), but a nested DIFFERENT object, even of the same
    // category (struct-in-struct, instance-in-instance), must dispatch its own
    // print-object. A per-category boolean wrongly suppressed all same-category
    // nesting, falling inner objects back to #S(...) / #<...>.
    [System.ThreadStatic] private static HashSet<object>? _printObjectActive;

    /// <summary>Begin print-object dispatch for OBJ. Returns false if OBJ is already
    /// being printed (self-recursion): caller must use the default printer then.</summary>
    private static bool EnterPrintObject(object obj)
        => (_printObjectActive ??= new HashSet<object>(
                System.Collections.Generic.ReferenceEqualityComparer.Instance)).Add(obj);
    private static void ExitPrintObject(object obj) => _printObjectActive?.Remove(obj);

    // Objects whose default PRINT-OBJECT body is being printed now.
    [System.ThreadStatic] private static HashSet<object>? _printObjectBodies;

    private static bool InObjectBody(object obj)
        => _printObjectBodies != null && _printObjectBodies.Contains(obj);

    /// <summary>FORMAT-TOP for the body of an object's default PRINT-OBJECT method.</summary>
    internal static string FormatTopBody(LispObject obj, bool escape)
    {
        var bodies = _printObjectBodies ??= new HashSet<object>(
            System.Collections.Generic.ReferenceEqualityComparer.Instance);
        bool added = bodies.Add(obj);
        try { return FormatTop(obj, escape); }
        finally { if (added) bodies.Remove(obj); }
    }

    // The column of the destination's line where the object being printed at
    // top level starts, or -1 when not known (or when a pretty logical block
    // tracks the column itself).
    [System.ThreadStatic] private static int _printStartColumn = -1;

    // -2: not computed yet; the column of _printStartDest, or of the next
    // object FORMAT prints into _printStartFormatSb.
    private const int PrintStartColumnPending = -2;
    [System.ThreadStatic] private static LispObject? _printStartDest;
    [System.ThreadStatic] private static System.Text.StringBuilder? _printStartFormatSb;

    private static int PrintStartColumn()
    {
        if (_printStartColumn == PrintStartColumnPending)
            _printStartColumn = _printStartFormatSb != null
                ? FormatObjectStartColumn(_printStartFormatSb)
                : DestinationColumn(_printStartDest ?? Nil.Instance);
        return _printStartColumn;
    }

    /// <summary>The depth of the active PPRINT-LOGICAL-BLOCK, for *PRINT-LEVEL*.</summary>
    private static int PprintLogicalBlockDepth()
    {
        var sym = Startup.Sym("*%PPRINT-LEVEL*");
        var val = DynamicBindings.TryGet(sym, out var v) ? v : sym.Value;
        return val is Fixnum f ? (int)f.Value : 0;
    }

    // The printing depth (_formatConsDepth) inside the PRINT-OBJECT method of an
    // object printed on its own, while that method runs; -1 otherwise.
    [System.ThreadStatic] private static int _printObjectTopDepth = -1;

    /// <summary>The current printing depth a DEFSTRUCT :PRINT-FUNCTION receives.</summary>
    public static LispObject PrintObjectDepth() =>
        Fixnum.Make(_formatConsDepth > 0 ? _formatConsDepth - 1 : 0);

    /// <summary>FormatTop for output to the stream designator DEST: a PRINT-OBJECT
    /// method of the object is handed a buffer that knows the column the text
    /// will start at.</summary>
    internal static string FormatTopTo(LispObject obj, bool escape, LispObject dest)
    {
        if (_pprintActive)
        {
            // A string stream that is not the enclosing logical block's (one
            // opened inside it with WITH-OUTPUT-TO-STRING, say) starts output of
            // its own: the block's per-line prefix and state do not apply there.
            if (!PprintUnrelatedWriter(GetOutputWriter(dest)))
            {
                int blockDepth = _formatConsDepth, logical = PprintLogicalBlockDepth();
                _formatConsDepth += logical;
                try { return FormatTop(obj, escape); }
                finally { _formatConsDepth = blockDepth; }
            }
            var suspended = PprintSuspend();
            try { return FormatTopTo(obj, escape, dest); }
            finally { PprintResume(suspended); }
        }
        int saved = _printStartColumn;
        var savedDest = _printStartDest;
        var savedSb = _printStartFormatSb;
        int savedDepth = _formatConsDepth;
        _printStartColumn = PrintStartColumnPending;
        _printStartDest = dest;
        _printStartFormatSb = null;
        try { return FormatTop(obj, escape); }
        finally
        {
            _formatConsDepth = savedDepth;
            _printStartColumn = saved;
            _printStartDest = savedDest;
            _printStartFormatSb = savedSb;
        }
    }

    /// <summary>FormatTopTo for a WRITE to WRITER, letting a standard object
    /// queue its layout into the enclosing logical block's XP buffer.</summary>
    internal static string FormatTopToPprint(LispObject obj, bool escape, LispObject dest, TextWriter writer)
    {
        bool saved = _pprintIntegrate;
        _pprintIntegrate = _pprintActive && _pprintBuffering
            && ReferenceEquals(writer, _pprintStream)
            && (_pprintStaged == null || _pprintStaged.Count == 0)
            && _pprintStream is StringWriter;
        try { return FormatTopTo(obj, escape, dest); }
        finally { _pprintIntegrate = saved; }
    }

    /// <summary>The current column of output stream designator DEST, as FORMAT
    /// takes it (0 when unknown).</summary>
    private static int DestinationColumn(LispObject dest)
    {
        LispObject s = dest;
        if (s is Nil)
            s = DynamicBindings.TryGet(Startup.Sym("*STANDARD-OUTPUT*"), out var so) ? so : Startup.Sym("*STANDARD-OUTPUT*").Value!;
        else if (s is T)
            s = DynamicBindings.TryGet(Startup.Sym("*TERMINAL-IO*"), out var tio) ? tio : Startup.Sym("*TERMINAL-IO*").Value!;
        for (int guard = 0; guard < 16; guard++)
        {
            if (s is LispEchoStream es) s = es.OutputStream;
            else if (s is LispTwoWayStream tw) s = tw.OutputStream;
            else if (s is LispSynonymStream syn) s = DynamicBindings.Get(syn.Symbol);
            else break;
        }
        try { return StreamInitialColumn(s); }
        catch (LispErrorException) { return 0; }
    }

    /// <summary>Invoke a user PRINT-OBJECT method, binding the Lisp dynamic *PRINT-ESCAPE*
    /// to the printer's current ESCAPE so the method sees the value princ/prin1/~A/~S
    /// established. dotcl carries escape as a C# parameter and otherwise leaves the
    /// special var at its default T, so under princ/~A a method reading *PRINT-ESCAPE*
    /// wrongly took the escape branch (; was the condition-only special case).</summary>
    private static string InvokePrintObjectBound(GenericFunction gf, LispObject obj, bool escape)
    {
        var peSym = PrintSyms.Escape;
        DynamicBindings.Push(peSym, escape ? (LispObject)T.Instance : Nil.Instance);
        try
        {
            // Printed into a logical block's own buffer, the method is part of that block: its
            // newlines count for the sections around it and its blocks line up where it starts.
            if (_pprintIntegrate && _pprintActive && _pprintBuffering
                && _pprintStream is System.IO.StringWriter shared && StagedBuffersAreEmpty())
            {
                CallForPrimary(gf, obj, new LispOutputStream(shared));
                _pprintDispatchedDirect = true;
                return string.Empty;
            }
            var sw = new System.IO.StringWriter();
            var stream = new LispStringOutputStream(sw);
            // The object printed at top level starts where the destination's line
            // is: a logical block the method opens there lines up with it.
            if (_formatConsDepth <= 1 && PrintStartColumn() >= 0)
                stream.StartColumn = _printStartColumn;
            // For an object printed on its own, the method's stream knows its
            // column, so what the method prints there directly (a list under ~S
            // in a condition's report, say) is pretty printed as on its own.
            // The method's FORMAT calls are outermost ones on their own stream.
            // (A condition's report is invoked before the printer descends, at
            // depth 0; any other object's method at depth 1.)
            bool top = _formatConsDepth <= 1 && !_pprintActive;
            int savedTopDepth = _printObjectTopDepth, savedStartCol = _printStartColumn;
            int savedFmtDepth = _fmtCoreDepth;
            if (top)
            {
                _printObjectTopDepth = _formatConsDepth;
                _printStartColumn = -1;
                _fmtCoreDepth = 0;
            }
            PprintPushStaged(sw.GetStringBuilder());
            try { CallForPrimary(gf, obj, stream); }
            finally
            {
                PprintPopStaged(sw.GetStringBuilder());
                _printObjectTopDepth = savedTopDepth;
                _printStartColumn = savedStartCol;
                _fmtCoreDepth = savedFmtDepth;
            }
            return sw.ToString();
        }
        finally { DynamicBindings.Pop(peSym); }
    }

    private static string FormatConditionInstance(LispInstanceCondition lic, bool escape)
    {
        var inst = lic.Instance;
        var poSym = PrintObjectSymbol;
        if (poSym?.Function is GenericFunction gf
            && HasSpecializedPrintObjectMethodForInstance(gf, inst, orAuxiliary: true)
            && EnterPrintObject(inst))
        {
            try { return InvokePrintObjectBound(gf, inst, escape); }
            finally { ExitPrintObject(inst); }
        }
        if (GetPrintReadably()) return SignalPrintNotReadable(lic, escape);
        return inst.ToString();
    }

    /// <summary>The class name in the default report of a condition: package-qualified whatever
    /// *PACKAGE* is, with one colon for an external symbol and two otherwise.</summary>
    private static string ConditionClassNameText(Symbol name)
    {
        var pkg = name.HomePackage;
        if (pkg == null) return FormatTop(name, true);
        // As SBCL: the standard condition types are symbols of COMMON-LISP and read bare.
        if (pkg.Name == "COMMON-LISP") return name.Name;
        if (pkg.Name == "KEYWORD") return ":" + name.Name;
        return pkg.Name + (pkg.IsExternalSymbol(name.Name) ? ":" : "::") + name.Name;
    }

    /// <summary>The report of a condition instance printed without escape when no PRINT-OBJECT
    /// primary of the program's own applies: its format control, else the default text. This is
    /// what the default PRINT-OBJECT method writes, so auxiliary methods can wrap it.</summary>
    internal static string ConditionInstanceDefaultReport(LispInstance inst)
    {
        if (InstanceFormatControl(inst) is LispObject fcObj)
        {
            if (FormatControlText(fcObj) is string fcStr)
                return FormatString(fcStr, InstanceFormatArguments(inst));
            if (fcObj is LispFunction fcFn)
                return RenderFormatControlFunctionStrict(fcFn, InstanceFormatArguments(inst));
        }
        var cname = inst.Class.Name;
        return $"Condition {ConditionClassNameText(cname)} was signalled.";
    }

    /// <summary>True when a PRINT-OBJECT method of the program (or a :PRINT-FUNCTION /
    /// :PRINT-OBJECT option) takes this structure or instance over. Such a method is
    /// called whatever *PRINT-LEVEL* is.</summary>
    private static bool HasUserPrintMethod(LispObject obj)
    {
        if (FaslStructSyntax) return false;
        var poSym = PrintObjectSymbol;
        if (poSym?.Function is not GenericFunction gf) return false;
        if (LispStruct.TryAs(obj, out var st)) return HasSpecializedPrintObjectMethod(gf, st);
        if (obj is LispInstance inst) return HasSpecializedPrintObjectMethodForInstance(gf, inst, orAuxiliary: true);
        return false;
    }

    private static string FormatCompound(LispObject obj, bool escape)
    {
        if (PrintDepthExceeded()) return DepthGuardForm("#", obj);
        if (obj is not LispVector && HasUserPrintMethod(obj))
        {
            var po = PrintObjectSymbol;
            LispObject target = LispStruct.TryAs(obj, out var ust) ? ust : obj;
            if (po.Function is GenericFunction ugf && EnterPrintObject(target))
            {
                _formatConsDepth++;
                _userMethodDepth++;
                try { return InvokePrintObjectBound(ugf, target, escape); }
                finally { _userMethodDepth--; _formatConsDepth--; ExitPrintObject(target); }
            }
        }
        _formatConsDepth++;
        try
        {
            if (obj is LispVector vec)
            {
                return FormatVector(vec, escape);
            }
            // LispStruct: check for specialized print-object method first
            if (LispStruct.TryAs(obj, out var st))
            {
                // Writing a fasl literal: positional syntax, and no print-object
                // dispatch. A user's method is free to print something that does
                // not read back, and #S needs the structure class to exist in the
                // LOADING image to map slot names onto slots -- which is not
                // guaranteed, while the object itself only ever needed its type
                // symbol and its slots in order. This is the same escape hatch as
                // #<n>U: produced only here, read only by ReadConstantFromString.
                if (FaslStructSyntax) return FormatStructForFasl(st, escape);
                var poSym = PrintObjectSymbol;
                if (poSym?.Function is GenericFunction gf && HasSpecializedPrintObjectMethod(gf, st)
                    && EnterPrintObject(st))
                {
                    // No catch: a real error inside the user's print-object must propagate,
                    // not be swallowed into the default #S(...) printer.
                    try { return InvokePrintObjectBound(gf, st, escape); }
                    finally { ExitPrintObject(st); }
                }
                return FormatStruct(st, escape);
            }
            // LispInstance (CLOS): dispatch to print-object GF if specialized method exists
            if (obj is LispInstance inst)
            {
                var poSym = PrintObjectSymbol;
                if (poSym?.Function is GenericFunction gfInst && HasSpecializedPrintObjectMethodForInstance(gfInst, inst, orAuxiliary: true)
                    && EnterPrintObject(inst))
                {
                    try { return InvokePrintObjectBound(gfInst, inst, escape); }
                    finally { ExitPrintObject(inst); }
                }
                // A condition MAKE-INSTANCE made (MAKE-CONDITION wraps its instance
                // instead) still reports under princ / ~A from its format control. Checked
                // before *print-readably*: with escape off SBCL reports then too.
                if (!escape && IsConditionClass(inst.Class)
                    && InstanceFormatControl(inst) is LispObject fcObj)
                {
                    if (FormatControlText(fcObj) is string fcStr)
                        return FormatString(fcStr, InstanceFormatArguments(inst));
                    if (fcObj is LispFunction fcFn
                        && RenderFormatControlFunction(fcFn, InstanceFormatArguments(inst)) is string fcText)
                        return fcText;
                }
                // The default method prints #<...>, which does not read back. Under
                // *print-readably* CLHS (PRINT-UNREADABLE-OBJECT, 22.1.3) wants
                // PRINT-NOT-READABLE instead. This is also where a user method's
                // CALL-NEXT-METHOD lands.
                if (GetPrintReadably())
                    return SignalPrintNotReadable(inst, escape);
                return inst.ToString();
            }
            return obj.ToString();
        }
        finally { _formatConsDepth--; }
    }

    private static bool HasSpecializedPrintObjectMethodForInstance(GenericFunction gf, LispInstance inst,
                                                                    bool orAuxiliary = false)
    {
        var memo = PrintMemoOf(gf, inst.Class);
        if (orAuxiliary ? memo.WithAuxiliary : memo.Plain) return true;
        if (!memo.AnyInstanceEql) return false;
        // A method specialised EQL on this very object.
        foreach (var method in gf.Methods)
            if (method.Qualifiers.Length == 0 && method.Specializers.Length >= 1
                && method.Specializers[0] is EqlSpecializer es && ReferenceEquals(es.Object, inst))
                return true;
        return false;
    }

    /// <summary>True once the program has defined a PRINT-OBJECT method specialised on a
    /// built-in class (INTEGER, SYMBOL, STRING, CONS, ...) or EQL to an object that is
    /// not an instance. The printer writes those objects itself and only then asks
    /// whether such a method applies (CLHS 22.1.2: the object's PRINT-OBJECT method).</summary>
    internal static volatile bool PrintObjectOnBuiltins;

    /// <summary>True once such a method can apply to one of the atoms the plain printing paths handle (a string, a
    /// fixnum, a bignum, a character, a symbol, NIL, T): a method on READTABLE, say, leaves them alone and
    /// the plain paths stay open for them. Implies PrintObjectOnBuiltins.</summary>
    internal static volatile bool PrintObjectOnAtoms;

    internal static void NotePrintObjectMethod(GenericFunction gf, LispMethod method)
    {
        if ((PrintObjectOnBuiltins && PrintObjectOnAtoms) || method.Specializers.Length == 0
            || gf.Name.Name != "PRINT-OBJECT") return;
        var spec = method.Specializers[0];
        bool builtin = spec is LispClass sc && sc.IsBuiltIn
                       && sc.Name.Name != "T" && sc.Name.Name != "STANDARD-OBJECT";
        bool eql = spec is EqlSpecializer es && es.Object is not LispInstance;
        if (!builtin && !eql) return;
        bool atoms = eql;
        if (builtin)
        {
            var samples = new LispObject[] { Fixnum.Make(1), new Bignum(System.Numerics.BigInteger.Pow(10, 30)),
                                             new LispString("x"), LispChar.Make('a'), Nil.Instance, T.Instance };
            foreach (var sample in samples)
                if (ClassOf(sample) is LispClass cls
                    && (ReferenceEquals(cls, spec) || System.Array.IndexOf(cls.ClassPrecedenceList, spec) >= 0))
                { atoms = true; break; }
        }
        if (atoms) PrintObjectOnAtoms = true;
        PrintObjectOnBuiltins = true;
    }

    /// <summary>The plain printing paths' view of PrintObjectOnBuiltins for a plain atom.</summary>
    private static bool PrintObjectMayOverrideAtom(LispObject obj)
        => PrintObjectOnAtoms
           || (PrintObjectOnBuiltins && !(obj is Fixnum or LispString or Bignum or LispChar or Symbol or Nil or T));

    [System.ThreadStatic] private static List<LispObject>? _printOverrideActive;

    /// <summary>True when a program PRINT-OBJECT method on a built-in class or an EQL
    /// value applies to OBJ (instances, structures and conditions find theirs elsewhere).</summary>
    private static bool PrintObjectOverrideApplies(LispObject obj)
    {
        if (obj is LispInstance or LispCondition || LispStruct.TryAs(obj, out _)) return false;
        if (PrintObjectSymbol.Function is not GenericFunction gf) return false;
        var cls = ClassOf(obj) as LispClass;
        var tClass = FindClass(Startup.Sym("T")) as LispClass;
        var soClass = FindClass(Startup.Sym("STANDARD-OBJECT")) as LispClass;
        // By index: foreach over the interface boxes an enumerator for every printed object.
        var methods = gf.Methods;
        for (int mi = 0; mi < methods.Count; mi++)
        {
            var method = methods[mi];
            if (method.Qualifiers.Length != 0 || method.Specializers.Length == 0) continue;
            var spec = method.Specializers[0];
            if (spec is LispClass sc)
            {
                if (sc.IsBuiltIn && sc != tClass && sc != soClass && cls != null
                    && (sc == cls || System.Array.IndexOf(cls.ClassPrecedenceList, sc) >= 0))
                    return true;
            }
            else if (spec is EqlSpecializer es && IsTruthy(Eql(obj, es.Object)))
                return true;
        }
        return false;
    }

    /// <summary>The text of OBJ printed by the program's PRINT-OBJECT method that applies to
    /// it, or null when none does (instances, structures and conditions find theirs
    /// elsewhere). A method that calls the next one reaches the printer again for the same
    /// object: that inner call is not taken over.</summary>
    private static string? TryPrintObjectOverride(LispObject obj, bool escape)
    {
        if (!PrintObjectOverrideApplies(obj)) return null;
        var gf = (GenericFunction)PrintObjectSymbol.Function!;
        var active = _printOverrideActive ??= new List<LispObject>();
        foreach (var a in active) if (IsTruthy(Eql(a, obj))) return null;
        active.Add(obj);
        try { return InvokePrintObjectBound(gf, obj, escape); }
        finally { active.RemoveAt(active.Count - 1); }
    }

    internal static long PrintMemoComputes;
    private static Symbol? _printObjectSymbol;
    private static Symbol PrintObjectSymbol => _printObjectSymbol ??= Startup.Sym("PRINT-OBJECT");

    private static LispClass.PrintMethodMemo PrintMemoOf(GenericFunction gf, LispClass instClass)
    {
        int methodEpoch = GenericFunction.MethodEpoch, classEpoch = System.Threading.Volatile.Read(ref ClassRegistry.Epoch);
        var memo = instClass.PrintMemo;
        if (memo != null && ReferenceEquals(memo.Gf, gf) && memo.MethodEpoch == methodEpoch && memo.ClassEpoch == classEpoch)
            return memo;
        PrintMemoComputes++;
        bool plain = HasSpecializedPrintObjectMethodForClassUncached(gf, instClass, false);
        bool aux = plain || HasSpecializedPrintObjectMethodForClassUncached(gf, instClass, true);
        bool anyEql = false;
        foreach (var method in gf.Methods)
            if (method.Qualifiers.Length == 0 && method.Specializers.Length >= 1
                && method.Specializers[0] is EqlSpecializer es && es.Object is LispInstance)
            { anyEql = true; break; }
        memo = new LispClass.PrintMethodMemo(gf, methodEpoch, classEpoch, plain, aux, anyEql);
        instClass.PrintMemo = memo;
        return memo;
    }

    private static bool HasSpecializedPrintObjectMethodForClass(GenericFunction gf, LispClass instClass,
                                                                 bool orAuxiliary = false)
    {
        var memo = PrintMemoOf(gf, instClass);
        return orAuxiliary ? memo.WithAuxiliary : memo.Plain;
    }

    private static bool HasSpecializedPrintObjectMethodForClassUncached(GenericFunction gf, LispClass instClass,
                                                                 bool orAuxiliary)
    {
        var tClass = FindClass(Startup.Sym("T")) as LispClass;
        var soClass = FindClass(Startup.Sym("STANDARD-OBJECT")) as LispClass;
        foreach (var method in gf.Methods)
        {
            if ((method.Qualifiers.Length == 0 || orAuxiliary)
                && method.Specializers.Length >= 1
                && method.Specializers[0] is LispClass cls
                && cls != tClass
                && cls != soClass
                && (cls == instClass || System.Array.IndexOf(instClass.ClassPrecedenceList, cls) >= 0))
                return true;
        }
        return false;
    }

    private static bool HasSpecializedPrintObjectMethod(GenericFunction gf, LispStruct st, bool orAuxiliary = true)
    {
        var structClass = FindClassOrNil(st.TypeName) as LispClass;
        if (structClass == null) return false;
        var memo = PrintMemoOf(gf, structClass);
        return orAuxiliary ? memo.WithAuxiliary : memo.Plain;
    }

    /// <summary>While set, a structure prints as `#K(TYPE slot ...)`: slots in
    /// their own order, no slot names, no print-object. Set only while printing a
    /// fasl literal.</summary>
    [ThreadStatic] public static bool FaslStructSyntax;

    private static string FormatStructForFasl(LispStruct st, bool escape)
    {
        var sb = new System.Text.StringBuilder("#K(");
        sb.Append(FormatObject(st.TypeName, escape));
        foreach (var slot in st.SlotsSnapshot())
        {
            sb.Append(' ');
            sb.Append(FormatObject(slot, escape));
        }
        sb.Append(')');
        return sb.ToString();
    }

    private static string FormatStruct(LispStruct st, bool escape)
    {
        var printLength = GetPrintLength();
        // Look up struct class to get slot names
        var cls = Runtime.FindClassOrNil(st.TypeName) as LispClass;
        Symbol[]? slotNames = cls?.StructSlotNames;

        var sb = new System.Text.StringBuilder("#S(");
        // The type name prints as any symbol does: with its package prefix when
        // it is not accessible in *PACKAGE*, so the #S form reads back.
        sb.Append(FormatObject(st.TypeName, escape));

        int slotCount = st.SlotCount;
        int limit = printLength.HasValue ? Math.Min(printLength.Value, slotCount) : slotCount;

        for (int i = 0; i < limit; i++)
        {
            sb.Append(' ');
            // Print slot keyword name if available
            if (slotNames != null && i < slotNames.Length)
            {
                sb.Append(':');
                sb.Append(ApplyPrintCase(slotNames[i].Name));
                sb.Append(' ');
            }
            sb.Append(FormatObjectInStruct(st.GetSlot(i), escape));
        }

        if (printLength.HasValue && slotCount > printLength.Value)
            sb.Append(" ...");

        sb.Append(')');
        return sb.ToString();
    }

    // Slot text stays in the #S(...) string, not in the enclosing block first.
    private static string FormatObjectInStruct(LispObject obj, bool escape)
    {
        bool saved = _pprintIntegrate;
        _pprintIntegrate = false;
        try { return FormatObject(obj, escape); }
        finally { _pprintIntegrate = saved; }
    }

    private static bool GetPrintArray()
    {
        // Per CLHS: *print-readably* overrides *print-array*
        if (GetPrintReadably()) return true;
        LispObject val;
        if (DynamicBindings.TryGet(PrintSyms.Array, out val))
            return !(val is Nil);
        var sym = PrintSyms.Array;
        if (sym.IsBound && sym.Value != null) return !(sym.Value is Nil);
        return true; // default: print array contents
    }

    private static string FormatVector(LispVector vec, bool escape)
    {
        int rank = vec.Rank;

        // When *print-array* is NIL, print non-string vectors as unreadable objects
        if (!GetPrintArray() && !vec.IsCharVector)
        {
            if (rank == 1)
                return $"#<(SIMPLE-VECTOR {vec.Length})>";
            return $"#<(ARRAY T ...)>";
        }
        // Rank-0 arrays
        if (rank == 0)
        {
            if (GetPrintReadably() && vec.ElementTypeName != "T")
            {
                var err = new LispError($"Cannot print array readably: element-type {vec.ElementTypeName} not representable");
                err.ConditionTypeName = "PRINT-NOT-READABLE";
                err.PrintNotReadableObjectRef = vec;
                throw new LispErrorException(err);
            }
            var elem = vec.Length > 0 ? vec.ElementAt(0) : Nil.Instance;
            return $"#0A{FormatObject(elem, escape)}";
        }
        if (vec.IsBitVector)
        {
            if (rank == 1)
            {
                // Bit-vectors are not affected by *print-length* (CLHS 22.1.3.4)
                var sb = new System.Text.StringBuilder("#*");
                int len = vec.Length;
                for (int i = 0; i < len; i++)
                {
                    var elem = vec.ElementAt(i);
                    sb.Append(elem is Fixnum f ? f.Value.ToString() : "0");
                }
                // Bit vectors don't use "..." truncation per CLHS
                return sb.ToString();
            }
            // Multi-dimensional bit array
            return FormatMultiDimArray(vec, escape);
        }
        if (rank == 1)
        {
            if (GetPrintReadably() && vec.ElementTypeName != "T")
            {
                var err = new LispError($"Cannot print array readably: element-type {vec.ElementTypeName} not representable");
                err.ConditionTypeName = "PRINT-NOT-READABLE";
                err.PrintNotReadableObjectRef = vec;
                throw new LispErrorException(err);
            }
            var printLength = GetPrintLength();
            // Per CLHS 22.1.3.10: *print-readably* implies *print-escape* is true
            bool vecEscape = escape || GetPrintReadably();
            int declaredSize = vec.Length;
            var parts = new List<string>();
            int limit = printLength.HasValue ? Math.Min(printLength.Value, declaredSize) : declaredSize;
            for (int i = 0; i < limit; i++)
                parts.Add(FormatObject(vec.ElementAt(i), vecEscape));
            if (printLength.HasValue && declaredSize > printLength.Value)
                parts.Add("...");
            return $"#({string.Join(" ", parts)})";
        }
        // Multi-dimensional array
        return FormatMultiDimArray(vec, escape);
    }

    private static string FormatMultiDimArray(LispVector vec, bool escape)
    {
        int rank = vec.Rank;
        var sb = new System.Text.StringBuilder();
        sb.Append($"#{rank}A");

        if (rank == 0)
        {
            // Already handled above, but just in case
            sb.Append(FormatObject(vec.Length > 0 ? vec.ElementAt(0) : Nil.Instance, escape));
            return sb.ToString();
        }

        // Get dimensions
        var dims = vec.Dimensions;

        // Specialized element-type can't be encoded in #nA(...) syntax
        if (GetPrintReadably() && vec.ElementTypeName != "T")
        {
            var err = new LispError($"Cannot print array readably: element-type {vec.ElementTypeName} not representable");
            err.ConditionTypeName = "PRINT-NOT-READABLE";
            err.PrintNotReadableObjectRef = vec;
            throw new LispErrorException(err);
        }

        // Check if array has zero-size dimensions that make it unreadable
        // e.g., (0 3) prints as #2A() but reads back as (0 0): not similar
        if (GetPrintReadably() && rank >= 2)
        {
            bool hasZero = false;
            bool hasNonZeroAfterZero = false;
            for (int d = 0; d < rank; d++)
            {
                if (dims[d] == 0) hasZero = true;
                else if (hasZero) { hasNonZeroAfterZero = true; break; }
            }
            if (hasNonZeroAfterZero)
            {
                var err = new LispError($"Cannot print array readably: dimensions ({string.Join(" ", dims)}) lose information");
                err.ConditionTypeName = "PRINT-NOT-READABLE";
                err.PrintNotReadableObjectRef = vec;
                throw new LispErrorException(err);
            }
        }

        // Per CLHS 22.1.3.10: *print-readably* implies *print-escape* is true
        bool effectiveEscape = escape || GetPrintReadably();

        // Recursively build nested list structure
        // Pass current _formatConsDepth as base so leaf elements respect *print-level*
        // Subtract 1 because FormatCompound already incremented for the array object itself,
        // and depth=0 in FormatArrayDim represents the first paren level (which is 1 level deep).
        FormatArrayDim(vec, dims, 0, new int[rank], sb, effectiveEscape, 0, _formatConsDepth - 1);
        return sb.ToString();
    }

    private static void FormatArrayDim(LispVector vec, int[] dims, int dimIdx, int[] indices, System.Text.StringBuilder sb, bool escape, int depth, int baseConsDepth)
    {
        var printLevel = GetPrintLevel();
        // Check absolute depth (base context + array nesting) against *print-level*
        int absDepth = baseConsDepth + depth + 1;
        if (printLevel.HasValue && absDepth > printLevel.Value)
        {
            sb.Append('#');
            return;
        }
        var printLength = GetPrintLength();
        sb.Append('(');
        for (int i = 0; i < dims[dimIdx]; i++)
        {
            if (printLength.HasValue && i >= printLength.Value)
            {
                if (i > 0) sb.Append(' ');
                sb.Append("...");
                break;
            }
            if (i > 0) sb.Append(' ');
            indices[dimIdx] = i;
            if (dimIdx == dims.Length - 1)
            {
                // Leaf dimension - get actual element
                int rowMajor = 0;
                int multiplier = 1;
                for (int d = dims.Length - 1; d >= 0; d--)
                {
                    rowMajor += indices[d] * multiplier;
                    multiplier *= dims[d];
                }
                var elem = vec.ElementAt(rowMajor);
                // Set _formatConsDepth to reflect array nesting so nested objects
                // (like lists inside the array) respect *print-level*
                int saved = _formatConsDepth;
                _formatConsDepth = baseConsDepth + depth + 1;
                try { sb.Append(FormatObject(elem, escape)); }
                finally { _formatConsDepth = saved; }
            }
            else
            {
                FormatArrayDim(vec, dims, dimIdx + 1, indices, sb, escape, depth + 1, baseConsDepth);
            }
        }
        sb.Append(')');
    }

    /// <summary>
    /// Resolve *standard-output* to a TextWriter, handling all stream types.
    /// </summary>
    public static TextWriter GetStandardOutputWriter()
    {
        LispObject stdoutVal;
        if (!DynamicBindings.TryGet(Startup.Sym("*STANDARD-OUTPUT*"), out stdoutVal))
            stdoutVal = Startup.Sym("*STANDARD-OUTPUT*").Value!;
        // Delegate to the general resolver so gray/broadcast/echo streams funnel
        // through their CLOS output methods instead of leaking to Console.Out.
        return Runtime.GetTextWriter(stdoutVal);
    }

    /// <summary>
    /// Resolve a stream designator to a TextWriter for output.
    /// NIL -> *standard-output*, T -> *terminal-io*, otherwise extract writer from stream object.
    /// </summary>
    public static TextWriter GetOutputWriter(LispObject stream)
    {
        if (stream is Nil) return GetStandardOutputWriter();
        if (stream is T)
        {
            LispObject tio;
            if (!DynamicBindings.TryGet(Startup.Sym("*TERMINAL-IO*"), out tio))
                tio = Startup.Sym("*TERMINAL-IO*").Value!;
            return Runtime.GetTextWriter(tio);
        }
        // GetTextWriter handles output/file/two-way/echo/synonym/broadcast/gray
        // streams uniformly; the printer must not reimplement a narrower subset
        // (which previously dropped gray streams to Console.Out).
        return Runtime.GetTextWriter(stream);
    }

    public static LispObject Print(LispObject obj)
    {
        { var so = StandardOutputStream(); if (TryPrintPlain(obj, so, true, true)) return obj; }
        var w = GetStandardOutputWriter();
        if (!GrayTerpri(DynamicBindings.Get(Startup.Sym("*STANDARD-OUTPUT*"))))
        {
            w.Write('\n');
            PprintTrackWriteChar('\n');
        }
        w.Write(FormatTop(obj, true));
        w.Write(' ');
        w.Flush();
        UpdateAtLineStart(Nil.Instance, ' ');
        return obj;
    }

    public static LispObject Print2(LispObject obj, LispObject stream)
    {
        if (TryPrintPlain(obj, stream, true, true)) return obj;
        var w = GetOutputWriter(stream);
        // A Gray stream starts the line with STREAM-TERPRI, which it may specialize.
        if (!GrayTerpri(stream)) w.Write('\n');
        w.Write(FormatTop(obj, true));
        w.Write(' ');
        if (stream is not LispFileStream) w.Flush();
        UpdateAtLineStart(stream, ' ');
        return obj;
    }

    /// <summary>Record on STREAM whether TEXT, just written to it, left it at the
    /// start of a line. FRESH-LINE reads that flag, so every path that writes
    /// printed output straight to the stream's TextWriter has to keep it current.
    /// Empty text writes nothing and leaves the flag alone.</summary>
    internal static void NoteWritten(LispObject stream, string text)
    {
        if (text.Length > 0) UpdateAtLineStart(stream, text[text.Length - 1]);
    }

    public static LispObject Prin1(LispObject obj)
    {
        { var so = StandardOutputStream(); if (TryPrintPlain(obj, so, true, false)) return obj; }
        var w = GetStandardOutputWriter();
        var text = FormatTopTo(obj, true, Nil.Instance);
        w.Write(text);
        w.Flush();
        NoteWritten(Nil.Instance, text);
        return obj;
    }

    public static LispObject Prin12(LispObject obj, LispObject stream)
    {
        if (TryPrintPlain(obj, stream, true, false)) return obj;
        var w = GetOutputWriter(stream);
        var text = FormatTopToPprint(obj, true, stream, w);
        w.Write(text);
        PprintTrackWrite(text);
        // A file stream's writer is flushed when the stream is closed or on FINISH-OUTPUT, as for PRINC and WRITE
        // (see TryPrintPlain): flushing after every object cost a system call each.
        if (stream is not LispFileStream) w.Flush();
        NoteWritten(stream, text);
        return obj;
    }

    /// <summary>Render as princ does: no escape characters, and *print-readably*
    /// off. ~A is defined as printing "as by princ", and princ binds BOTH -- with
    /// only escape suppressed, a true *print-readably* escapes anyway, because
    /// readably implies escape. TOPLEVEL false renders with FormatObject instead
    /// of FormatTop, for the directives that print a non-number "in ~A format"
    /// from inside a larger piece of formatting.</summary>
    /// <summary>PRINC text of a string or a fixnum when nothing can change it: no
    /// pretty-printer block is open, and no pprint dispatch entry (a user's, or a standard
    /// one for this kind of object) could take it. Lets ~A skip the printer's state
    /// handling for the commonest arguments; false means print it the long way.</summary>
    internal static bool TryPlainPrincText(LispObject obj, out string text)
        => TryPlainPrintText(obj, false, out text);

    internal static bool TryAppendPlainPrintText(LispObject obj, bool escape, System.Text.StringBuilder sb)
    {
        if (PrintObjectOnAtoms && PrintObjectOverrideApplies(obj)) return false;
        if (_pprintActive || _circleTable != null || _circleCollect != null) return false;
        if (obj is not (LispString or Fixnum or Bignum or LispChar or Symbol)) return false;
        if (GetPrintReadably()) return false;
        if (_inPprintDispatch) return false;
        LispObject prettyVal;
        bool pretty;
        if (DynamicBindings.TryGet(SymPrintPretty, out prettyVal)) pretty = prettyVal is not Nil;
        else pretty = SymPrintPretty.Value is { } pv && pv is not Nil;
        if (pretty)
        {
            if (!DynamicBindings.TryGet(SymPprintDispatch, out var tableVal)) return false;
            if (tableVal is not LispPprintDispatchTable table) return false;
            if (table.Entries.Count > 0) return false;
            if (table.Standard && IsStdPprintObject(obj)) return false;
        }
        switch (obj)
        {
            case LispString str:
                AppendStringText(sb, str, escape);
                return true;
            case Fixnum fx:
                AppendFixnumText(sb, fx.Value);
                return true;
            case Bignum big:
                AppendBigIntegerText(sb, big.Value);
                return true;
            case LispChar ch:
                return TryAppendCharText(sb, ch.Value, escape);
            default:
                sb.Append(FormatSymbol((Symbol)obj, escape));
                return true;
        }
    }

    private static void AppendStringText(System.Text.StringBuilder sb, LispString str, bool escape)
    {
        if (!escape)
        {
#if NETSTANDARD2_0
            sb.Append(str.Value);
#else
            sb.Append(str.Chars);
#endif
            return;
        }
        sb.Append('"');
        var chars = str.Chars;
        for (int i = 0; i < chars.Length; i++)
        {
            char c = chars[i];
            if (c == '"' || c == '\\') sb.Append('\\');
            sb.Append(c);
        }
        sb.Append('"');
    }

    private static bool TryAppendCharText(System.Text.StringBuilder sb, char ch, bool escape)
    {
        if (!escape) { sb.Append(ch); return true; }
        if (ch == ' ') { sb.Append("#\\ "); return true; }
        if (ch > ' ' && ch < 127) { sb.Append("#\\"); sb.Append(ch); return true; }
        return false;
    }

    private static void AppendFixnumText(System.Text.StringBuilder sb, long value)
    {
        int radix = GetPrintBase();
        bool prefix = GetPrintRadix();
        if (radix == 10 && !prefix) { sb.Append(value); return; }
        if (prefix && radix != 10) AppendRadixPrefix(sb, radix);
        AppendLongRadix(sb, value, radix);
        if (prefix && radix == 10) sb.Append('.');
    }

    private static void AppendBigIntegerText(System.Text.StringBuilder sb, System.Numerics.BigInteger value)
    {
        int radix = GetPrintBase();
        bool prefix = GetPrintRadix();
        if (prefix && radix != 10) AppendRadixPrefix(sb, radix);
        AppendBigIntRadix(sb, value, radix);
        if (prefix && radix == 10) sb.Append('.');
    }

    private static void AppendRadixPrefix(System.Text.StringBuilder sb, int radix)
    {
        switch (radix)
        {
            case 2: sb.Append("#b"); break;
            case 8: sb.Append("#o"); break;
            case 16: sb.Append("#x"); break;
            default: sb.Append('#').Append(radix).Append('r'); break;
        }
    }

    private static void AppendLongRadix(System.Text.StringBuilder sb, long value, int radix)
    {
#if NETSTANDARD2_0
        sb.Append(ToRadixString(value, radix));
#else
        CheckRadix(radix);
        if (value == 0) { sb.Append('0'); return; }
        const string digitChars = "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ";
        bool neg = value < 0;
        ulong v = neg ? (ulong)(-value) : (ulong)value;
        System.Span<char> buf = stackalloc char[65];
        int pos = buf.Length;
        while (v > 0) { buf[--pos] = digitChars[(int)(v % (ulong)radix)]; v /= (ulong)radix; }
        if (neg) buf[--pos] = '-';
        sb.Append(buf.Slice(pos, buf.Length - pos));
#endif
    }

    private static void AppendULongRadix(System.Text.StringBuilder sb, ulong value, int radix)
    {
#if NETSTANDARD2_0
        sb.Append(BigIntToRadixString(new System.Numerics.BigInteger(value), radix));
#else
        CheckRadix(radix);
        if (value == 0) { sb.Append('0'); return; }
        const string digitChars = "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ";
        System.Span<char> buf = stackalloc char[65];
        int pos = buf.Length;
        while (value > 0) { buf[--pos] = digitChars[(int)(value % (ulong)radix)]; value /= (ulong)radix; }
        sb.Append(buf.Slice(pos, buf.Length - pos));
#endif
    }

    private static void AppendBigIntRadix(System.Text.StringBuilder sb, System.Numerics.BigInteger value, int radix)
    {
#if NETSTANDARD2_0
        sb.Append(BigIntToRadixString(value, radix));
#else
        CheckRadix(radix);
        if (value.IsZero) { sb.Append('0'); return; }
        if (value.Sign < 0) { sb.Append('-'); value = System.Numerics.BigInteger.Negate(value); }
        if (value <= ulong.MaxValue)
        {
            AppendULongRadix(sb, (ulong)value, radix);
            return;
        }
        System.Span<char> buf = stackalloc char[1024];
        if (radix == 10 || radix == 16)
        {
            string format = radix == 10 ? "D" : "X";
            if (value.TryFormat(buf, out int written, format,
                                System.Globalization.CultureInfo.InvariantCulture))
            {
                int start = 0;
                if (radix == 16) while (start < written - 1 && buf[start] == '0') start++;
                sb.Append(buf.Slice(start, written - start));
                return;
            }
        }
        sb.Append(BigIntToRadixString(value, radix));
#endif
    }

    /// <summary>The text PRINC (ESCAPE false) or PRIN1 (ESCAPE true) prints for a string,
    /// a fixnum or a symbol when nothing can change it; see TryPlainPrincText. With ESCAPE
    /// a true *print-readably* is left to the long way.</summary>
    internal static bool TryPlainPrintText(LispObject obj, bool escape, out string text)
    {
        text = "";
        // A PRINT-OBJECT method of the program on a built-in class takes the object over.
        if (PrintObjectOnAtoms) return false;
        if (_pprintActive || _circleTable != null || _circleCollect != null) return false;
        if (obj is not (LispString or Fixnum or Symbol or LispChar or Bignum)) return false;
        // PRINC binds *print-readably* to NIL; a true value is left to the long way.
        if (GetPrintReadably()) return false;
        if (_inPprintDispatch) return false;
        LispObject prettyVal;
        bool pretty;
        if (DynamicBindings.TryGet(SymPrintPretty, out prettyVal)) pretty = prettyVal is not Nil;
        else pretty = SymPrintPretty.Value is { } pv && pv is not Nil;
        if (pretty)
        {
            if (!DynamicBindings.TryGet(SymPprintDispatch, out var tableVal)) return false;
            if (tableVal is not LispPprintDispatchTable table) return false;
            if (table.Entries.Count > 0) return false;
            if (table.Standard && IsStdPprintObject(obj)) return false;
        }
        if (obj is LispChar or Bignum)
        {
            // The same text the string-stream path appends, from a builder of its own.
            var sb = new System.Text.StringBuilder();
            if (!TryAppendPlainPrintText(obj, escape, sb)) return false;
            text = sb.ToString();
            return true;
        }
        text = obj switch
        {
            LispString str => escape ? str.ToString() : str.Value,
            Fixnum fx => FormatInteger(fx.Value, false),
            _ => FormatSymbol((Symbol)obj, escape),
        };
        return true;
    }

    /// <summary>STREAM is a file or string output stream itself, not a designator, so that
    /// the printed text can go to its own writer.</summary>
    private static bool IsPlainOutputStream(LispObject stream)
        => !_pprintActive && (stream is LispFileStream || stream is LispOutputStream);

    private static LispObject StandardOutputStream()
        => DynamicBindings.TryGet(SymStandardOutput, out var so) ? so : SymStandardOutput.Value!;

    /// <summary>PRINC / PRIN1 / PRINT of a string, fixnum or symbol to a plain stream:
    /// the text is written straight to the stream's writer. False leaves everything to the caller.</summary>
    internal static bool TryPrintPlain(LispObject obj, LispObject stream, bool escape, bool printStyle)
    {
        if (!IsPlainOutputStream(stream)) return false;
        var w = GetTextWriter(stream);
        // A plain StringWriter's builder takes the text directly; BaseCharChecking must see every character.
        if (w.GetType() == typeof(System.IO.StringWriter))
        {
            var sb = ((System.IO.StringWriter)w).GetStringBuilder();
            if (printStyle) sb.Append('\n');
            if (!TryAppendPlainPrintText(obj, escape, sb))
            {
                if (printStyle) sb.Length--;
                return false;
            }
            if (printStyle) sb.Append(' ');
            // A file stream's writer already flushes its text on every write; the stream's
            // own buffer is flushed when it is closed or on FINISH-OUTPUT, as for WRITE-STRING.
            if (stream is not LispFileStream) w.Flush();
            if (printStyle) ((LispStream)stream).AtLineStart = false;
            else
            {
                int n = sb.Length;
                if (n > 0) ((LispStream)stream).AtLineStart = sb[n - 1] == '\n';
            }
            return true;
        }
        if (!TryPlainPrintText(obj, escape, out var text)) return false;
        if (printStyle) w.Write('\n');
        w.Write(text);
        if (printStyle) w.Write(' ');
        // A file stream's writer already flushes its text on every write; the stream's own
        // buffer is flushed when it is closed or on FINISH-OUTPUT, as for WRITE-STRING.
        if (stream is not LispFileStream) w.Flush();
        if (printStyle) ((LispStream)stream).AtLineStart = false;
        else if (text.Length > 0) ((LispStream)stream).AtLineStart = text[text.Length - 1] == '\n';
        return true;
    }

    public static string FormatAesthetic(LispObject obj, bool topLevel = true)
    {
        var readablySym = PrintSyms.Readably;
        DynamicBindings.Push(readablySym, Nil.Instance);
        try { return topLevel ? FormatTop(obj, false) : FormatObject(obj, false); }
        finally { DynamicBindings.Pop(readablySym); }
    }

    public static LispObject Princ(LispObject obj)
    {
        { var so = StandardOutputStream(); if (TryPrintPlain(obj, so, false, false)) return obj; }
        // CLHS: princ outputs as if by write with *print-escape* false, *print-readably* false
        var escapeSym = PrintSyms.Escape;
        var readablySym = PrintSyms.Readably;
        DynamicBindings.Push(escapeSym, Nil.Instance);
        DynamicBindings.Push(readablySym, Nil.Instance);
        try
        {
            var w = GetStandardOutputWriter();
            var text = FormatTopTo(obj, false, Nil.Instance);
            w.Write(text);
            w.Flush();
            NoteWritten(Nil.Instance, text);
            return obj;
        }
        finally
        {
            DynamicBindings.Pop(readablySym);
            DynamicBindings.Pop(escapeSym);
        }
    }

    // The printer variables WRITE-TO-STRING's keywords bind, in a fixed order; resolved once.
    private static readonly string[] s_printerKeywords = {
        "BASE", "RADIX", "ESCAPE", "PRETTY", "CIRCLE", "CASE", "GENSYM", "LEVEL", "LENGTH", "ARRAY",
        "READABLY", "RIGHT-MARGIN", "LINES", "MISER-WIDTH", "PPRINT-DISPATCH" };
    private static readonly string[] s_printerVariables = {
        "*PRINT-BASE*", "*PRINT-RADIX*", "*PRINT-ESCAPE*", "*PRINT-PRETTY*", "*PRINT-CIRCLE*", "*PRINT-CASE*",
        "*PRINT-GENSYM*", "*PRINT-LEVEL*", "*PRINT-LENGTH*", "*PRINT-ARRAY*", "*PRINT-READABLY*",
        "*PRINT-RIGHT-MARGIN*", "*PRINT-LINES*", "*PRINT-MISER-WIDTH*", "*PRINT-PPRINT-DISPATCH*" };
    private static readonly Symbol?[] s_printerVariableSyms = new Symbol?[15];
    internal static int PrinterVariableIndex(string keywordName)
    {
        var names = s_printerKeywords;
        for (int i = 0; i < names.Length; i++) if (names[i] == keywordName) return i;
        return -1;
    }
    internal static Symbol PrinterVariable(int id)
        => s_printerVariableSyms[id] ??= Startup.Sym(s_printerVariables[id]);

    /// <summary>True when *PRINT-PRETTY* is true and the pprint dispatch table has an entry (a user entry
    /// for a string type included): an object is then printed by the dispatch function, so the direct
    /// path for a string does not apply. Matches the test TryAppendPlainPrintText makes.</summary>
    private static bool PprintDispatchMayApply()
    {
        bool pretty;
        if (DynamicBindings.TryGet(SymPrintPretty, out var prettyVal)) pretty = prettyVal is not Nil;
        else pretty = SymPrintPretty.Value is { } pv && pv is not Nil;
        if (!pretty) return false;
        if (!DynamicBindings.TryGet(SymPprintDispatch, out var tableVal)) return true;
        return tableVal is not LispPprintDispatchTable table || table.Entries.Count > 0;
    }

    public static LispObject Princ2(LispObject obj, LispObject stream)
    {
        // A string to an open string output stream: appended to the stream's builder, with none of the
        // printer-variable lookups an object of another type needs (a string prints the same whatever
        // they hold). WRITE-CHAR and WRITE-STRING take the same direct path.
        if (obj is LispString plainStr && stream.GetType() == typeof(LispStringOutputStream)
            && !_pprintActive && !PrintObjectOnAtoms && _circleTable == null && _circleCollect == null)
        {
            var sso = System.Runtime.CompilerServices.Unsafe.As<LispStringOutputStream>(stream);
            if (sso.PlainBuilder is { } psb && !sso.IsClosed && sso.IsCharacterElement && !PprintDispatchMayApply())
            {
                AppendStringText(psb, plainStr, false);
                int pn = psb.Length;
                if (pn > 0) sso.AtLineStart = psb[pn - 1] == '\n';
                return obj;
            }
        }
        // A fixnum or a symbol to an open string output stream, with *print-base* 10 and no radix prefix (a
        // fixnum), and the printer variables a symbol's name depends on left to ApplyPrintCase: appended to the
        // builder as the long way would print it, minus the lookups that cannot matter here.
        if ((obj is Fixnum || obj is Symbol) && stream.GetType() == typeof(LispStringOutputStream)
            && !_pprintActive && !PrintObjectOnAtoms && _circleTable == null && _circleCollect == null)
        {
            var sso = System.Runtime.CompilerServices.Unsafe.As<LispStringOutputStream>(stream);
            if (sso.PlainBuilder is { } psb && !sso.IsClosed && sso.IsCharacterElement && !_inPprintDispatch
                && !PprintDispatchMayApply() && !GetPrintReadably())
            {
                if (obj is Fixnum fx)
                {
                    if (GetPrintBase() != 10 || GetPrintRadix()) goto longWay;
                    psb.Append(fx.Value);
                }
                else psb.Append(ApplyPrintCase(System.Runtime.CompilerServices.Unsafe.As<Symbol>(obj).Name));
                int pn = psb.Length;
                if (pn > 0) sso.AtLineStart = psb[pn - 1] == '\n';
                return obj;
            }
        }
        longWay:
        if (TryPrintPlain(obj, stream, false, false)) return obj;
        // CLHS: princ outputs as if by write with *print-escape* false, *print-readably* false
        var escapeSym = PrintSyms.Escape;
        var readablySym = PrintSyms.Readably;
        DynamicBindings.Push(escapeSym, Nil.Instance);
        DynamicBindings.Push(readablySym, Nil.Instance);
        try
        {
            var w = GetOutputWriter(stream);
            var text = FormatTopToPprint(obj, false, stream, w);
            w.Write(text);
            PprintTrackWrite(text);
            // A file stream's writer is flushed when the stream is closed or on FINISH-OUTPUT (see
            // TryPrintPlain); flushing it after every object cost a system call each.
            if (stream is not LispFileStream) w.Flush();
            NoteWritten(stream, text);
            return obj;
        }
        finally
        {
            DynamicBindings.Pop(readablySym);
            DynamicBindings.Pop(escapeSym);
        }
    }

    private static LispObject WriteStreamCore(LispObject obj, LispObject stream,
                                              Symbol? binding, LispObject value)
    {
        if (binding != null) DynamicBindings.Push(binding, value);
        try
        {
            bool escape = GetPrintEscapePublic();
            if (TryPrintPlain(obj, stream, escape, false)) return obj;
            var w = GetOutputWriter(stream);
            var text = FormatTopToPprint(obj, escape, stream, w);
            PprintFlushPendingBreak(w);
            w.Write(text);
            PprintTrackWrite(text);
            // A file stream's writer is flushed when the stream is closed or on FINISH-OUTPUT (see
            // TryPrintPlain); flushing it after every object cost a system call each.
            if (stream is not LispFileStream) w.Flush();
            NoteWritten(stream, text);
            return obj;
        }
        finally
        {
            if (binding != null) DynamicBindings.Pop(binding);
        }
    }

    public static LispObject WriteStream2(LispObject obj, LispObject stream)
        => WriteStreamCore(obj, stream, null, Nil.Instance);

    public static LispObject WriteStreamEscape3(LispObject obj, LispObject stream, LispObject value)
    {
        CheckWriteKeywordValue("ESCAPE", value);
        return WriteStreamCore(obj, stream, PrintSyms.Escape, value);
    }

    public static LispObject WriteStreamBase3(LispObject obj, LispObject stream, LispObject value)
    {
        CheckWriteKeywordValue("BASE", value);
        return WriteStreamCore(obj, stream, PrintSyms.Base, value);
    }

    public static LispObject WriteStreamRadix3(LispObject obj, LispObject stream, LispObject value)
    {
        CheckWriteKeywordValue("RADIX", value);
        return WriteStreamCore(obj, stream, PrintSyms.Radix, value);
    }

    public static LispObject WriteToString(LispObject obj)
    {
        // write-to-string: respects *print-escape* dynamic binding
        return new LispString(FormatTopFresh(obj, GetPrintEscape()));
    }

    public static LispObject WriteToStringBase(LispObject obj, LispObject baseVal)
    {
        CheckWriteKeywordValue("BASE", baseVal);
        var sym = PrinterVariable(PrinterVariableIndex("BASE"));
        DynamicBindings.Push(sym, baseVal);
        try { return WriteToString(obj); }
        finally { DynamicBindings.Pop(sym); }
    }

    public static LispObject Prin1ToString(LispObject obj)
    {
        return new LispString(FormatTopFresh(obj, true));
    }

    /// <summary>FormatTop for the *-TO-STRING functions. They print to a fresh
    /// string stream, which is not part of an enclosing pretty logical block
    /// (one a PRINT-OBJECT method may be running in): set the block's state aside,
    /// as FORMAT NIL does, so its per-line prefix does not get into the string.</summary>
    internal static string FormatTopFresh(LispObject obj, bool escape)
    {
        if (!_pprintActive) return FormatTop(obj, escape);
        var suspended = PprintSuspend();
        try { return FormatTop(obj, escape); }
        finally { PprintResume(suspended); }
    }

    [ThreadStatic] private static bool _inBacktraceRender;
    /// <summary>Render one backtrace argument: bounded depth/length, cycle-safe, and
    /// guarded against re-entry and printer errors (e.g. a print-object method that
    /// itself signals). Called only while formatting a backtrace, never on the call
    /// hot path.</summary>
    public static string BacktraceArgString(LispObject obj)
    {
        if (_inBacktraceRender) return "#";   // a nested print escaped back here
        _inBacktraceRender = true;
        var lvl = PrintSyms.Level;
        var len = PrintSyms.Length;
        var cir = PrintSyms.Circle;
        DynamicBindings.Push(lvl, Fixnum.Make(4));
        DynamicBindings.Push(len, Fixnum.Make(8));
        DynamicBindings.Push(cir, T.Instance);
        try
        {
            var s = FormatTop(obj, true);
            return s.Length > 80 ? s.Substring(0, 79) + "..." : s;
        }
        catch
        {
            return "#<" + obj.GetType().Name + ">";
        }
        finally
        {
            DynamicBindings.Pop(cir);
            DynamicBindings.Pop(len);
            DynamicBindings.Pop(lvl);
            _inBacktraceRender = false;
        }
    }

    /// <summary>PRINC-TO-STRING of a LispString answered without the printer. A diagnostic for tests.</summary>
    public static long PrincStringFastPaths;
    public static long GetPrincStringFastPaths() => PrincStringFastPaths;

    /// <summary>Whether a pprint dispatch table in effect could print OBJ (a string) itself: *PRINT-PRETTY* is true and the
    /// dispatch table has a user entry or a standard entry for it (TRYPPRINTDISPATCH decides the same way).</summary>
    private static bool PprintMayPrintString(LispObject obj)
    {
        if (!GetPrintPretty()) return false;
        if (!DynamicBindings.TryGet(PrintSyms.PprintDispatch, out var tableVal)) return false;
        if (tableVal is not LispPprintDispatchTable table) return false;
        return table.Entries.Count > 0 || (table.Standard && IsStdPprintObject(obj));
    }

    private static bool PprintMayPrintCondition(LispCondition cond)
    {
        if (!GetPrintPretty()) return false;
        if (!DynamicBindings.TryGet(PrintSyms.PprintDispatch, out var tableVal)) return false;
        if (tableVal is not LispPprintDispatchTable table) return false;
        return table.Entries.Count > 0;
    }

    public static LispObject PrincToString(LispObject obj)
    {
        // A string princs as its own characters whatever the printer variables say (no escape, no case, no
        // base): a fresh string without binding *PRINT-READABLY* or running the printer. yason's encoder asks
        // for the name of every key of every object this way.
        if (obj is LispString plain && !PprintMayPrintString(plain))
        {
            PrincStringFastPaths++;
            return plain.StrOrNull is { } shared ? new LispString(shared) : new LispString(plain.Value);
        }
        // The same for a character vector with a fill pointer or that is adjustable (what the readers of JSON and XML
        // libraries build their names with).
        if (obj is LispVector cvec && cvec.IsCharVector && !PprintMayPrintString(cvec))
        {
            PrincStringFastPaths++;
            return new LispString(cvec.ToCharString());
        }
        if (obj is LispCondition condFast && condFast is not LispInstanceCondition
            && !GetPrintCircle() && _circleCollect == null && _circleTable == null
            && !PprintMayPrintCondition(condFast))
        {
            var rSym = PrintSyms.Readably;
            DynamicBindings.Push(rSym, Nil.Instance);
            try { return new LispString(GetConditionReport(condFast)); }
            finally { DynamicBindings.Pop(rSym); }
        }
        // CLHS: princ-to-string == (write-to-string obj :escape nil :readably nil)
        var readablySym = PrintSyms.Readably;
        DynamicBindings.Push(readablySym, Nil.Instance);
        try
        {
            return new LispString(FormatTopFresh(obj, false));
        }
        finally
        {
            DynamicBindings.Pop(readablySym);
        }
    }

    /// <summary>
    /// Print list elements with pprint-logical-block and newlines between elements.
    /// Used by pprint-fill (FILL), pprint-linear (LINEAR), and pprint-tabular (FILL + tab).
    /// </summary>
    public static void PprintListWithNewlines(TextWriter w, LispObject list, bool colonP, string newlineKind, int tabSize = 0,
                                               bool alreadyLabeled = false)
    {
        bool escape = GetPrintEscapePublic();
        if (list is not Cons && list is not Nil)
        {
            var s = FormatTop(list, escape);
            w.Write(s);
            PprintTrackWrite(s);
            w.Flush();
            return;
        }
        // Pretty printing with *print-circle*: scan for shared structure, label the list
        // itself if needed, and lay the elements out as without *print-circle*.
        if (GetPrintPretty() && list is Cons && GetPrintCircle() && !alreadyLabeled)
        {
            bool scanned = PprintCircleScan(list);
            try
            {
                // A shared or circular tail needs the label machinery of the general printer.
                if (_circleTable != null)
                {
                    var seen = new HashSet<object>(ReferenceEqualityComparer.Instance);
                    int index = 0;
                    bool tailShared = false;
                    for (LispObject cur = list; cur is Cons tc; cur = tc.Cdr, index++)
                    {
                        if (!seen.Add(tc) || (index > 0 && _circleTable.TryGetValue(tc, out int tcState) && tcState == 0))
                        { tailShared = true; break; }
                    }
                    if (tailShared)
                    {
                        var flat = FormatTop(list, escape);
                        if (!colonP && flat.StartsWith("(", System.StringComparison.Ordinal) && flat.EndsWith(")", System.StringComparison.Ordinal))
                            flat = flat.Substring(1, flat.Length - 2);
                        w.Write(flat);
                        PprintTrackWrite(flat);
                        w.Flush();
                        return;
                    }
                }
                var rootLabel = PprintCircleCheckRoot(list);
                if (rootLabel != null)
                {
                    w.Write(rootLabel);
                    PprintTrackWrite(rootLabel);
                    if (rootLabel.EndsWith("#", StringComparison.Ordinal)) { w.Flush(); return; }
                }
                PprintListWithNewlines(w, list, colonP, newlineKind, tabSize, alreadyLabeled: true);
            }
            finally { if (scanned) PprintCircleEnd(); }
            return;
        }
        // When *print-pretty* is nil the list stays flat, as PPRINT-NEWLINE is
        // inert then. *print-circle* also needs FormatTop for shared structure.
        if (!GetPrintPretty() || (list is Cons && GetPrintCircle() && !alreadyLabeled))
        {
            var formatted = FormatTop(list, escape);
            if (!colonP && formatted.StartsWith("(", System.StringComparison.Ordinal) && formatted.EndsWith(")", System.StringComparison.Ordinal))
                formatted = formatted.Substring(1, formatted.Length - 2);
            w.Write(formatted);
            PprintTrackWrite(formatted);
            w.Flush();
            return;
        }
        // *print-level*: the block itself is one level; at the limit it prints as #.
        int blockLevel = PprintLogicalBlockDepth();
        if (GetPrintLevel() is int plevelLimit && blockLevel >= plevelLimit)
        {
            w.Write('#');
            PprintTrackWriteChar('#');
            w.Flush();
            return;
        }
        var levelSym = Startup.Sym("*%PPRINT-LEVEL*");
        DynamicBindings.Push(levelSym, Fixnum.Make(blockLevel + 1));
        try
        {
        // Write elements inside the block so nested standard objects see its sections.
        int? printLength = GetPrintLength();
        var items = new List<LispObject>();
        var cur2 = (LispObject)list;
        LispObject? dottedTail = null;
        string? dottedTailText = null;
        bool first = true;
        while (cur2 is Cons c2)
        {
            if (!first && _circleTable != null && _circleTable.TryGetValue(c2, out int circ) && circ < 0)
            {
                dottedTailText = $"#{-circ}#";
                break;
            }
            first = false;
            if (printLength.HasValue && items.Count >= printLength.Value) break;
            items.Add(c2.Car);
            cur2 = c2.Cdr;
        }
        bool truncated = printLength.HasValue && items.Count >= printLength.Value && cur2 is Cons;
        if (cur2 is not Nil && cur2 is not Cons)
            dottedTail = cur2;

        string prefix = colonP ? "(" : "";
        string suffix = colonP ? ")" : "";
        w.Write(prefix);
        PprintTrackWrite(prefix);
        PprintStartBlock(w, prefix.Length);
        if (suffix.Length > 0) PprintSetBlockSuffix(suffix.Length);
        var elementStream = new LispOutputStream(w);
        void WriteElement(LispObject obj)
        {
            var text = FormatTopToPprint(obj, escape, elementStream, w);
            w.Write(text);
            PprintTrackWrite(text);
        }
        try
        {
            for (int ei = 0; ei < items.Count; ei++)
            {
                if (ei > 0)
                {
                    w.Write(' ');
                    PprintTrackWriteChar(' ');
                    if (tabSize > 0)
                        PprintTab(w, "SECTION-RELATIVE", 0, tabSize);
                    PprintConditionalNewline(w, newlineKind);
                }
                PprintFlushPendingBreak(w);
                WriteElement(items[ei]);
            }
            if (truncated)
            {
                // The marker is one more element for the line breaker: a separator and
                // its newline come before it, as for the elements.
                w.Write(' ');
                PprintTrackWriteChar(' ');
                if (tabSize > 0)
                    PprintTab(w, "SECTION-RELATIVE", 0, tabSize);
                PprintConditionalNewline(w, newlineKind);
                PprintFlushPendingBreak(w);
                w.Write("...");
                PprintTrackWrite("...");
            }
            if (dottedTail != null || dottedTailText != null)
            {
                // The dotted tail follows the separator after the last element.
                w.Write(' ');
                PprintTrackWriteChar(' ');
                if (tabSize > 0)
                    PprintTab(w, "SECTION-RELATIVE", 0, tabSize);
                PprintConditionalNewline(w, newlineKind);
                var dot = ". ";
                w.Write(dot);
                PprintTrackWrite(dot);
                if (dottedTail != null)
                    WriteElement(dottedTail);
                else
                {
                    w.Write(dottedTailText);
                    PprintTrackWrite(dottedTailText!);
                }
            }
        }
        finally
        {
            PprintEndBlock();
        }
        w.Write(suffix);
        PprintTrackWrite(suffix);
        w.Flush();
        }
        finally { DynamicBindings.Pop(levelSym); }
    }

    public static LispObject Terpri(LispObject[] args)
    {
        if (args.Length > 1) throw new LispErrorException(new LispProgramError($"TERPRI: wrong number of arguments: {args.Length} (expected 0-1)"));
        return TerpriTo(args.Length > 0 ? args[0] : Nil.Instance);
    }

    /// <summary>(TERPRI) and (TERPRI stream) for a call the compiler sees with 0 or 1
    /// arguments: no argument array.</summary>
    public static LispObject Terpri0() => TerpriTo(Nil.Instance);
    public static LispObject Terpri1(LispObject streamArg) => TerpriTo(streamArg);

    private static LispObject TerpriTo(LispObject streamArg)
    {
        LispObject stream;
        if (streamArg is not Nil)
            stream = streamArg is T ? DynamicBindings.Get(Startup.Sym("*TERMINAL-IO*")) : streamArg;
        else
            stream = DynamicBindings.Get(Startup.Sym("*STANDARD-OUTPUT*"));
        if (stream.GetType() == typeof(LispStringOutputStream) && !_pprintActive)
        {
            var sso = System.Runtime.CompilerServices.Unsafe.As<LispStringOutputStream>(stream);
            if (sso.PlainBuilder is { } tsb && !sso.IsClosed && sso.IsCharacterElement)
            {
                tsb.Append('\n');
                sso.AtLineStart = true;
                return Nil.Instance;
            }
        }
        if (stream.GetType() == typeof(LispFileStream))
        {
            var pw = PlainFileCharWriter(stream);
            if (pw != null && pw.TryWriteCharPlain('\n'))
            {
                System.Runtime.CompilerServices.Unsafe.As<LispFileStream>(stream).AtLineStart = true;
                return Nil.Instance;
            }
        }
        if (GrayTerpri(stream)) return Nil.Instance;
        var writer = GetTextWriter(stream);
        writer.Write('\n');
        Runtime.UpdateAtLineStart(stream, '\n');
        if (PprintUnrelatedWriter(writer)) return Nil.Instance;
        PprintTrackWriteChar('\n');
        PprintAfterNewline(writer);
        return Nil.Instance;
    }

    /// <summary>
    /// The Gray output stream a designator writes to, looking through synonym,
    /// two-way and echo streams; null when the output side is not a Gray
    /// character output stream.
    /// </summary>
    internal static LispInstance? ResolveGrayOutput(LispObject stream)
    {
        var s = stream;
        for (int depth = 0; depth < 64; depth++)
        {
            switch (s)
            {
                case LispSynonymStream syn: s = DynamicBindings.Get(syn.Symbol); continue;
                case LispTwoWayStream tw: s = tw.OutputStream; continue;
                case LispEchoStream es: s = es.OutputStream; continue;
                case LispInstance gi when IsGrayStream(gi): return gi;
                default: return null;
            }
        }
        return null;
    }

    /// <summary>
    /// TERPRI on a Gray stream is STREAM-TERPRI, which a stream may specialize
    /// (to track its column, or to write a different line ending). Returns
    /// false when STREAM is not a Gray stream, so the caller writes the newline
    /// itself.
    /// </summary>
    internal static bool GrayTerpri(LispObject stream)
    {
        var gi = ResolveGrayOutput(stream);
        if (gi == null) return false;
        var fn = GrayStreamLookup.GrayOrCl("STREAM-TERPRI");
        if (fn == null) return false;
        CallForPrimary(fn, gi);
        PprintTrackWriteChar('\n');
        PprintAfterNewline(GetTextWriter(stream));
        return true;
    }

    /// <summary>
    /// Whether a Gray stream is at the start of a line, per STREAM-START-LINE-P.
    /// A stream that cannot answer (no applicable method) counts as at the start,
    /// which is what was assumed for every Gray stream before.
    /// </summary>
    /// <summary>FRESH-LINE on a Gray stream by calling STREAM-FRESH-LINE; true when it wrote a
    /// newline. False when the stream has no such method (the caller then asks
    /// STREAM-START-LINE-P).</summary>
    internal static bool TryGrayFreshLine(LispInstance gi, out bool wrote)
    {
        wrote = false;
        var fn = GrayStreamLookup.GrayOrCl("STREAM-FRESH-LINE");
        if (fn == null) return false;
        wrote = CallForPrimary(fn, gi) is not Nil;
        if (wrote) { PprintTrackWriteChar('\n'); PprintAfterNewline(GetTextWriter(gi)); }
        return true;
    }

    /// <summary>The initial "at the start of a line" state FORMAT starts from on a Gray stream. A
    /// control string that begins with ~& is a fresh-line on the stream itself, so
    /// STREAM-FRESH-LINE is called (it writes the newline) and the format starts at a line start.
    /// Otherwise STREAM-START-LINE-P answers, when the string has a ~&.</summary>
    internal static bool GrayFormatAtLineStart(LispInstance gi, string template)
    {
        if (template.StartsWith("~&", System.StringComparison.Ordinal) && TryGrayFreshLine(gi, out _)) return true;
        return template.IndexOf('&') < 0 || GrayStartLineP(gi);
    }

    internal static bool GrayStartLineP(LispInstance gi)
    {
        var fn = GrayStreamLookup.GrayOrCl("STREAM-START-LINE-P");
        if (fn == null) return true;
        try { return CallForPrimary(fn, gi) is not Nil; }
        catch (LispErrorException) { return true; }
    }

    public static LispObject FreshLine(LispObject[] args)
    {
        if (args.Length > 1) throw new LispErrorException(new LispProgramError($"FRESH-LINE: wrong number of arguments: {args.Length} (expected 0-1)"));
        return FreshLineTo(args.Length > 0 ? args[0] : Nil.Instance);
    }

    public static LispObject FreshLine0() => FreshLineTo(Nil.Instance);
    public static LispObject FreshLine1(LispObject streamArg) => FreshLineTo(streamArg);

    private static LispObject FreshLineTo(LispObject streamArg)
    {
        LispObject stream;
        if (streamArg is not Nil)
            stream = streamArg is T ? DynamicBindings.Get(Startup.Sym("*TERMINAL-IO*")) : streamArg;
        else
            stream = DynamicBindings.Get(Startup.Sym("*STANDARD-OUTPUT*"));

        // A Gray stream decides for itself whether it is at the start of a
        // line: FRESH-LINE is STREAM-FRESH-LINE there, whose default asks
        // STREAM-START-LINE-P. Writing a newline through the TextWriter bridge
        // instead ignored a stream that tracks its own column.
        // An open character file stream already at the start of a line: nothing to write.
        if (stream.GetType() == typeof(LispFileStream))
        {
            var ffs = System.Runtime.CompilerServices.Unsafe.As<LispFileStream>(stream);
            if (ffs.AtLineStart && !ffs.IsClosed && ffs.IsOutput) return Nil.Instance;
        }
        var grayOut = ResolveGrayOutput(stream);
        if (grayOut != null)
        {
            var freshFn = GrayStreamLookup.GrayOrCl("STREAM-FRESH-LINE");
            if (freshFn != null)
            {
                if (CallForPrimary(freshFn, grayOut) is Nil) return Nil.Instance;
                PprintTrackWriteChar('\n');
                PprintAfterNewline(GetTextWriter(stream));
                return T.Instance;
            }
        }

        // Resolve to the actual output stream for AtLineStart check
        LispObject resolved = stream;
        resolved = ResolveOutputWrappers(resolved);
        RequireOpen(resolved, "FRESH-LINE");
        if (resolved is LispStream notOutput && !notOutput.IsOutput)
            throw new LispErrorException(new LispTypeError(
                "FRESH-LINE: not an output stream", resolved, Startup.Sym("STREAM")));

        // Check if at start of line
        bool atLineStart = false;
        if (resolved is LispStringOutputStream sout)
        {
            // The last character of the buffer, without copying the whole text out.
            atLineStart = sout.EndsAtLineStart();
        }
        else if (resolved is LispStream ls)
        {
            atLineStart = ls.AtLineStart;
        }

        if (atLineStart) return Nil.Instance;

        var writer = GetTextWriter(stream);
        writer.Write('\n');
        Runtime.UpdateAtLineStart(stream, '\n');
        if (PprintUnrelatedWriter(writer)) return T.Instance;
        // Inside a logical block the new line starts with the per-line prefixes,
        // as after TERPRI.
        PprintTrackWriteChar('\n');
        PprintAfterNewline(writer);
        return T.Instance;
    }

    internal static void RegisterPrinterBuiltins()
    {
        // WRITE-TO-STRING: variadic with printer keyword args
        Emitter.CilAssembler.RegisterFunction("WRITE-TO-STRING", new LispFunction(args => {
            Runtime.CheckArityMin("WRITE-TO-STRING", args, 1);
            var obj = args[0];
            // No keywords is the ordinary call. The keyword scan below builds a
            // List and a HashSet before it knows whether there are any, which
            // made (write-to-string x) cost more than twice (prin1-to-string x).
            if (args.Length == 1) return Runtime.WriteToString(obj);
            if ((args.Length - 1) % 2 != 0)
                throw new LispErrorException(new LispProgramError("WRITE-TO-STRING: odd number of keyword arguments"));
            // Check :allow-other-keys (first occurrence wins)
            bool? wtsAllowOtherKeys = null;
            for (int i = 1; i < args.Length - 1; i += 2) {
                if (args[i] is Symbol ak && ak.Name == "ALLOW-OTHER-KEYS" && wtsAllowOtherKeys == null)
                    wtsAllowOtherKeys = !(args[i + 1] is Nil);
            }
            // Bind printer variables from keyword args: the first occurrence of each wins.
            int nkw = (args.Length - 1) / 2;
            var bindSyms = new Symbol[nkw];
            var bindVals = new LispObject[nkw];
            int nb = 0;
            ulong seenVars = 0;
            for (int i = 1; i < args.Length - 1; i += 2) {
                if (args[i] is not Symbol kw)
                    throw new LispErrorException(new LispProgramError("WRITE-TO-STRING: invalid keyword argument"));
                if (kw.Name == "ALLOW-OTHER-KEYS") continue;
                int vid = PrinterVariableIndex(kw.Name);
                if (vid < 0)
                {
                    if (wtsAllowOtherKeys != true)
                        throw new LispErrorException(new LispProgramError($"WRITE-TO-STRING: unknown keyword argument :{kw.Name}"));
                    continue;
                }
                if ((seenVars & (1UL << vid)) != 0) continue; // duplicate: skip
                seenVars |= 1UL << vid;
                CheckWriteKeywordValue(kw.Name, args[i + 1]);
                bindSyms[nb] = PrinterVariable(vid);
                bindVals[nb] = args[i + 1];
                nb++;
            }
            // Push dynamic bindings
            for (int i = 0; i < nb; i++) DynamicBindings.Push(bindSyms[i], bindVals[i]);
            try {
                return Runtime.WriteToString(obj);
            } finally {
                for (int i = nb - 1; i >= 0; i--) DynamicBindings.Pop(bindSyms[i]);
            }
        }, "WRITE-TO-STRING", -1));
        // WRITE: variadic with :stream and printer keyword args
        Emitter.CilAssembler.RegisterFunction("WRITE", new LispFunction(args => {
            Runtime.CheckArityMin("WRITE", args, 1);
            var obj = args[0];
            // Same shape as WRITE-TO-STRING above: with no keywords there is
            // nothing to parse and nothing to bind.
            if (args.Length == 1)
            {
                TextWriter w1 = Runtime.GetOutputWriter(Nil.Instance);
                var t1 = Runtime.FormatTopToPprint(obj, Runtime.GetPrintEscapePublic(), Nil.Instance, w1);
                Runtime.PprintFlushPendingBreak(w1);
                w1.Write(t1);
                Runtime.PprintTrackWrite(t1);
                w1.Flush();
                Runtime.NoteWritten(Nil.Instance, t1);
                return obj;
            }
            if ((args.Length - 1) % 2 != 0)
                throw new LispErrorException(new LispProgramError("WRITE: odd number of keyword arguments"));
            // Parse :stream keyword and printer variable bindings
            // Per CLHS 3.4.1.4: first value for duplicate keywords takes precedence
            LispObject? streamArg = null;
            var bindings = new System.Collections.Generic.List<(Symbol, LispObject)>((args.Length - 1) / 2);
            bool? allowOtherKeys = null;
            // First pass: check for :allow-other-keys (first occurrence wins per CLHS 3.4.1.4)
            for (int i = 1; i < args.Length - 1; i += 2) {
                if (args[i] is Symbol ak && ak.Name == "ALLOW-OTHER-KEYS" && allowOtherKeys == null)
                    allowOtherKeys = !(args[i + 1] is Nil);
            }
            for (int i = 1; i < args.Length - 1; i += 2) {
                if (args[i] is not Symbol kw)
                    throw new LispErrorException(new LispProgramError("WRITE: invalid keyword argument"));
                if (kw.Name == "ALLOW-OTHER-KEYS") continue;
                bool duplicateKey = false;
                for (int j = 1; j < i; j += 2)
                    if (args[j] is Symbol earlier && (ReferenceEquals(earlier, kw) || earlier.Name == kw.Name)) { duplicateKey = true; break; }
                if (duplicateKey) continue; // duplicate keyword: skip
                if (kw.Name == "STREAM") {
                    streamArg = args[i + 1];
                    continue;
                }
                var printVar = kw.Name switch {
                    "BASE" => PrintSyms.Base,
                    "RADIX" => PrintSyms.Radix,
                    "ESCAPE" => PrintSyms.Escape,
                    "PRETTY" => PrintSyms.Pretty,
                    "CIRCLE" => PrintSyms.Circle,
                    "CASE" => PrintSyms.Case,
                    "GENSYM" => PrintSyms.Gensym,
                    "LEVEL" => PrintSyms.Level,
                    "LENGTH" => PrintSyms.Length,
                    "ARRAY" => PrintSyms.Array,
                    "READABLY" => PrintSyms.Readably,
                    "RIGHT-MARGIN" => PrintSyms.RightMargin,
                    "LINES" => PrintSyms.Lines,
                    "MISER-WIDTH" => PrintSyms.MiserWidth,
                    "PPRINT-DISPATCH" => PrintSyms.PprintDispatch,
                    _ => null
                };
                if (printVar != null)
                {
                    CheckWriteKeywordValue(kw.Name, args[i + 1]);
                    bindings.Add((printVar, args[i + 1]));
                }
                else if (allowOtherKeys != true)
                    throw new LispErrorException(new LispProgramError($"WRITE: unknown keyword argument :{kw.Name}"));
            }
            // Resolve output stream. GetOutputWriter handles the NIL->*standard-output*
            // and T->*terminal-io* designators plus output/file/two-way/echo/synonym/
            // broadcast/gray streams uniformly; do not reimplement a narrower subset
            // here (which previously dropped gray streams to Console.Out).
            TextWriter writer = Runtime.GetOutputWriter(streamArg ?? Nil.Instance);
            // Push dynamic bindings
            foreach (var (sym, val) in bindings) DynamicBindings.Push(sym, val);
            try {
                // Use FormatTop which respects print variables including *print-circle*
                bool escape = Runtime.GetPrintEscapePublic();
                var text = Runtime.FormatTopToPprint(obj, escape, streamArg ?? Nil.Instance, writer);
                Runtime.PprintFlushPendingBreak(writer);
                writer.Write(text);
                Runtime.PprintTrackWrite(text);
                if (streamArg is not LispFileStream) writer.Flush();
                Runtime.NoteWritten(streamArg ?? Nil.Instance, text);
                return obj;
            } finally {
                for (int i = bindings.Count - 1; i >= 0; i--) DynamicBindings.Pop(bindings[i].Item1);
            }
        }, "WRITE", -1));
        Startup.RegisterUnary("PRIN1-TO-STRING", Runtime.Prin1ToString);
        Startup.RegisterUnary("PRINC-TO-STRING", Runtime.PrincToString);

        // Print: PRINT, PRIN1, PRINC (1 or 2 args)
        Emitter.CilAssembler.RegisterFunction("PRINT",
            new LispFunction(args => {
                if (args.Length == 1) return Runtime.Print(args[0]);
                if (args.Length == 2) return Runtime.Print2(args[0], args[1]);
                throw new LispErrorException(new LispProgramError($"PRINT: wrong number of arguments: {args.Length} (expected 1-2)"));
            }, "PRINT", -1));
        Emitter.CilAssembler.RegisterFunction("PRIN1",
            new LispFunction(args => {
                if (args.Length == 1) return Runtime.Prin1(args[0]);
                if (args.Length == 2) return Runtime.Prin12(args[0], args[1]);
                throw new LispErrorException(new LispProgramError($"PRIN1: wrong number of arguments: {args.Length} (expected 1-2)"));
            }, "PRIN1", -1));
        Emitter.CilAssembler.RegisterFunction("PRINC",
            new LispFunction(args => {
                if (args.Length == 1) return Runtime.Princ(args[0]);
                if (args.Length == 2) return Runtime.Princ2(args[0], args[1]);
                throw new LispErrorException(new LispProgramError($"PRINC: wrong number of arguments: {args.Length} (expected 1-2)"));
            }, "PRINC", -1));

        // terpri: funcallable wrapper
        Emitter.CilAssembler.RegisterFunction("TERPRI",
            new LispFunction(args => Runtime.Terpri(args)));
        // fresh-line: funcallable wrapper
        Emitter.CilAssembler.RegisterFunction("FRESH-LINE",
            new LispFunction(args => Runtime.FreshLine(args)));

        // ===== Pretty-printer stubs =====
        // PPRINT: pretty-print object (stub: just prin1 + newline)
        Emitter.CilAssembler.RegisterFunction("PPRINT", new LispFunction(args => {
            if (args.Length < 1)
                throw new LispErrorException(new LispProgramError("PPRINT: requires at least 1 argument"));
            if (args.Length > 2)
                throw new LispErrorException(new LispProgramError($"PPRINT: too many arguments: {args.Length} (expected 1-2)"));
            var obj = args[0];
            var stream = args.Length >= 2 && args[1] is not Nil ? args[1] : (LispObject)Nil.Instance;
            var w = Runtime.GetOutputWriter(stream);
            // CLHS: pprint is like print but with *print-pretty* T and no trailing space
            DynamicBindings.Push(PrintSyms.Pretty, T.Instance);
            try {
                if (!Runtime.GrayTerpri(stream)) w.Write('\n');
                var ptext = Runtime.FormatTop(obj, true);
                w.Write(ptext);
                w.Flush();
                Runtime.UpdateAtLineStart(stream, ptext.Length > 0 ? ptext[ptext.Length - 1] : '\n');
            } finally {
                DynamicBindings.Pop(PrintSyms.Pretty);
            }
            return MultipleValues.Values(); // pprint returns no values
        }, "PPRINT", -1));
        // PPRINT-NEWLINE: requires 1-2 args (kind &optional stream), kind must be valid
        static LispObject PprintNewlineKindType() =>
            Runtime.List(Startup.Sym("MEMBER"), Startup.Keyword("LINEAR"), Startup.Keyword("FILL"),
                         Startup.Keyword("MISER"), Startup.Keyword("MANDATORY"));
        Emitter.CilAssembler.RegisterFunction("PPRINT-NEWLINE", new LispFunction(args => {
            if (args.Length < 1)
                throw new LispErrorException(new LispProgramError("PPRINT-NEWLINE: requires at least 1 argument"));
            if (args.Length > 2)
                throw new LispErrorException(new LispProgramError("PPRINT-NEWLINE: too many arguments"));
            var kind = args[0];
            if (kind is not Symbol ks)
                throw new LispErrorException(new LispTypeError(
                    $"PPRINT-NEWLINE: invalid kind {kind}", kind, PprintNewlineKindType()));
            string kn = ks.Name;
            if (kn != "LINEAR" && kn != "MISER" && kn != "FILL" && kn != "MANDATORY")
                throw new LispErrorException(new LispTypeError(
                    $"PPRINT-NEWLINE: invalid kind {kind}", kind, PprintNewlineKindType()));
            // When *print-pretty* is T, handle newline kinds
            var prettyVal = DynamicBindings.TryGet(PrintSyms.Pretty, out var pv) ? pv : PrintSyms.Pretty.Value;
            if (prettyVal is not Nil && !(args.Length >= 2 && Runtime.PprintDestIsForeignWrapper(args[1])))
            {
                var stream = args.Length >= 2 && args[1] is not Nil ? args[1] : (LispObject)Nil.Instance;
                var w = Runtime.GetOutputWriter(stream);
                if (kn == "MANDATORY")
                {
                    Runtime.PprintMandatoryNewline(w);
                    w.Flush();
                }
                else if (kn == "FILL" || kn == "LINEAR" || kn == "MISER")
                {
                    Runtime.PprintConditionalNewline(w, kn);
                    w.Flush();
                }
            }
            return Nil.Instance;
        }, "PPRINT-NEWLINE", -1));
        // PPRINT-INDENT: requires 2-3 args (relative-to n &optional stream)
        Emitter.CilAssembler.RegisterFunction("PPRINT-INDENT", new LispFunction(args => {
            if (args.Length < 2)
                throw new LispErrorException(new LispProgramError("PPRINT-INDENT: requires at least 2 arguments"));
            if (args.Length > 3)
                throw new LispErrorException(new LispProgramError("PPRINT-INDENT: too many arguments"));
            // Validate relative-to argument
            if (args[0] is not Symbol rel || (rel.Name != "BLOCK" && rel.Name != "CURRENT"))
                throw new LispErrorException(new LispError($"PPRINT-INDENT: invalid relative-to: {args[0]}, expected :BLOCK or :CURRENT"));
            // When *print-pretty* is T, update indentation
            var prettyVal = DynamicBindings.TryGet(PrintSyms.Pretty, out var pv) ? pv : PrintSyms.Pretty.Value;
            if (prettyVal is not Nil)
            {
                int n = args[1] switch
                {
                    Fixnum fx => (int)fx.Value,
                    SingleFloat sf => (int)sf.Value,
                    DoubleFloat df => (int)df.Value,
                    _ => 0
                };
                Runtime.PprintSetIndent(rel.Name, n,
                    args.Length > 2 ? Runtime.GetOutputWriter(args[2]) : null);
            }
            return Nil.Instance;
        }, "PPRINT-INDENT", -1));
        // %PPRINT-START-BLOCK: internal helper (stream prefix-length &optional per-line-prefix) -> NIL
        Emitter.CilAssembler.RegisterFunction("%PPRINT-START-BLOCK", new LispFunction(args => {
            if (args.Length < 2)
                throw new LispErrorException(new LispProgramError("%PPRINT-START-BLOCK: requires 2 arguments"));
            var stream = args[0];
            var w = Runtime.GetOutputWriter(stream);
            int prefixLen = args[1] is Fixnum fx ? (int)fx.Value : 0;
            string? perLinePrefix = args.Length > 2 && args[2] is LispString plp ? plp.Value : null;
            // The buffer a PRINT-OBJECT method is handed knows the column its
            // text starts at on the destination; a block opened on its first
            // line starts that much further right.
            int offset = 0;
            if (!_pprintActive && stream is LispStringOutputStream sos
                && sos.StartColumn > 0 && w is System.IO.StringWriter sw0)
            {
                var sb0 = sw0.GetStringBuilder();
                int k = sb0.Length - 1;
                while (k >= 0 && sb0[k] != '\n') k--;
                if (k < 0) offset = sos.StartColumn;
            }
            Runtime.PprintStartBlock(w, prefixLen, perLinePrefix, offset);
            Runtime.PprintBlockObjPush(stream);
            return Nil.Instance;
        }, "%PPRINT-START-BLOCK", -1));
        // %PPRINT-SET-BLOCK-SUFFIX: internal helper (suffix) -> NIL
        Emitter.CilAssembler.RegisterFunction("%PPRINT-SET-BLOCK-SUFFIX", new LispFunction(args => {
            if (args.Length > 0 && args[0] is LispString suffix)
                Runtime.PprintSetBlockSuffix(suffix.Value.Length);
            return Nil.Instance;
        }, "%PPRINT-SET-BLOCK-SUFFIX", -1));
        // %PPRINT-SHADOW-FOR: the stream a PPRINT-LOGICAL-BLOCK writes into. A file or console
        // stream has no text to lay the block out in, so the block gets a string stream that
        // starts at the column the stream is at, and %PPRINT-SHADOW-FINISH writes what it
        // collected to the stream. A string stream, or a stream a block is already open on,
        // is its own shadow.
        Emitter.CilAssembler.RegisterFunction("%PPRINT-SHADOW-FOR", new LispFunction(args => {
            var stream = args[0];
            if (!Runtime.PprintShadowWanted(stream)) return stream;
            var shadow = new LispStringOutputStream(new System.IO.StringWriter());
            shadow.StartColumn = Runtime.StreamColumn(stream) ?? 0;
            return shadow;
        }, "%PPRINT-SHADOW-FOR", -1));
        Emitter.CilAssembler.RegisterFunction("%PPRINT-SHADOW-FINISH", new LispFunction(args => {
            if (!ReferenceEquals(args[0], args[1]) && args[1] is LispStringOutputStream shadow)
            {
                var text = shadow.GetString();
                if (text.Length > 0) Runtime.WriteString2(new LispString(text), args[0]);
            }
            return Nil.Instance;
        }, "%PPRINT-SHADOW-FINISH", -1));
        // %PPRINT-END-BLOCK: internal helper () -> NIL
        Emitter.CilAssembler.RegisterFunction("%PPRINT-END-BLOCK", new LispFunction(args => {
            Runtime.PprintBlockObjPop();
            Runtime.PprintEndBlock();
            return Nil.Instance;
        }, "%PPRINT-END-BLOCK", -1));
        Emitter.CilAssembler.RegisterFunction("%PPRINT-END-BLOCK-ABANDONED", new LispFunction(args => {
            Runtime.PprintBlockObjPop();
            Runtime.PprintEndBlockAbandoned(args[0]);
            return Nil.Instance;
        }, "%PPRINT-END-BLOCK-ABANDONED", -1));
        // %PPRINT-CIRCLE-SCAN: scan list for shared structure, returns T if scan started
        Emitter.CilAssembler.RegisterFunction("%PPRINT-CIRCLE-SCAN", new LispFunction(args => {
            if (args.Length < 1) return Nil.Instance;
            return Runtime.PprintCircleScan(args[0]) ? (LispObject)T.Instance : Nil.Instance;
        }, "%PPRINT-CIRCLE-SCAN", -1));
        // %PPRINT-CIRCLE-END: end circle detection
        Emitter.CilAssembler.RegisterFunction("%PPRINT-CIRCLE-END", new LispFunction(args => {
            Runtime.PprintCircleEnd();
            return Nil.Instance;
        }, "%PPRINT-CIRCLE-END", -1));
        // %PPRINT-CIRCLE-CHECK-ROOT: check the block's list without labeling it
        Emitter.CilAssembler.RegisterFunction("%PPRINT-CIRCLE-CHECK-ROOT", new LispFunction(args => {
            if (args.Length < 1) return Nil.Instance;
            var label = Runtime.PprintCircleCheckRoot(args[0]);
            return label != null ? (LispObject)new LispString(label) : Nil.Instance;
        }, "%PPRINT-CIRCLE-CHECK-ROOT", -1));
        // %PPRINT-CIRCLE-CHECK: check if list has circle label, returns label string or NIL
        Emitter.CilAssembler.RegisterFunction("%PPRINT-CIRCLE-CHECK", new LispFunction(args => {
            if (args.Length < 1) return Nil.Instance;
            var label = Runtime.PprintCircleCheckList(args[0]);
            return label != null ? (LispObject)new LispString(label) : Nil.Instance;
        }, "%PPRINT-CIRCLE-CHECK", -1));
        // %PPRINT-FORMAT-CONTENT: format a cons content bypassing circle-table label check
        // Used by pprint-pop macro to write "#n=CONTENT" after emitting "#n=" prefix
        Emitter.CilAssembler.RegisterFunction("%PPRINT-FORMAT-CONTENT", new LispFunction(args => {
            if (args.Length < 1) return new LispString("");
            bool escape = Runtime.GetPrintEscapePublic();
            return new LispString(Runtime.FormatCircleContent(args[0], escape));
        }, "%PPRINT-FORMAT-CONTENT", -1));
        // %PPRINT-WRITE-CONTENT: print an already-labeled list's content in place
        Emitter.CilAssembler.RegisterFunction("%PPRINT-WRITE-CONTENT", new LispFunction(args => {
            if (args.Length < 2) return Nil.Instance;
            var w = Runtime.GetOutputWriter(args[0]);
            if (!GetPrintPretty())
            {
                var text = Runtime.FormatCircleContent(args[1], Runtime.GetPrintEscapePublic());
                w.Write(text);
                PprintTrackWrite(text);
                return Nil.Instance;
            }
            Runtime.PprintListWithNewlines(w, args[1], true, "FILL", 0, alreadyLabeled: true);
            return Nil.Instance;
        }, "%PPRINT-WRITE-CONTENT", -1));
        // PPRINT-TAB: requires 3-4 args (kind colnum colinc &optional stream)
        Emitter.CilAssembler.RegisterFunction("PPRINT-TAB", new LispFunction(args => {
            if (args.Length < 3)
                throw new LispErrorException(new LispProgramError("PPRINT-TAB: requires at least 3 arguments"));
            if (args.Length > 4)
                throw new LispErrorException(new LispProgramError("PPRINT-TAB: too many arguments"));
            // Validate kind argument
            var validKinds = new[] { "LINE", "SECTION", "LINE-RELATIVE", "SECTION-RELATIVE" };
            if (args[0] is not Symbol kindSym || !Array.Exists(validKinds, k => k == kindSym.Name))
                throw new LispErrorException(new LispError($"PPRINT-TAB: invalid kind: {args[0]}, expected :LINE, :SECTION, :LINE-RELATIVE, or :SECTION-RELATIVE"));
            // Check *print-pretty*
            var ppSym = PrintSyms.Pretty;
            var ppVal = DynamicBindings.TryGet(ppSym, out var ppv) ? ppv : ppSym.Value;
            if (ppVal is Nil) return Nil.Instance;
            int colnum = args[1] is Fixnum cn ? (int)cn.Value : 0;
            int colinc = args[2] is Fixnum ci ? (int)ci.Value : 0;
            var streamArg2 = args.Length > 3 && args[3] is not Nil ? args[3] : (LispObject)Nil.Instance;
            var w = Runtime.GetOutputWriter(streamArg2);
            Runtime.PprintTab(w, kindSym.Name, colnum, colinc);
            return Nil.Instance;
        }, "PPRINT-TAB", -1));
        // PPRINT-FILL: prints list elements separated by fill-style newlines
        Emitter.CilAssembler.RegisterFunction("PPRINT-FILL", new LispFunction(args => {
            if (args.Length < 2)
                throw new LispErrorException(new LispProgramError("PPRINT-FILL: requires at least 2 arguments"));
            if (args.Length > 4)
                throw new LispErrorException(new LispProgramError($"PPRINT-FILL: too many arguments: {args.Length} (expected 2-4)"));
            var stream = args[0] is not Nil ? args[0] : (LispObject)Nil.Instance;
            var list = args[1];
            bool colonP = args.Length < 3 || args[2] is not Nil; // default T
            var w = Runtime.GetOutputWriter(stream);
            Runtime.PprintListWithNewlines(w, list, colonP, "FILL");
            return Nil.Instance;
        }, "PPRINT-FILL", -1));
        // PPRINT-LINEAR: prints list elements separated by linear-style newlines
        Emitter.CilAssembler.RegisterFunction("PPRINT-LINEAR", new LispFunction(args => {
            if (args.Length < 2)
                throw new LispErrorException(new LispProgramError("PPRINT-LINEAR: requires at least 2 arguments"));
            if (args.Length > 4)
                throw new LispErrorException(new LispProgramError($"PPRINT-LINEAR: too many arguments: {args.Length} (expected 2-4)"));
            var stream = args[0] is not Nil ? args[0] : (LispObject)Nil.Instance;
            var list = args[1];
            bool colonP = args.Length < 3 || args[2] is not Nil; // default T
            var w = Runtime.GetOutputWriter(stream);
            Runtime.PprintListWithNewlines(w, list, colonP, "LINEAR");
            return Nil.Instance;
        }, "PPRINT-LINEAR", -1));
        // PPRINT-TABULAR: prints list in tabular form with fill-style newlines and tab stops
        Emitter.CilAssembler.RegisterFunction("PPRINT-TABULAR", new LispFunction(args => {
            if (args.Length < 2)
                throw new LispErrorException(new LispProgramError("PPRINT-TABULAR: requires at least 2 arguments"));
            if (args.Length > 5)
                throw new LispErrorException(new LispProgramError($"PPRINT-TABULAR: too many arguments: {args.Length} (expected 2-5)"));
            var stream = args[0] is not Nil ? args[0] : (LispObject)Nil.Instance;
            var list = args[1];
            bool colonP = args.Length < 3 || args[2] is not Nil; // default T
            int tabSize = 16; // CLHS default
            if (args.Length >= 5 && args[4] is not Nil)
            {
                if (args[4] is Fixnum ts && ts.Value >= 0) tabSize = (int)Math.Min(ts.Value, int.MaxValue);
                else if (args[4] is Bignum tb && tb.Value.Sign > 0) tabSize = int.MaxValue;
                else throw new LispErrorException(new LispTypeError("PPRINT-TABULAR: tabsize must be a non-negative integer", args[4], Startup.Sym("UNSIGNED-BYTE")));
            }
            if (tabSize <= 0) tabSize = 1;
            var w = Runtime.GetOutputWriter(stream);
            Runtime.PprintListWithNewlines(w, list, colonP, "FILL", tabSize);
            return Nil.Instance;
        }, "PPRINT-TABULAR", -1));
        // COPY-PPRINT-DISPATCH: (&optional table): 0-1 args
        Emitter.CilAssembler.RegisterFunction("COPY-PPRINT-DISPATCH", new LispFunction(args => {
            if (args.Length > 1)
                throw new LispErrorException(new LispProgramError("COPY-PPRINT-DISPATCH: too many arguments"));
            LispObject source;
            if (args.Length == 0)
                source = PrintSyms.PprintDispatch.Value ?? Nil.Instance;
            else
                source = args[0];

            if (source is Nil)
                return new LispPprintDispatchTable(standard: true); // fresh standard table
            if (source is LispPprintDispatchTable table)
                return new LispPprintDispatchTable(table);
            throw new LispErrorException(new LispTypeError(
                $"COPY-PPRINT-DISPATCH: argument must be a pprint dispatch table or NIL, got {source}",
                source, Startup.Sym("NULL")));
        }, "COPY-PPRINT-DISPATCH", -1));
        // PPRINT-DISPATCH: (object &optional table): 1-2 args
        Emitter.CilAssembler.RegisterFunction("PPRINT-DISPATCH", new LispFunction(args => {
            if (args.Length < 1)
                throw new LispErrorException(new LispProgramError("PPRINT-DISPATCH: requires at least 1 argument"));
            if (args.Length > 2)
                throw new LispErrorException(new LispProgramError("PPRINT-DISPATCH: too many arguments"));
            var obj = args[0];
            LispPprintDispatchTable? table = null;
            if (args.Length >= 2 && args[1] is not (LispPprintDispatchTable or Nil))
                throw new LispErrorException(new LispTypeError(
                    "PPRINT-DISPATCH: not a pprint dispatch table", args[1], Startup.Sym("PPRINT-DISPATCH-TABLE")));
            if (args.Length >= 2 && args[1] is LispPprintDispatchTable t)
                table = t;
            else
            {
                LispObject tableVal;
                if (DynamicBindings.TryGet(PrintSyms.PprintDispatch, out tableVal))
                    table = tableVal as LispPprintDispatchTable;
                else
                    table = PrintSyms.PprintDispatch.Value as LispPprintDispatchTable;
            }
            if (table == null)
                return MultipleValues.Values2(Nil.Instance, Nil.Instance);
            (LispObject TypeSpec, LispObject Function, double Priority)? best = null;
            foreach (var entry in table.Entries.Values)
            {
                if (MatchesTypeSpec(obj, entry.TypeSpec))
                {
                    if (best == null || entry.Priority > best.Value.Priority)
                        best = entry;
                }
            }
            if (best == null)
            {
                // The standard entries: lists and vectors.
                if (table.Standard && Runtime.IsStdPprintObjectPublic(obj))
                    return MultipleValues.Values2(Runtime.StdPprintFunction, T.Instance);
                return MultipleValues.Values2(Runtime.DefaultPprintFunction, Nil.Instance);
            }
            return MultipleValues.Values2(best.Value.Function, T.Instance);
        }, "PPRINT-DISPATCH", -1));
        // SET-PPRINT-DISPATCH: (type-specifier function &optional priority table)
        Emitter.CilAssembler.RegisterFunction("SET-PPRINT-DISPATCH", new LispFunction(args => {
            if (args.Length < 2)
                throw new LispErrorException(new LispProgramError("SET-PPRINT-DISPATCH: requires at least 2 arguments"));
            if (args.Length > 4)
                throw new LispErrorException(new LispProgramError("SET-PPRINT-DISPATCH: too many arguments"));
            var typeSpec = args[0];
            var func = args[1];
            // NIL removes the entry; anything else must be callable, or every later print
            // of a matching object fails inside the printer and so does the report of it.
            if (func is not (Nil or LispFunction or Symbol))
                throw new LispErrorException(new LispTypeError(
                    "SET-PPRINT-DISPATCH: not a function designator", func, Startup.Sym("FUNCTION")));
            double priority = 0;
            if (args.Length >= 3)
            {
                var prio = args[2];
                priority = prio switch {
                    Fixnum f => (double)f.Value,
                    SingleFloat sf => (double)sf.Value,
                    DoubleFloat df => df.Value,
                    Ratio r => Arithmetic.RatioToDouble(r),
                    Bignum b => (double)b.Value,
                    _ => throw new LispErrorException(new LispTypeError(
                        $"SET-PPRINT-DISPATCH: priority must be a real number, got {prio}", prio, Startup.Sym("REAL")))
                };
            }
            var table = (args.Length >= 4 && args[3] is not Nil)
                ? args[3] as LispPprintDispatchTable
                    ?? throw new LispErrorException(new LispTypeError("SET-PPRINT-DISPATCH: invalid table", args[3]))
                : DynamicBindings.Get(PrintSyms.PprintDispatch) as LispPprintDispatchTable;
            // A malformed type specifier is refused here. Accepted, it made every later
            // print of anything fail the same way, and that failure itself printed
            // the specifier through the same table until the stack ran out.
            // A well-formed name nobody has defined yet is accepted: the type may
            // be defined after the entry is.
            bool wellFormed = typeSpec is Symbol || typeSpec is Nil || typeSpec is T || typeSpec is LispClass;
            if (typeSpec is Cons tc && tc.Car is Symbol)
            {
                LispObject tail = tc.Cdr;
                while (tail is Cons tcc) tail = tcc.Cdr;
                wellFormed = tail is Nil;
            }
            if (!wellFormed)
                throw new LispErrorException(new LispTypeError(
                    "SET-PPRINT-DISPATCH: invalid type specifier", typeSpec, Startup.Sym("TYPE-SPECIFIER")));
            if (table != null)
            {
                var key = Runtime.TypeSpecKey(typeSpec);
                if (func is Nil)
                {
                    table.Entries.Remove(key);
                    // The standard entry for a list headed by these operators goes too.
                    if (table.Standard && typeSpec is Cons rc && rc.Car is Symbol { Name: "CONS" }
                        && rc.Cdr is Cons rcc && rcc.Cdr is Nil)
                        CollectHeadSymbols(rcc.Car, table.RemovedHeads);
                }
                else
                    table.Entries[key] = (typeSpec, func, priority);
            }
            return Nil.Instance;
        }, "SET-PPRINT-DISPATCH", -1));
        // PPRINT-EXIT-IF-LIST-EXHAUSTED: must be called inside pprint-logical-block
        Emitter.CilAssembler.RegisterFunction("PPRINT-EXIT-IF-LIST-EXHAUSTED", new LispFunction(args => {
            throw new LispErrorException(new LispError("PPRINT-EXIT-IF-LIST-EXHAUSTED: must be called inside PPRINT-LOGICAL-BLOCK"));
        }, "PPRINT-EXIT-IF-LIST-EXHAUSTED", -1).WithArgCount(0, 0));
        // PPRINT-POP: must be called inside pprint-logical-block
        Emitter.CilAssembler.RegisterFunction("PPRINT-POP", new LispFunction(args => {
            throw new LispErrorException(new LispError("PPRINT-POP: must be called inside PPRINT-LOGICAL-BLOCK"));
        }, "PPRINT-POP", -1).WithArgCount(0, 0));

        // PRINT-OBJECT: the standard GF for printing
        if (PrintObjectSymbol.Function == null) {
            var fn = new LispFunction(args => {
                if (args.Length < 2) throw new LispErrorException(new LispProgramError("PRINT-OBJECT: requires 2 arguments"));
                var writer = Runtime.GetOutputWriter(args[1]);
                var potext = Runtime.FormatTopBody(args[0], true);
                writer.Write(potext);
                writer.Flush();
                Runtime.NoteWritten(args[1], potext);
                return args[0];
            }, "PRINT-OBJECT", -1);
            Emitter.CilAssembler.RegisterFunction("PRINT-OBJECT", fn);
            PrintObjectSymbol.Function = fn;
        }
    }

}

public static partial class Runtime
{
    /// <summary>The value of a printer keyword of WRITE: :CASE is one of :UPCASE :DOWNCASE
    /// :CAPITALIZE; :LEVEL :LENGTH :LINES :MISER-WIDTH :RIGHT-MARGIN are NIL or a non-negative
    /// integer. Others are left to the variable they bind.</summary>
    internal static void CheckWriteKeywordValue(string keyword, LispObject value)
    {
        switch (keyword)
        {
            case "CASE":
                if (value is Symbol { Name: "UPCASE" or "DOWNCASE" or "CAPITALIZE" } cs
                    && ReferenceEquals(cs.HomePackage, Startup.KeywordPkg))
                    return;
                throw new LispErrorException(new LispTypeError(
                    "WRITE: :CASE must be :UPCASE, :DOWNCASE or :CAPITALIZE", value,
                    Startup.Sym("PRINT-CASE-TYPE")));
            case "BASE":
                if (value is Fixnum { Value: >= 2 and <= 36 }) return;
                throw new LispErrorException(new LispTypeError(
                    "WRITE: :BASE must be an integer from 2 to 36", value,
                    Runtime.List(Startup.Sym("INTEGER"), Fixnum.Make(2), Fixnum.Make(36))));
            case "LEVEL":
            case "LENGTH":
            case "LINES":
            case "MISER-WIDTH":
            case "RIGHT-MARGIN":
                if (value is Nil || value is Fixnum { Value: >= 0 } || value is Bignum { Value.Sign: >= 0 })
                    return;
                throw new LispErrorException(new LispTypeError(
                    $"WRITE: :{keyword} must be NIL or a non-negative integer", value,
                    Startup.Sym("UNSIGNED-BYTE")));
        }
    }
}

/// <summary>The printer's control variables, looked up once: Startup.Sym is a lookup by name, and these
/// are read for every object printed (and the lookups that remain in the printer's own fields are
/// the same symbols).</summary>
internal static class PrintSyms
{
    internal static readonly Symbol Pretty = Startup.Sym("*PRINT-PRETTY*");
    internal static readonly Symbol Escape = Startup.Sym("*PRINT-ESCAPE*");
    internal static readonly Symbol Radix = Startup.Sym("*PRINT-RADIX*");
    internal static readonly Symbol PprintDispatch = Startup.Sym("*PRINT-PPRINT-DISPATCH*");
    internal static readonly Symbol Readably = Startup.Sym("*PRINT-READABLY*");
    internal static readonly Symbol Level = Startup.Sym("*PRINT-LEVEL*");
    internal static readonly Symbol Length = Startup.Sym("*PRINT-LENGTH*");
    internal static readonly Symbol Base = Startup.Sym("*PRINT-BASE*");
    internal static readonly Symbol Circle = Startup.Sym("*PRINT-CIRCLE*");
    internal static readonly Symbol Gensym = Startup.Sym("*PRINT-GENSYM*");
    internal static readonly Symbol Array = Startup.Sym("*PRINT-ARRAY*");
    internal static readonly Symbol Case = Startup.Sym("*PRINT-CASE*");
    internal static readonly Symbol RightMargin = Startup.Sym("*PRINT-RIGHT-MARGIN*");
    internal static readonly Symbol MiserWidth = Startup.Sym("*PRINT-MISER-WIDTH*");
    internal static readonly Symbol Lines = Startup.Sym("*PRINT-LINES*");
}

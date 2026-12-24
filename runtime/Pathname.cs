namespace DotCL;

public class LispPathname : LispObject
{
    public LispObject? Host { get; }
    public LispObject? Device { get; }
    public LispObject? DirectoryComponent { get; }
    public LispObject? NameComponent { get; }
    public LispObject? TypeComponent { get; }
    public LispObject? Version { get; }

    public LispPathname(LispObject? host, LispObject? device, LispObject? directory,
                        LispObject? name, LispObject? type, LispObject? version)
    {
        Host = host;
        Device = device;
        DirectoryComponent = directory;
        NameComponent = name;
        TypeComponent = type;
        Version = version;
    }

    /// <summary>
    /// Helper to get the string value from a component that may be LispString, Symbol(:WILD), or null/Nil.
    /// Returns null if not a LispString.
    /// </summary>
    private static string? StringValue(LispObject? component)
    {
        if (component is LispString ls) return ls.Value;
        return null;
    }

    /// <summary>
    /// Helper to check if a component represents :WILD
    /// </summary>
    private static bool IsWild(LispObject? component)
    {
        return component is Symbol s && s.Name == "WILD";
    }

    /// <summary>Expand a leading ~ / ~/ (and ~\ on Windows) to the user home
    /// directory (shell/SBCL convention). No-op otherwise. Shared by FromString
    /// and Runtime.ResolvePhysicalPath so LOAD/OPEN/PROBE-FILE with a "~/..."
    /// STRING expand too, not only (pathname "~/...") (#19).</summary>
    internal static string ExpandHome(string path)
    {
        if (path != "~" && !path.StartsWith("~/", System.StringComparison.Ordinal) && !path.StartsWith("~\\", System.StringComparison.Ordinal))
            return path;
        var home = Environment.GetFolderPath(Environment.SpecialFolder.UserProfile);
        if (string.IsNullOrEmpty(home))
            home = Environment.GetEnvironmentVariable("HOME") ?? "/";
        return home.Replace('\\', '/') + path[1..].Replace('\\', '/');
    }

    // Quoting in a name, type or directory piece (not on Windows, where \ separates directories):
    // a backslash before * ? [ makes that character literal. The piece keeps the backslash
    // (it is the SBCL namestring syntax); the file system sees the character alone.
    // A backslash before a . is the way a dot that belongs to the name or type is spelled in a namestring
    // where a plain dot would split name from type. The component itself holds the plain dot.
    internal static bool IsQuotable(char c) => c == '*' || c == '?' || c == '[' || c == '.';

    /// <summary>True when S holds a * or ? that is not quoted.</summary>
    internal static bool HasWildChar(string s)
    {
        // On Windows a backslash separates directories: "dir\*\f" has a wild piece.
        bool quoting = !Compat.IsWindows();
        for (int i = 0; i < s.Length; i++)
        {
            if (quoting && s[i] == '\\' && i + 1 < s.Length && IsQuotable(s[i + 1])) { i++; continue; }
            if (s[i] == '*' || s[i] == '?') return true;
        }
        return false;
    }

    /// <summary>S as a literal string for a pathname piece: * ? [ are quoted.</summary>
    internal static string QuoteLiteral(string s)
    {
        if (Compat.IsWindows()) return s;
        var sb = new System.Text.StringBuilder();
        foreach (var c in s)
        {
            if (c is '*' or '?' or '[') sb.Append('\\');
            sb.Append(c);
        }
        return sb.ToString();
    }

    /// <summary>A piece of a namestring with the backslash of each quoted dot removed.</summary>
    private static string UnquoteDots(string s)
        => Compat.IsWindows() || s.IndexOf("\\.", StringComparison.Ordinal) < 0 ? s : s.Replace("\\.", ".");

    /// <summary>A name or type string as a namestring spells it: its dots quoted, except the first character
    /// of a name (a dotfile), so that the piece reads back as it is.</summary>
    private static string QuoteDots(string s, int from)
    {
        if (Compat.IsWindows() || s.IndexOf('.', from) < 0) return s;
        var sb = new System.Text.StringBuilder(s.Length + 2);
        for (int i = 0; i < s.Length; i++)
        {
            if (s[i] == '.' && i >= from && !(i > 0 && s[i - 1] == '\\')) sb.Append('\\');
            sb.Append(s[i]);
        }
        return sb.ToString();
    }

    /// <summary>The file-system spelling of a namestring: the quoting backslashes removed.</summary>
    internal static string UnquoteForFileSystem(string s)
    {
        if (Compat.IsWindows() || s.IndexOf('\\') < 0) return s;
        var sb = new System.Text.StringBuilder(s.Length);
        for (int i = 0; i < s.Length; i++)
        {
            if (s[i] == '\\' && i + 1 < s.Length && IsQuotable(s[i + 1])) continue;
            sb.Append(s[i]);
        }
        return sb.ToString();
    }

    // Each backslash becomes a slash unless it quotes * ? [ . Hand-written because a
    // Regex here costs construction and generic JIT on every start.
    private static string BackslashToSlashUnlessQuoting(string path)
    {
        if (path.IndexOf('\\') < 0) return path;
        var chars = path.ToCharArray();
        for (int i = 0; i < chars.Length; i++)
        {
            if (chars[i] != '\\') continue;
            if (i + 1 < chars.Length && chars[i + 1] is '*' or '?' or '[' or '.') continue;
            chars[i] = '/';
        }
        return new string(chars);
    }

    public static LispPathname FromString(string path)
    {
        // Normalize path separators. Off Windows a backslash that quotes * ? [ stays.
        path = Compat.IsWindows()
            ? path.Replace('\\', '/')
            : BackslashToSlashUnlessQuoting(path);

        // Expand leading ~ to user home directory (shell convention)
        path = ExpandHome(path);

        LispObject? device = null;
        LispObject? host = null;
        LispObject? directory = null;
        LispObject? name = null;
        LispObject? type = null;

        // UNC path: "\\server\share\..." becomes "//server/share/..." after the
        // separator normalization above. Capture the server as the host so it
        // round-trips; otherwise the leading "//" is dropped by the
        // RemoveEmptyEntries split below and the path resolves to a bogus local
        // "\server\share\..." (directory returns nothing, probe-file is NIL). The
        // share remains the first absolute directory component.
        if (path.StartsWith("//", System.StringComparison.Ordinal) && path.Length > 2 && path[2] != '/')
        {
            int s = path.IndexOf('/', 2);
            if (s > 2) { host = new LispString(path[2..s]); path = path[s..]; }
            else { host = new LispString(path[2..]); path = "/"; }
        }

        // Extract drive letter on Windows (e.g., "C:")
        // A drive is a letter and a colon followed by a separator or nothing ("C:/x", "C:"), and on
        // Windows also drive-relative "C:foo"; elsewhere "a:b" is a name that holds a colon.
        if (path.Length >= 2 && path[1] == ':' && char.IsLetter(path[0])
            && (path.Length == 2 || path[2] == '/' || Compat.IsWindows()))
        {
            device = new LispString(path[0].ToString().ToUpperInvariant());
            path = path[2..];
        }

        // Split directory and filename
        int lastSlash = path.LastIndexOf('/');
        string dirPart = "";
        string filePart;
        if (lastSlash >= 0)
        {
            dirPart = path[..(lastSlash + 1)];
            filePart = path[(lastSlash + 1)..];
        }
        else
        {
            filePart = path;
        }

        // Parse directory
        if (!string.IsNullOrEmpty(dirPart))
        {
            var dirs = new List<LispObject>();
            bool absolute = dirPart.StartsWith('/');
            dirs.Add(absolute ? Startup.Keyword("ABSOLUTE") : Startup.Keyword("RELATIVE"));

            var parts = dirPart.Split('/', StringSplitOptions.RemoveEmptyEntries);
            foreach (var part in parts)
            {
                if (part == "..") dirs.Add(Startup.Keyword("UP"));
                else if (part == "**") dirs.Add(Startup.Keyword("WILD-INFERIORS"));
                else if (part == "*") dirs.Add(Startup.Keyword("WILD"));
                else dirs.Add(new LispString(part));
            }
            directory = Runtime.List(dirs.ToArray());
        }

        // Parse filename
        if (!string.IsNullOrEmpty(filePart))
        {
            // The last dot that is not quoted (a\.b) splits name from type; a quoted dot is part of the piece.
            int dotPos = filePart.LastIndexOf('.');
            while (dotPos > 0 && !Compat.IsWindows() && filePart[dotPos - 1] == '\\') dotPos = filePart.LastIndexOf('.', dotPos - 1);
            if (dotPos > 0)
            {
                string namePart = UnquoteDots(filePart[..dotPos]);
                string typePart = UnquoteDots(filePart[(dotPos + 1)..]);
                name = namePart == "*" ? (LispObject)Startup.Keyword("WILD") : new LispString(namePart);
                type = typePart == "*" ? (LispObject)Startup.Keyword("WILD") : new LispString(typePart);
            }
            else if (dotPos == 0)
            {
                // Dotfile like ".gitignore"
                name = new LispString(UnquoteDots(filePart));
            }
            else
            {
                name = filePart == "*" ? (LispObject)Startup.Keyword("WILD") : new LispString(UnquoteDots(filePart));
            }
        }

        return new LispPathname(host, device, directory, name, type, null);
    }

    /// <summary>Reconstruct a pathname from its namestring but with an explicit
    /// VERSION component. A namestring carries no version syntax, so a plain
    /// FromString round-trip drops the version (e.g. :NEWEST -> nil). The FASL
    /// serializer uses this to preserve the version of a literal pathname embedded
    /// via #. (ANSI COMPILE-FILE.16: *compile-file-pathname* has version :newest).</summary>
    public static LispPathname FromStringWithVersion(string path, LispObject? version)
    {
        var p = FromString(path);
        return new LispPathname(p.Host, p.Device, p.DirectoryComponent,
                                p.NameComponent, p.TypeComponent, version);
    }

    public virtual string ToNamestring() => Spell(false);

    /// <summary>The namestring with the dots of a typeless name and of a type quoted (a\.b), so that it reads
    /// back as this pathname. For data that is read again; NAMESTRING itself gives the plain spelling, which
    /// is what .NET and other programs take.</summary>
    internal virtual string ToReadBackNamestring() => Spell(true);

    private string Spell(bool quoteDots)
    {
        var sb = new System.Text.StringBuilder();

        // UNC host (set by FromString for \\server\share\... paths): emit the
        // "//server" prefix so the absolute directory below yields
        // "//server/share/..." (which Path.GetFullPath resolves back to UNC).
        if (Host is LispString uncHost)
            sb.Append("//").Append(uncHost.Value);

        var deviceStr = StringValue(Device);
        if (deviceStr != null)
            sb.Append($"{deviceStr}:");

        if (DirectoryComponent is Cons dirList)
        {
            var cur = (LispObject)dirList;
            bool first = true;
            while (cur is Cons c)
            {
                if (first)
                {
                    first = false;
                    if (c.Car is Symbol sym && sym.Name == "ABSOLUTE")
                    {
                        sb.Append('/');
                        cur = c.Cdr;
                        continue;
                    }
                    else if (c.Car is Symbol sym2 && sym2.Name == "RELATIVE")
                    {
                        cur = c.Cdr;
                        continue;
                    }
                }
                // :BACK left in a directory (one MergeDirectories could not
                // fold, or one made with MAKE-PATHNAME) names the parent on a
                // POSIX file system just as :UP does.  Dropping it made
                // (truename #P"/a/b/..") -- directory (:absolute "a" "b" :back)
                // -- answer /a/b/.
                if (c.Car is Symbol upSym && (upSym.Name == "UP" || upSym.Name == "BACK"))
                    sb.Append("../");
                else if (c.Car is Symbol wildSym && wildSym.Name == "WILD")
                    sb.Append("*/");
                else if (c.Car is Symbol wildInfSym && wildInfSym.Name == "WILD-INFERIORS")
                    sb.Append("**/");
                else if (c.Car is LispString ds)
                    sb.Append($"{ds.Value}/");
                cur = c.Cdr;
            }
        }

        if (NameComponent != null && NameComponent is not Nil)
        {
            if (IsWild(NameComponent))
                sb.Append('*');
            else if (NameComponent is LispString nameStr)
            {
                // With no type, a dot in the name would read back as the start of a type: quote it.
                bool hasType = TypeComponent != null && TypeComponent is not Nil && TypeComponent is not Symbol { Name: "UNSPECIFIC" };
                sb.Append(!quoteDots || hasType || nameStr.Value == "." ? nameStr.Value : QuoteDots(nameStr.Value, 1));
            }
        }
        if (TypeComponent != null && TypeComponent is not Nil)
        {
            if (IsWild(TypeComponent))
                sb.Append(".*");
            else if (TypeComponent is LispString typeStr)
                sb.Append('.').Append(quoteDots ? QuoteDots(typeStr.Value, 0) : typeStr.Value);
        }

        return sb.ToString();
    }

    public virtual LispPathname MergeWith(LispPathname defaults)
    {
        return new LispPathname(
            Host ?? defaults.Host,
            Device ?? defaults.Device,
            MergeDirectories(DirectoryComponent, defaults.DirectoryComponent),
            NameComponent ?? defaults.NameComponent,
            TypeComponent ?? defaults.TypeComponent,
            Version ?? defaults.Version
        );
    }

    protected static LispObject? MergeDirectories(LispObject? dir, LispObject? defaultDir)
    {
        if (dir == null) return defaultDir;
        if (defaultDir == null) return dir;

        // Check if dir is (:relative ...) and defaultDir is (:absolute ...)
        if (dir is Cons dirCons && defaultDir is Cons defCons)
        {
            var dirType = dirCons.Car as Symbol;
            var defType = defCons.Car as Symbol;

            if (dirType != null && dirType.Name == "RELATIVE"
                && defType != null && (defType.Name == "ABSOLUTE" || defType.Name == "RELATIVE"))
            {
                // Append relative components to default directory
                // Result: (:absolute/relative ...default-parts... ...relative-parts...)
                var result = new List<LispObject>();
                // Copy all from default (including :absolute/:relative)
                LispObject cur = defCons;
                while (cur is Cons c)
                {
                    result.Add(c.Car);
                    cur = c.Cdr;
                }
                // Append relative parts (skip :relative keyword).  CLHS
                // MERGE-PATHNAMES: a :BACK that follows a directory name is
                // removed together with that name, so (:relative :back)
                // merged into (:absolute "a" "b") is (:absolute "a").  :UP
                // stays: it is syntactic, and the file system resolves it.
                cur = dirCons.Cdr;
                while (cur is Cons c)
                {
                    if (c.Car is Symbol backSym && backSym.Name == "BACK"
                        && result.Count > 1 && result[^1] is LispString)
                        result.RemoveAt(result.Count - 1);
                    else
                        result.Add(c.Car);
                    cur = c.Cdr;
                }
                return Runtime.List(result.ToArray());
            }
        }

        // Otherwise just use the pathname's own directory
        return dir;
    }

    public override string ToString() => $"#P\"{ToNamestring()}\"";
}

/// <summary>
/// Logical pathname: a pathname with a Host that maps to logical-pathname-translations.
/// CLHS 19.3: Logical pathnames use uppercase, semicolons as directory separators.
/// </summary>
public class LispLogicalPathname : LispPathname
{
    public LispLogicalPathname(LispObject? host, LispObject? device, LispObject? directory,
                               LispObject? name, LispObject? type, LispObject? version)
        : base(host, device, directory, name, type, version) { }

    /// <summary>
    /// Parse a logical pathname string like "HOST:dir;name.type.version"
    /// </summary>
    public static LispLogicalPathname FromLogicalString(string input)
    {
        string host = "";
        string rest = input;

        int colonPos = input.IndexOf(':');
        if (colonPos >= 0)
        {
            host = input[..colonPos].ToUpperInvariant();
            rest = input[(colonPos + 1)..];
        }

        // Split by semicolons for directories
        LispObject? directory = null;
        LispObject? name = null;
        LispObject? type = null;
        LispObject? version = null;

        var semiParts = rest.Split(';');
        string filePart = semiParts[^1];

        // CLHS 19.3.1: a logical directory is relative only when the namestring carries
        // a relative-directory-marker (a leading semicolon); otherwise it is absolute,
        // even when no directory component follows. So "HOST:NAME" has directory
        // (:ABSOLUTE), not nil. That matters beyond the accessor: a nil directory makes
        // MERGE-PATHNAMES splice the physical defaults' directory into the logical
        // pathname, after which no translation rule matches it.
        bool relative = rest.StartsWith(';');
        var dirs = new List<LispObject> { Startup.Keyword(relative ? "RELATIVE" : "ABSOLUTE") };
        for (int i = relative ? 1 : 0; i < semiParts.Length - 1; i++)
        {
            var d = semiParts[i].ToUpperInvariant();
            if (d == "**") dirs.Add(Startup.Keyword("WILD-INFERIORS"));
            else if (d == "*") dirs.Add(Startup.Keyword("WILD"));
            else if (d.Length > 0) dirs.Add(new LispString(d));
        }
        directory = Runtime.List(dirs.ToArray());

        // Parse name.type.version
        if (!string.IsNullOrEmpty(filePart))
        {
            filePart = filePart.ToUpperInvariant();
            var dotParts = filePart.Split('.');
            if (dotParts.Length >= 1 && dotParts[0].Length > 0)
                name = dotParts[0] == "*" ? (LispObject)Startup.Keyword("WILD") : new LispString(dotParts[0]);
            if (dotParts.Length >= 2 && dotParts[1].Length > 0)
                type = dotParts[1] == "*" ? (LispObject)Startup.Keyword("WILD") : new LispString(dotParts[1]);
            if (dotParts.Length >= 3 && dotParts[2].Length > 0)
            {
                if (dotParts[2] == "*") version = Startup.Keyword("WILD");
                else if (dotParts[2] == "NEWEST") version = Startup.Keyword("NEWEST");
                else if (int.TryParse(dotParts[2], System.Globalization.NumberStyles.Integer, System.Globalization.CultureInfo.InvariantCulture, out int v)) version = Fixnum.Make(v);
            }
        }

        return new LispLogicalPathname(
            string.IsNullOrEmpty(host) ? null : new LispString(host),
            null, directory, name, type, version);
    }

    internal override string ToReadBackNamestring() => ToNamestring();

    public override string ToNamestring()
    {
        var sb = new System.Text.StringBuilder();
        if (Host is LispString hs)
        {
            sb.Append(hs.Value);
            sb.Append(':');
        }
        // Directory with semicolons
        if (DirectoryComponent is Cons dirList)
        {
            var cur = (LispObject)dirList;
            bool first = true;
            while (cur is Cons c)
            {
                if (first)
                {
                    first = false;
                    // A relative logical directory is written with a leading semicolon;
                    // an absolute one carries no marker (CLHS 19.3.1). Without this the
                    // namestring of a relative logical pathname reads back as absolute.
                    if (c.Car is Symbol relSym && relSym.Name == "RELATIVE")
                        sb.Append(';');
                    cur = c.Cdr;
                    continue;
                }
                if (c.Car is Symbol ws && ws.Name == "WILD-INFERIORS")
                    sb.Append("**;");
                else if (c.Car is Symbol w && w.Name == "WILD")
                    sb.Append("*;");
                else if (c.Car is LispString ds)
                    sb.Append($"{ds.Value};");
                cur = c.Cdr;
            }
        }
        if (NameComponent is Symbol ns && ns.Name == "WILD")
            sb.Append('*');
        else if (NameComponent is LispString nameStr)
            sb.Append(nameStr.Value);
        if (TypeComponent != null && TypeComponent is not Nil)
        {
            sb.Append('.');
            if (TypeComponent is Symbol ts && ts.Name == "WILD")
                sb.Append('*');
            else if (TypeComponent is LispString typeStr)
                sb.Append(typeStr.Value);
        }
        // Logical namestring syntax is name.type.version, so a version cannot be written
        // without a type. MERGE-PATHNAMES leaves :newest on a typeless pathname; printing
        // it anyway would produce "NAME.NEWEST", which reads back with type "NEWEST".
        if (Version != null && Version is not Nil && TypeComponent != null && TypeComponent is not Nil)
        {
            sb.Append('.');
            if (Version is Symbol vs) sb.Append(vs.Name == "WILD" ? "*" : vs.Name);
            else sb.Append(Version);
        }
        return sb.ToString();
    }

    public override string ToString() => $"#P\"{ToNamestring()}\"";

    public override LispPathname MergeWith(LispPathname defaults)
    {
        // Host, device and directory live in the logical host's namespace, so they are
        // only taken from defaults that are themselves logical. Merging against
        // *default-pathname-defaults*, which is physical, would otherwise give the
        // result a drive letter and the current directory, and
        // TRANSLATE-LOGICAL-PATHNAME would find no rule that matches it. Name, type and
        // version are plain components and merge as usual.
        bool logicalDefaults = defaults is LispLogicalPathname;
        return new LispLogicalPathname(
            Host ?? (logicalDefaults ? defaults.Host : null),
            Device ?? (logicalDefaults ? defaults.Device : null),
            logicalDefaults
                ? MergeDirectories(DirectoryComponent, defaults.DirectoryComponent)
                : DirectoryComponent,
            NameComponent ?? defaults.NameComponent,
            TypeComponent ?? defaults.TypeComponent,
            Version ?? defaults.Version
        );
    }
}

namespace DotCL;

public static partial class Runtime
{
    // --- Package operations ---

    public static LispObject MakePackage(LispObject name)
    {
        string pkgName = AsStringDesignator(name, "MAKE-PACKAGE");
        var existing = Package.FindPackage(pkgName);
        if (existing != null) return existing;
        return new Package(pkgName);
    }

    public static LispObject PackageUse(LispObject pkg, LispObject usePkg)
    {
        var p = ResolvePackage(pkg, "USE-PACKAGE");
        var up = ResolvePackage(usePkg, "USE-PACKAGE");
        p.UsePackage(up);
        return T.Instance;
    }

    public static LispObject PackageExport(LispObject pkg, LispObject sym)
    {
        var p = ResolvePackage(pkg, "EXPORT");
        var s = ResolveSymbol(sym, "EXPORT");
        p.Export(s);
        return T.Instance;
    }

    public static LispObject PackageExternalSymbolsList(LispObject pkg)
        => ResolvePackage(pkg, "DO-EXTERNAL-SYMBOLS").ConsExternalOnto(Nil.Instance, null);

    public static LispObject PackageAllSymbolsList(LispObject pkg)
    {
        var p = ResolvePackage(pkg, "DO-SYMBOLS");
        LispObject result = Nil.Instance;
        result = p.ConsExternalOnto(result, null);
        result = p.ConsInternalOnto(result);
        foreach (var used in p.UseList)
            // Inherited only if no symbol of that name is present in P itself.
            result = p.ConsInheritedOnto(result, used);
        return result;
    }

    public static LispObject CollectPackageIteratorEntries(LispObject pkgListForm, LispObject symTypes)
    {
        // Resolve package list: single designator or list of designators
        var packages = new List<Package>();
        if (pkgListForm is Cons || pkgListForm is Nil)
        {
            // It's a list of package designators
            var cur = pkgListForm;
            while (cur is Cons c)
            {
                packages.Add(ResolvePackage(c.Car, "WITH-PACKAGE-ITERATOR"));
                cur = c.Cdr;
            }
        }
        else
        {
            // Single package designator
            packages.Add(ResolvePackage(pkgListForm, "WITH-PACKAGE-ITERATOR"));
        }

        // Parse symbol types into flags
        bool wantInternal = false, wantExternal = false, wantInherited = false;
        var cur2 = symTypes;
        while (cur2 is Cons c2)
        {
            if (c2.Car is not Symbol s)
                throw new LispErrorException(new LispProgramError(
                    $"WITH-PACKAGE-ITERATOR: {c2.Car} is not a symbol type"));
            switch (s.Name)
            {
                case "INTERNAL": wantInternal = true; break;
                case "EXTERNAL": wantExternal = true; break;
                case "INHERITED": wantInherited = true; break;
                default:
                    throw new LispErrorException(new LispProgramError(
                        $"WITH-PACKAGE-ITERATOR: unknown symbol type {s.Name}"));
            }
            cur2 = c2.Cdr;
        }

        // Collect entries: each is (symbol accessibility package)
        var internalKw = Startup.Keyword("INTERNAL");
        var externalKw = Startup.Keyword("EXTERNAL");
        var inheritedKw = Startup.Keyword("INHERITED");

        LispObject result = Nil.Instance;
        foreach (var pkg in packages)
        {
            if (wantExternal)
            {
                foreach (var sym in pkg.ExternalSymbols)
                {
                    var entry = new Cons(CanonicalizeSymbol(sym), new Cons(externalKw, new Cons(pkg, Nil.Instance)));
                    result = new Cons(entry, result);
                }
            }
            if (wantInternal)
            {
                foreach (var sym in pkg.InternalSymbols)
                {
                    var entry = new Cons(CanonicalizeSymbol(sym), new Cons(internalKw, new Cons(pkg, Nil.Instance)));
                    result = new Cons(entry, result);
                }
            }
            if (wantInherited)
            {
                foreach (var used in pkg.UseList)
                {
                    foreach (var sym in used.ExternalSymbols)
                    {
                        // Only include if the symbol is actually inherited (not shadowed)
                        var (_, status) = pkg.FindSymbol(sym.Name);
                        if (status == SymbolStatus.Inherited)
                        {
                            var entry = new Cons(CanonicalizeSymbol(sym), new Cons(inheritedKw, new Cons(pkg, Nil.Instance)));
                            result = new Cons(entry, result);
                        }
                    }
                }
            }
        }
        return result;
    }

    private static Symbol ResolveSymbol(LispObject obj, string context)
    {
        if (obj is Symbol s) return s;
        if (obj is T) return Startup.T_SYM;
        if (obj is Nil) return Startup.Sym("NIL");
        throw new LispErrorException(new LispTypeError($"{context}: not a symbol", obj));
    }

    /// <summary>
    /// The value of *PACKAGE*, as a package. Everything that defaults a package
    /// argument to *PACKAGE* goes through here so that a bad value reports as a
    /// TYPE-ERROR naming the variable and the caller, rather than as whatever the
    /// .NET cast happens to say. The binding itself is not checked (SBCL declaims
    /// the variable's type and rejects the binding; doing that here would put a
    /// test on every dynamic bind), so this is where a NIL *PACKAGE* surfaces.
    /// </summary>
    internal static Package CurrentPackage(string context)
    {
        var v = DynamicBindings.Get(Startup.Sym("*PACKAGE*"));
        if (v is Package p) return p;
        throw new LispErrorException(new LispTypeError(
            $"{context}: *PACKAGE* is not a package: {v}", v, Startup.Sym("PACKAGE")));
    }

    /// <summary>The package a name designates: a local nickname of the current
    /// package first, then the global names. Every package designator given as
    /// a name resolves through here, so FIND-SYMBOL, INTERN and the rest see the
    /// same package FIND-PACKAGE and the reader do.</summary>
    internal static Package? FindPackageNamed(string name)
    {
        if (DynamicBindings.Get(Startup.Sym("*PACKAGE*")) is Package cur && cur.HasLocalNicknames)
        {
            var local = cur.FindLocalNickname(name);
            if (local != null) return local;
        }
        return Package.FindPackage(name);
    }

    private static Package ResolvePackage(LispObject pkg, string context)
    {
        if (pkg is Package pp) return pp;
        string name;
        if (pkg is LispString ls) name = ls.Value;
        else if (pkg is Symbol s) name = s.Name;
        else if (pkg is LispChar lc) name = lc.Value.ToString();
        else if (pkg is LispVector v && v.IsCharVector) name = v.ToCharString();
        else if (pkg is Nil) name = "NIL";
        else if (pkg is T) name = "T";
        else throw new LispErrorException(new LispTypeError(
            context + ": not a package designator", pkg,
            List(Startup.Sym("OR"), Startup.Sym("STRING"), Startup.Sym("SYMBOL"),
                 Startup.Sym("CHARACTER"), Startup.Sym("PACKAGE"))));
        var found = FindPackageNamed(name);
        if (found != null) return found;
        var err = new LispError($"{context}: no package named {name}");
        err.ConditionTypeName = "PACKAGE-ERROR";
        err.PackageRef = new LispString(name);
        throw new LispErrorException(err);
    }

    internal enum NameConflictChoice
    {
        KeepOld,
        TakeNew,
        ShadowingImport,
        DontImport,
        Continue,
        Resolve
    }

    internal readonly struct NameConflictResolution
    {
        public NameConflictChoice Choice { get; }
        public Symbol? Chosen { get; }

        public NameConflictResolution(NameConflictChoice choice, Symbol? chosen = null)
        {
            Choice = choice;
            Chosen = chosen;
        }
    }

    /// <summary>Signal a name conflict and answer the restart's choice.</summary>
    internal static NameConflictResolution SignalNameConflict(
        Package pkg, string function, Symbol newSymbol, Symbol oldSymbol,
        IReadOnlyList<Symbol> conflictSymbols,
        bool keepOld, bool takeNew, bool importChoices,
        bool resolve, bool continueRestart)
    {
        var restarts = new List<LispRestart>();
        LispRestart? keepOldRestart = null, takeNewRestart = null,
                     shadowingImportRestart = null, dontImportRestart = null,
                     resolveRestart = null, continueRestartObj = null;

        if (keepOld)
        {
            keepOldRestart = new LispRestart("KEEP-OLD", _ => Nil.Instance,
                description: $"Keep {oldSymbol} accessible in {pkg.Name} (shadowing {newSymbol}).");
            restarts.Add(keepOldRestart);
        }
        if (takeNew)
        {
            takeNewRestart = new LispRestart("TAKE-NEW", _ => Nil.Instance,
                description: $"Make {newSymbol} accessible in {pkg.Name} (uninterning or shadowing {oldSymbol}).");
            restarts.Add(takeNewRestart);
        }
        if (importChoices)
        {
            shadowingImportRestart = new LispRestart("SHADOWING-IMPORT-IT", _ => Nil.Instance,
                description: $"Shadowing-import {newSymbol}, uninterning {oldSymbol}.");
            dontImportRestart = new LispRestart("DONT-IMPORT-IT", _ => Nil.Instance,
                description: $"Don't import {newSymbol}, keeping {oldSymbol}.");
            restarts.Add(shadowingImportRestart);
            restarts.Add(dontImportRestart);
        }
        if (resolve)
        {
            resolveRestart = new LispRestart("RESOLVE-CONFLICT", _ => Nil.Instance,
                description: "Resolve conflict.");
            restarts.Add(resolveRestart);
        }
        if (continueRestart)
        {
            continueRestartObj = new LispRestart("CONTINUE", _ => Nil.Instance,
                description: $"Continue, resolving the conflict in favor of {newSymbol}.");
            restarts.Add(continueRestartObj);
        }

        LispObject symbolList = Nil.Instance;
        for (int i = conflictSymbols.Count - 1; i >= 0; i--)
            symbolList = new Cons(CanonicalValue(conflictSymbols[i]), symbolList);

        RestartClusterStack.PushCluster(restarts.ToArray());
        try
        {
            var condition = MakeConditionFromType(
                Startup.Sym("SIMPLE-PACKAGE-ERROR"),
                new LispObject[] {
                    Startup.Keyword("PACKAGE"), pkg,
                    Startup.Keyword("FORMAT-CONTROL"),
                    new LispString($"~A: ~A causes a name conflict in package ~A between the following symbols: ~A."),
                    Startup.Keyword("FORMAT-ARGUMENTS"),
                    new Cons(new LispString(function),
                        new Cons(CanonicalValue(newSymbol),
                            new Cons(pkg, new Cons(symbolList, Nil.Instance))))
                });
            ConditionSystem.Error(condition);
            return new NameConflictResolution(NameConflictChoice.Continue);
        }
        catch (RestartInvocationException rie)
        {
            if (keepOldRestart != null && ReferenceEquals(rie.Tag, keepOldRestart.Tag))
                return new NameConflictResolution(NameConflictChoice.KeepOld);
            if (takeNewRestart != null && ReferenceEquals(rie.Tag, takeNewRestart.Tag))
                return new NameConflictResolution(NameConflictChoice.TakeNew);
            if (shadowingImportRestart != null && ReferenceEquals(rie.Tag, shadowingImportRestart.Tag))
                return new NameConflictResolution(NameConflictChoice.ShadowingImport);
            if (dontImportRestart != null && ReferenceEquals(rie.Tag, dontImportRestart.Tag))
                return new NameConflictResolution(NameConflictChoice.DontImport);
            if (resolveRestart != null && ReferenceEquals(rie.Tag, resolveRestart.Tag))
            {
                var chosen = rie.Arguments.Length > 0 ? rie.Arguments[0] as Symbol : null;
                return new NameConflictResolution(NameConflictChoice.Resolve, chosen);
            }
            if (continueRestartObj != null && ReferenceEquals(rie.Tag, continueRestartObj.Tag))
                return new NameConflictResolution(NameConflictChoice.Continue);
            throw;
        }
        finally
        {
            RestartClusterStack.PopCluster();
        }
    }

    /// <summary>Resolve an IMPORT conflict in favor of CHOSEN (CLHS 11.1.1.2.5).</summary>
    internal static void ResolveImportConflict(Package pkg, Symbol chosen)
    {
        var (existing, status) = pkg.FindSymbol(chosen.Name);
        bool present = status is SymbolStatus.Internal or SymbolStatus.External;
        if (present)
        {
            if (!ReferenceEquals(existing, chosen))
                pkg.ShadowingImport(chosen);
        }
        else
        {
            pkg.ImportForce(chosen);
        }
    }

    /// <summary>Resolve a USE-PACKAGE or EXPORT conflict in favor of CHOSEN.</summary>
    internal static void ResolveUseExportConflict(Package pkg, Symbol chosen)
    {
        var (existing, status) = pkg.FindSymbol(chosen.Name);
        bool present = status is SymbolStatus.Internal or SymbolStatus.External;
        if (!present)
        {
            pkg.ShadowingImport(chosen);
            return;
        }
        if (ReferenceEquals(existing, chosen))
        {
            pkg.Shadow(chosen.Name);
            return;
        }
        if (ReferenceEquals(existing.HomePackage, pkg))
        {
            pkg.Unintern(existing);
            return;
        }
        pkg.ShadowingImport(chosen);
    }

    public static LispObject PackageImport(LispObject pkg, LispObject sym)
    {
        var p = ResolvePackage(pkg, "IMPORT");
        var s = ResolveSymbol(sym, "IMPORT");

        while (true)
        {
            var (existing, status) = p.FindSymbol(s.Name);
            if (status == SymbolStatus.None || ReferenceEquals(existing, s))
            {
                p.Import(s);
                return T.Instance;
            }

            var result = SignalNameConflict(
                p, "IMPORT", s, existing,
                new[] { s, existing },
                keepOld: false, takeNew: false, importChoices: true,
                resolve: true, continueRestart: true);
            switch (result.Choice)
            {
                case NameConflictChoice.DontImport:
                    return T.Instance;
                case NameConflictChoice.ShadowingImport:
                    p.ShadowingImport(s);
                    return T.Instance;
                case NameConflictChoice.Continue:
                    if (status is SymbolStatus.Internal or SymbolStatus.External)
                        p.Unintern(existing);
                    p.ImportForce(s);
                    return T.Instance;
                case NameConflictChoice.Resolve:
                    ResolveImportConflict(p, result.Chosen ?? s);
                    return T.Instance;
                default:
                    // Only the import choices above can be returned for IMPORT.
                    break;
            }
        }
    }

    public static LispObject PackageShadow(LispObject pkg, LispObject name)
    {
        var p = ResolvePackage(pkg, "SHADOW");
        string n = ToStringDesignator(name);
        p.Shadow(n);
        return T.Instance;
    }

    public static LispObject PackageNickname(LispObject pkg, LispObject nickname)
    {
        if (pkg is not Package p)
            throw new LispErrorException(new LispTypeError("not a package", pkg));
        string n = ToStringDesignator(nickname);
        p.AddNickname(n);
        return T.Instance;
    }

    public static LispObject FindPackage(LispObject name)
    {
        if (name is Package pp) return pp;
        string pkgName;
        if (name is LispString ls) pkgName = ls.Value;
        else if (name is Symbol s) pkgName = s.Name;
        else if (name is Nil) pkgName = "NIL";
        else if (name is T) pkgName = "T";
        else if (name is LispChar lc) pkgName = lc.Value.ToString();
        else if (name is LispVector v && v.IsCharVector) pkgName = v.ToCharString();
        else throw new LispErrorException(new LispTypeError(
            "FIND-PACKAGE: not a package designator", name,
            List(Startup.Sym("OR"), Startup.Sym("STRING"), Startup.Sym("SYMBOL"),
                 Startup.Sym("CHARACTER"), Startup.Sym("PACKAGE"))));
        // Check local nicknames of *package* first (SBCL compat: find-package resolves local nicknames)
        return FindPackageNamed(pkgName) ?? (LispObject)Nil.Instance;
    }

    public static LispObject PackageErrorPackage(LispObject condition)
    {
        {
            // The PACKAGE slot, on the wrapper or on the bare instance.
            var v = ConditionSlot(condition, "PACKAGE");
            if (v is not Nil) return v;
        }
        if (condition is LispInstanceCondition lic && lic.PackageRef != null)
            return lic.PackageRef;
        if (condition is LispCondition lc && lc.PackageRef != null)
            return lc.PackageRef;
        return Nil.Instance;
    }

    public static LispObject FileErrorPathname(LispObject condition)
    {
        {
            // The PATHNAME slot, on the wrapper or on the bare instance (which is
            // what a PRINT-OBJECT method receives).
            var v = ConditionSlot(condition, "PATHNAME");
            if (v is not Nil) return v;
        }
        if (condition is LispInstanceCondition lic && lic.FileErrorPathnameRef != null)
            return lic.FileErrorPathnameRef;
        if (condition is LispCondition lc && lc.FileErrorPathnameRef != null)
            return lc.FileErrorPathnameRef;
        return Nil.Instance;
    }

    // Package lock enforcement (step 2).
    // Called from %SET-FDEFINITION and RegisterMacroFunction. Signals an error
    // if the symbol's home package is locked, the symbol is external, and
    // DOTCL:*PACKAGE-LOCKS-DISABLED* is nil.
    // Only external symbols are protected: internal symbols in locked packages
    // (e.g. newly interned symbols like "Lazy CONS" in CL) may be freely defined.
    // A package-level operation (UNINTERN, RENAME-PACKAGE) on a locked package.
    public static void CheckPackageNotLocked(Package pkg, string context)
    {
        if (!pkg.IsLocked) return;
        var disabledSym = Startup.SymInPkg("*PACKAGE-LOCKS-DISABLED*", "DOTCL");
        if (DynamicBindings.TryGet(disabledSym, out var disabled) && disabled is not Nil)
            return;
        var err = new LispError($"{context}: package {pkg.Name} is locked");
        err.ConditionTypeName = "PACKAGE-ERROR";
        err.PackageRef = new LispString(pkg.Name);
        throw new LispErrorException(err);
    }

    public static void CheckPackageLock(Symbol sym, string context)
    {
        var home = sym.HomePackage;
        if (home == null || !home.IsLocked) return;
        // Only block redefinition of symbols that are already exported.
        // Internal symbols in a locked package (e.g. freshly interned ones) are allowed.
        if (!home.IsExternalSymbol(sym.Name)) return;
        // Consult DOTCL:*PACKAGE-LOCKS-DISABLED*: without-package-locks binds this to T.
        var disabledSym = Startup.SymInPkg("*PACKAGE-LOCKS-DISABLED*", "DOTCL");
        if (DynamicBindings.TryGet(disabledSym, out var disabled) && disabled is not Nil)
            return;
        var err = new LispError(
            $"{context}: package {home.Name} is locked; cannot redefine {sym.Name}");
        err.ConditionTypeName = "PACKAGE-ERROR";
        err.PackageRef = new LispString(home.Name);
        throw new LispErrorException(err);
    }

    // Package lock API (DOTCL:LOCK-PACKAGE etc.): step 1: plumbing, no enforcement.
    public static LispObject LockPackage(LispObject pkg)
    {
        var p = ResolvePackage(pkg, "LOCK-PACKAGE");
        p.IsLocked = true;
        return T.Instance;
    }

    public static LispObject UnlockPackage(LispObject pkg)
    {
        var p = ResolvePackage(pkg, "UNLOCK-PACKAGE");
        p.IsLocked = false;
        return T.Instance;
    }

    public static LispObject PackageLockedP(LispObject pkg)
    {
        var p = ResolvePackage(pkg, "PACKAGE-LOCKED-P");
        return p.IsLocked ? T.Instance : Nil.Instance;
    }

    /// <summary>(OR STRING SYMBOL CHARACTER) - what a string designator may be,
    /// for the EXPECTED-TYPE of a type-error about one.</summary>
    private static LispObject StringDesignatorType()
        => List(Startup.Sym("OR"), Startup.Sym("STRING"), Startup.Sym("SYMBOL"),
                Startup.Sym("CHARACTER"));

    // Local nickname API (CDR 5 / SBCL package-local-nicknames)
    private static string LocalNicknameDesignator(LispObject nick, string context)
    {
        switch (nick)
        {
            case LispString ns: return ns.Value;
            case Symbol nsym: return nsym.Name;
            case LispChar nc: return nc.Value.ToString();
            case LispVector nv when nv.IsCharVector: return nv.ToCharString();
            default:
                throw new LispErrorException(new LispTypeError(
                    $"{context}: nickname must be a string designator",
                    nick, StringDesignatorType()));
        }
    }

    /// <summary>Signal a PACKAGE-ERROR with a CONTINUE restart. Returns true when
    /// CONTINUE was taken; any other way out unwinds past the caller.</summary>
    internal static bool PackageCerror(Package pkg, string restartDescription,
                                      string control, params LispObject[] formatArgs)
    {
        var restart = new LispRestart("CONTINUE", _ => Nil.Instance,
                                      description: restartDescription);
        RestartClusterStack.PushCluster(new[] { restart });
        try
        {
            LispObject argList = Nil.Instance;
            for (int i = formatArgs.Length - 1; i >= 0; i--)
                argList = new Cons(formatArgs[i], argList);
            var condition = MakeConditionFromType(
                Startup.Sym("SIMPLE-PACKAGE-ERROR"),
                new LispObject[] {
                    Startup.Keyword("PACKAGE"), pkg,
                    Startup.Keyword("FORMAT-CONTROL"), new LispString(control),
                    Startup.Keyword("FORMAT-ARGUMENTS"), argList
                });
            ConditionSystem.Error(condition);
            return false;
        }
        catch (RestartInvocationException rie) when (ReferenceEquals(rie.Tag, restart.Tag))
        {
            return true;
        }
        finally
        {
            RestartClusterStack.PopCluster();
        }
    }

    // Local nickname API (CDR 5 / SBCL package-local-nicknames)
    public static LispObject AddPackageLocalNickname(LispObject nick, LispObject actual, LispObject pkg)
    {
        const string ctx = "ADD-PACKAGE-LOCAL-NICKNAME";
        var nickname = LocalNicknameDesignator(nick, ctx);
        var targetPkg = ResolvePackage(pkg, ctx);
        // The actual package is named as TARGET would name it, so one of its
        // own local nicknames may be used.
        Package actualPkg;
        if (actual is Package ap) actualPkg = ap;
        else
        {
            var actualName = ToStringDesignator(actual);
            actualPkg = targetPkg.FindLocalNickname(actualName)
                        ?? ResolvePackage(actual, ctx);
        }
        var nickStr = new LispString(nickname);
        var actualName2 = new LispString(actualPkg.Name);
        if (nickname is "CL" or "COMMON-LISP" or "KEYWORD")
            PackageCerror(targetPkg, "Use it as a local nickname anyway.",
                "Attempt to use ~A as a package local nickname (for ~A).",
                nickStr, actualName2);
        if (nickname == targetPkg.Name)
            PackageCerror(targetPkg, "Use it as a local nickname anyway.",
                "Attempt to use ~A as a package local nickname (for ~A) in the package named globally ~A.",
                nickStr, actualName2, nickStr);
        if (targetPkg.Nicknames.Contains(nickname))
            PackageCerror(targetPkg, "Use it as a local nickname anyway.",
                "Attempt to use ~A as a package local nickname (for ~A) in the package nicknamed globally ~A.",
                nickStr, actualName2, nickStr);
        var existing = targetPkg.FindLocalNickname(nickname);
        if (existing != null)
        {
            if (!ReferenceEquals(existing, actualPkg))
                PackageCerror(targetPkg,
                    $"Keep {nickname} as a local nickname for {existing.Name}.",
                    "Cannot add ~A as a local nickname for ~A in ~A: already a nickname for ~A.",
                    nickStr, actualName2, new LispString(targetPkg.Name),
                    new LispString(existing.Name));
            return targetPkg;
        }
        targetPkg.AddLocalNickname(nickname, actualPkg);
        return targetPkg;
    }

    public static LispObject RemovePackageLocalNickname(LispObject nick, LispObject pkg)
    {
        var nickname = LocalNicknameDesignator(nick, "REMOVE-PACKAGE-LOCAL-NICKNAME");
        var targetPkg = ResolvePackage(pkg, "REMOVE-PACKAGE-LOCAL-NICKNAME");
        return targetPkg.RemoveLocalNickname(nickname) ? T.Instance : Nil.Instance;
    }

    public static LispObject PackageLocalNicknames(LispObject pkg)
    {
        var p = ResolvePackage(pkg, "PACKAGE-LOCAL-NICKNAMES");
        LispObject result = Nil.Instance;
        foreach (var (nick, actualPkg) in p.LocalNicknames)
        {
            var pair = new Cons(new LispString(nick), actualPkg);
            result = new Cons(pair, result);
        }
        return result;
    }

    /// <summary>CLHS-style package-locally-nicknamed-by-list: the packages that
    /// have a local nickname for the given package.</summary>
    public static LispObject PackageLocallyNicknamedByList(LispObject pkg)
    {
        var target = ResolvePackage(pkg, "PACKAGE-LOCALLY-NICKNAMED-BY-LIST");
        LispObject result = Nil.Instance;
        foreach (var p in Package.AllPackages)
        {
            foreach (var (_, actualPkg) in p.LocalNicknames)
            {
                if (ReferenceEquals(actualPkg, target)) { result = new Cons(p, result); break; }
            }
        }
        return result;
    }

    public static LispObject PackageName(LispObject pkg)
    {
        ValidatePackageDesignator(pkg, "PACKAGE-NAME");
        if (pkg is Package pp && pp.IsDeleted) return Nil.Instance;
        var p = ResolvePackage(pkg, "PACKAGE-NAME");
        if (p.IsDeleted) return Nil.Instance;
        return p.VisibleNameString;
    }

    public static LispObject InternMv(LispObject[] args) => MultipleValues.Boxed(InternSymbolV(args));
    public static LispObject InternPrimary(LispObject[] args) => MultipleValues.Alone(InternSymbolV(args));

    public static LispObject InternSymbolV(LispObject[] args)
    {
        if (args.Length < 1 || args.Length > 2) throw MakeProgramError("INTERN", 1, 2, args.Length);
        LispObject pkg = args.Length > 1 ? args[1] : CurrentPackage("INTERN");   // checks *PACKAGE*
        if (!(args[0] is LispString || args[0] is LispVector { IsCharVector: true }))
            throw new LispErrorException(new LispTypeError(
                "INTERN: not a string", args[0], Startup.Sym("STRING")));
        return InternSymbol(args[0], pkg);
    }

    private static LispObject InternDirect(LispObject name, LispObject? pkg)
    {
        pkg ??= CurrentPackage("INTERN");
        if (!(name is LispString || name is LispVector { IsCharVector: true }))
            throw new LispErrorException(new LispTypeError(
                "INTERN: not a string", name, Startup.Sym("STRING")));
        return InternSymbol(name, pkg);
    }

    public static LispObject Intern1(LispObject name) => MultipleValues.Boxed(InternDirect(name, null));
    public static LispObject Intern2(LispObject name, LispObject pkg) => MultipleValues.Boxed(InternDirect(name, pkg));
    public static LispObject Intern1Primary(LispObject name) => MultipleValues.PrimaryAlone(InternDirect(name, null));
    public static LispObject Intern2Primary(LispObject name, LispObject pkg) => MultipleValues.PrimaryAlone(InternDirect(name, pkg));
    /// <summary>INTERN at the tail of a body whose caller passed a value mode: the symbol alone for PRIMARY, both values published for a capture.</summary>
    public static LispObject Intern1Mode(LispObject name, int mode) =>
        MultipleValues.PairMode(InternDirect(name, null), mode);
    public static LispObject Intern2Mode(LispObject name, LispObject pkg, int mode) =>
        MultipleValues.PairMode(InternDirect(name, pkg), mode);
    public static LispObject Intern1Pair(LispObject name) => InternDirect(name, null);
    public static LispObject Intern2Pair(LispObject name, LispObject pkg) => InternDirect(name, pkg);

    public static LispObject InternSymbol(LispObject name, LispObject pkg)
    {
        string symName = name switch
        {
            LispString s => s.Value,
            Symbol nameSym => nameSym.Name,
            LispChar c => c.Value.ToString(),
            LispVector v when v.IsCharVector => v.ToCharString(),
            _ => name.ToString()
        };
        Package p;
        if (pkg is Package pp) p = pp;
        else if (pkg is LispString || pkg is Symbol || pkg is Nil || pkg is T || pkg is LispChar || (pkg is LispVector pv && pv.IsCharVector))
            // NIL is the string designator "NIL", not "the current package": the default
            // for an omitted argument is supplied by InternSymbolV.
            p = ResolvePackage(pkg, "INTERN");
        else throw new LispErrorException(new LispTypeError("INTERN: not a package designator", pkg,
            List(Startup.Sym("OR"), Startup.Sym("STRING"), Startup.Sym("SYMBOL"),
                 Startup.Sym("CHARACTER"), Startup.Sym("PACKAGE"))));

        var (resultSym, isNew) = p.Intern(symName);
        var canonical = CanonicalizeSymbol(resultSym);
        LispObject status;
        if (isNew)
        {
            status = Nil.Instance;
        }
        else
        {
            var (_, symStatus) = p.FindSymbol(symName);
            status = symStatus switch {
                SymbolStatus.External  => Startup.Keyword("EXTERNAL"),
                SymbolStatus.Inherited => Startup.Keyword("INHERITED"),
                _                      => Startup.Keyword("INTERNAL"),
            };
        }
        MultipleValues.SetPair(canonical, status);
        return canonical;
    }

    /// <summary>Map the CL package's NIL/T table entries to their canonical runtime
    /// objects. The reader yields Nil.Instance / T.Instance for the tokens NIL and T,
    /// but the package table stores plain Symbol entries; INTERN / FIND-SYMBOL
    /// returning the raw entries created a "second NIL" that EQ / NULL accept but
    /// the printer and list walkers (proper-list checks are `is Nil`) reject;
    /// e.g. SBCL's UNCROSS rebuilding a type spec via INTERN produced lists whose
    /// tail printed as ". NIL" and made MAPCAR signal "not a proper list".</summary>
    internal static LispObject CanonicalizeSymbol(Symbol sym) =>
        ReferenceEquals(sym, Startup.NIL_SYM) ? Nil.Instance :
        ReferenceEquals(sym, Startup.T_SYM) ? (LispObject)T.Instance : sym;

    /// <summary>CanonicalizeSymbol for a value of any type: the object a Lisp
    /// caller may see in place of OBJ.</summary>
    internal static LispObject CanonicalValue(LispObject obj) =>
        ReferenceEquals(obj, Startup.NIL_SYM) ? Nil.Instance :
        ReferenceEquals(obj, Startup.T_SYM) ? (LispObject)T.Instance : obj;

    // --- Package operations for UIOP ---

    private static string ToStringDesignator(LispObject obj)
    {
        return obj switch
        {
            LispString s => s.Value,
            Symbol sym => sym.Name,
            Package p => p.Name,
            LispChar c => c.Value.ToString(),
            LispVector v when v.IsCharVector => v.ToCharString(),
            Nil => "NIL",
            T => "T",
            _ => throw new LispErrorException(new LispTypeError($"not a string designator: {FormatObject(obj, true)}", obj, List(Startup.Sym("OR"), Startup.Sym("STRING"), Startup.Sym("SYMBOL"), Startup.Sym("CHARACTER"))))
        };
    }

    internal static string ToPackageName(LispObject obj) => ToStringDesignator(obj);

    public static LispObject MakePackageK(LispObject[] args)
    {
        // (make-package name &key nicknames use)
        if (args.Length == 0)
            throw new LispErrorException(new LispProgramError("MAKE-PACKAGE: missing name argument"));

        string name = ToStringDesignator(args[0]);

        // Validate keyword arguments
        int kwStart = 1;
        if ((args.Length - kwStart) % 2 != 0)
            throw new LispErrorException(new LispProgramError("MAKE-PACKAGE: odd number of keyword arguments"));

        // Check for :allow-other-keys first
        bool allowOtherKeys = false;
        for (int i = kwStart; i < args.Length; i += 2)
        {
            if (args[i] is Symbol ks && ks.Name == "ALLOW-OTHER-KEYS" && ks.HomePackage?.Name == "KEYWORD")
            {
                allowOtherKeys = !(args[i + 1] is Nil);
                break;
            }
        }

        // Validate all keys
        for (int i = kwStart; i < args.Length; i += 2)
        {
            if (args[i] is not Symbol kSym || kSym.HomePackage?.Name != "KEYWORD")
                throw new LispErrorException(new LispProgramError($"MAKE-PACKAGE: invalid keyword argument: {args[i]}"));
            string kName = kSym.Name;
            if (!allowOtherKeys && kName != "NICKNAMES" && kName != "USE" && kName != "ALLOW-OTHER-KEYS")
                throw new LispErrorException(new LispProgramError($"MAKE-PACKAGE: unrecognized keyword argument: :{kName}"));
        }

        // :NICKNAMES and :USE are lists (the first occurrence of each counts).
        bool listNick = false, listUse = false;
        for (int i = kwStart; i < args.Length; i += 2)
        {
            var kw = ((Symbol)args[i]).Name;
            if ((kw == "NICKNAMES" && !listNick) || (kw == "USE" && !listUse))
            {
                if (kw == "NICKNAMES") listNick = true; else listUse = true;
                var v = args[i + 1];
                var tail = v;
                while (tail is Cons tc) tail = tc.Cdr;
                if (tail is not Nil)
                    throw new LispErrorException(new LispTypeError(
                        $"MAKE-PACKAGE: :{kw} is not a list: {v}", v, Startup.Sym("LIST")));
            }
        }

        // Check if package already exists - signal continuable package-error with CONTINUE restart
        var existing = Package.FindPackage(name);
        if (existing != null)
        {
            var restart = new LispRestart("CONTINUE",
                _ => existing,
                description: $"Return the existing package named \"{name}\".");
            RestartClusterStack.PushCluster(new[] { restart });
            try
            {
                var condition = MakeConditionFromType(
                    Startup.Sym("SIMPLE-PACKAGE-ERROR"),
                    new LispObject[] {
                        Startup.Keyword("PACKAGE"), existing,
                        Startup.Keyword("FORMAT-CONTROL"),
                        new LispString($"A package named ~A already exists."),
                        Startup.Keyword("FORMAT-ARGUMENTS"),
                        new Cons(new LispString(name), Nil.Instance)
                    });
                ConditionSystem.Error(condition);
            }
            catch (RestartInvocationException rie) when (ReferenceEquals(rie.Tag, restart.Tag))
            {
                // CONTINUE restart was invoked: return the existing package
                return existing;
            }
            finally
            {
                RestartClusterStack.PopCluster();
            }
        }

        var pkg = new Package(name);

        // Parse keyword args - collect nicknames and use lists
        LispObject? nicknames = null;
        LispObject? use = null;
        bool nicknamesSeen = false, useSeen = false;
        for (int i = kwStart; i < args.Length; i += 2)
        {
            var kw = ((Symbol)args[i]).Name;
            if (kw == "NICKNAMES")
            {
                if (!nicknamesSeen) { nicknames = args[i + 1]; nicknamesSeen = true; }
            }
            else if (kw == "USE")
            {
                if (!useSeen) { use = args[i + 1]; useSeen = true; }
            }
        }

        // Process nicknames - check for conflicts
        if (nicknames != null)
        {
            var cur = nicknames;
            while (cur is Cons c)
            {
                string nick = ToStringDesignator(c.Car);
                var existingNick = Package.FindPackage(nick);
                if (existingNick != null && existingNick != pkg)
                {
                    var restart = new LispRestart("CONTINUE",
                        _ => Nil.Instance,
                        description: $"Skip the nickname \"{nick}\".");
                    RestartClusterStack.PushCluster(new[] { restart });
                    try
                    {
                        var condition = MakeConditionFromType(
                            Startup.Sym("SIMPLE-PACKAGE-ERROR"),
                            new LispObject[] {
                                Startup.Keyword("PACKAGE"), existingNick,
                                Startup.Keyword("FORMAT-CONTROL"),
                                new LispString($"MAKE-PACKAGE: nickname ~A conflicts with existing package ~A."),
                                Startup.Keyword("FORMAT-ARGUMENTS"),
                                new Cons(new LispString(nick),
                                    new Cons(new LispString(existingNick.Name), Nil.Instance))
                            });
                        ConditionSystem.Error(condition);
                    }
                    catch (RestartInvocationException rie) when (ReferenceEquals(rie.Tag, restart.Tag))
                    {
                        // CONTINUE restart was invoked: skip this nickname
                        cur = c.Cdr;
                        continue;
                    }
                    finally
                    {
                        RestartClusterStack.PopCluster();
                    }
                }
                pkg.AddNickname(nick);
                cur = c.Cdr;
            }
        }

        // Process :use
        if (use != null)
        {
            var cur = use;
            while (cur is Cons c)
            {
                var up = ResolvePackage(c.Car, "MAKE-PACKAGE :USE");
                pkg.UsePackage(up);
                cur = c.Cdr;
            }
        }

        return pkg;
    }

    public static LispObject DeletePackage(LispObject name)
    {
        Package? pkg;
        if (name is Package p)
        {
            pkg = p;
        }
        else
        {
            string n = ToPackageName(name);
            pkg = FindPackageNamed(n);
            if (pkg == null)
            {
                var restart = new LispRestart("CONTINUE",
                    _ => Nil.Instance,
                    description: $"Return NIL from DELETE-PACKAGE.");
                RestartClusterStack.PushCluster(new[] { restart });
                try
                {
                    var condition = MakeConditionFromType(
                        Startup.Sym("SIMPLE-PACKAGE-ERROR"),
                        new LispObject[] {
                            Startup.Keyword("PACKAGE"), new LispString(n),
                            Startup.Keyword("FORMAT-CONTROL"),
                            new LispString($"DELETE-PACKAGE: there is no package named ~A."),
                            Startup.Keyword("FORMAT-ARGUMENTS"),
                            new Cons(new LispString(n), Nil.Instance)
                        });
                    ConditionSystem.Error(condition);
                }
                catch (RestartInvocationException rie) when (ReferenceEquals(rie.Tag, restart.Tag))
                {
                    return Nil.Instance;
                }
                finally
                {
                    RestartClusterStack.PopCluster();
                }
                return Nil.Instance;
            }
        }

        // 1. If already deleted, return NIL
        if (pkg.IsDeleted) return Nil.Instance;

        // 2. Check used-by-list: signal correctable error with CONTINUE restart
        retry:
        var usedBy = pkg.UsedByList().ToList();
        if (usedBy.Count > 0)
        {
            var names = string.Join(", ", usedBy.Select(p2 => p2.Name));
            var restart = new LispRestart("CONTINUE",
                _ => Nil.Instance,
                description: $"Remove package {pkg.Name} from the use-lists of {names} and retry.");
            RestartClusterStack.PushCluster(new[] { restart });
            try
            {
                // Create a proper PACKAGE-ERROR condition via MakeConditionFromType
                var condition = MakeConditionFromType(
                    Startup.Sym("SIMPLE-PACKAGE-ERROR"),
                    new LispObject[] {
                        Startup.Keyword("PACKAGE"), pkg,
                        Startup.Keyword("FORMAT-CONTROL"),
                        new LispString($"Package ~A is used by other packages: ~A."),
                        Startup.Keyword("FORMAT-ARGUMENTS"),
                        new Cons(new LispString(pkg.Name),
                            new Cons(new LispString(names), Nil.Instance))
                    });
                ConditionSystem.Error(condition);
            }
            catch (RestartInvocationException rie) when (ReferenceEquals(rie.Tag, restart.Tag))
            {
                // CONTINUE restart was invoked: unuse from all and retry
                foreach (var p2 in usedBy)
                    p2.UnusePackage(pkg);
                goto retry;
            }
            finally
            {
                RestartClusterStack.PopCluster();
            }
        }

        // 3-8. Perform the actual deletion
        ForgetPackageSources(pkg);
        pkg.PerformDelete();
        // A deleted package neither has local nicknames nor is one.
        pkg.ClearLocalNicknames();
        foreach (var other in Package.AllPackages)
            if (other.HasLocalNicknames) other.RemoveLocalNicknamesFor(pkg);
        return T.Instance;
    }

    public static LispObject RenamePackage(LispObject[] args)
    {
        // (rename-package package new-name &optional new-nicknames)
        if (args.Length < 2 || args.Length > 3) throw MakeProgramError("RENAME-PACKAGE", 2, 3, args.Length);
        var p = ResolvePackage(args[0], "RENAME-PACKAGE");
        string newName = ToPackageName(args[1]);
        var nicknames = new List<string>();
        if (args.Length > 2)
        {
            var cur = args[2];
            while (cur is Cons c) { nicknames.Add(ToPackageName(c.Car)); cur = c.Cdr; }
        }
        // Only an actual change of name or nicknames touches a locked package.
        if (p.Name != newName || !new HashSet<string>(p.Nicknames).SetEquals(nicknames))
            CheckPackageNotLocked(p, "RENAME-PACKAGE");
        // CLHS RENAME-PACKAGE: a name or nickname that another package already has is
        // a PACKAGE-ERROR, and nothing is renamed.
        foreach (var n in nicknames.Prepend(newName))
        {
            var other = Package.FindPackage(n);
            if (other != null && !ReferenceEquals(other, p))
                ConditionSystem.Error(MakeConditionFromType(
                    Startup.Sym("SIMPLE-PACKAGE-ERROR"),
                    new LispObject[] {
                        Startup.Keyword("PACKAGE"), other,
                        Startup.Keyword("FORMAT-CONTROL"),
                        new LispString("A package named ~A already exists."),
                        Startup.Keyword("FORMAT-ARGUMENTS"),
                        new Cons(new LispString(n), Nil.Instance)
                    }));
        }
        p.Rename(newName, nicknames);
        return p;
    }

    /// <summary>
    /// FIND-SYMBOL's variadic entry. Deliberately tiny, and it does nothing with
    /// ARGS but read the two elements: the caller's argument array is built by
    /// the compiler on every call, and the JIT only keeps it on the stack while
    /// it can prove the array does not escape -- which needs this method to be
    /// small enough to inline. With the whole implementation inlined here the
    /// array went to the heap, costing 32 bytes a call on a path the compiler and
    /// the reader take constantly. INTERN was already in this shape (see
    /// InternSymbolV, which delegates to InternSymbol) and already cost nothing.
    /// </summary>
    public static LispObject FindSymbolL(LispObject[] args)
    {
        if (args.Length < 1 || args.Length > 2) throw MakeProgramError("FIND-SYMBOL", 1, 2, args.Length);
        return FindSymbolIn(args[0], args.Length > 1 ? args[1] : null);
    }

    public static LispObject FindSymbolMv(LispObject[] args) => MultipleValues.Boxed(FindSymbolL(args));
    public static LispObject FindSymbolPrimary(LispObject[] args) => MultipleValues.Alone(FindSymbolL(args));
    public static LispObject FindSymbol1(LispObject name) => MultipleValues.Boxed(FindSymbolIn(name, null));
    public static LispObject FindSymbol2(LispObject name, LispObject pkg) => MultipleValues.Boxed(FindSymbolIn(name, pkg));
    public static LispObject FindSymbol1Primary(LispObject name) => MultipleValues.PrimaryAlone(FindSymbolIn(name, null));
    public static LispObject FindSymbol2Primary(LispObject name, LispObject pkg) => MultipleValues.PrimaryAlone(FindSymbolIn(name, pkg));
    public static LispObject FindSymbol1Pair(LispObject name) => FindSymbolIn(name, null);
    public static LispObject FindSymbol2Pair(LispObject name, LispObject pkg) => FindSymbolIn(name, pkg);
    /// <summary>FIND-SYMBOL at the tail of a body whose caller passed a value mode: the symbol alone for PRIMARY,
    /// both values published for a capture.</summary>
    public static LispObject FindSymbol1Mode(LispObject name, int mode) =>
        mode == MultipleValues.ModePrimary ? FindSymbol1Primary(name) : MultipleValues.PairMode(FindSymbolIn(name, null), mode);
    public static LispObject FindSymbol2Mode(LispObject name, LispObject pkg, int mode) =>
        mode == MultipleValues.ModePrimary ? FindSymbol2Primary(name, pkg) : MultipleValues.PairMode(FindSymbolIn(name, pkg), mode);

    /// <summary>FIND-SYMBOL proper. PKG null means *PACKAGE*.</summary>
    private static LispObject FindSymbolIn(LispObject nameArg, LispObject? pkgArg)
    {
        // (find-symbol name &optional package) -> symbol, status
        if (!(nameArg is LispString || nameArg is LispChar || nameArg is LispVector { IsCharVector: true }))
            throw new LispErrorException(new LispTypeError(
                "FIND-SYMBOL: not a string", nameArg, Startup.Sym("STRING")));
        var pkg = pkgArg != null ? ResolvePackage(pkgArg, "FIND-SYMBOL") : CurrentPackage("FIND-SYMBOL");
        string symName = nameArg switch
        {
            LispString s => s.Value,
            Symbol sym => sym.Name,
            LispChar c => c.Value.ToString(),
            LispVector v when v.IsCharVector => v.ToCharString(),
            _ => nameArg.ToString()!
        };
        var (foundSym, status) = pkg.FindSymbol(symName);
        LispObject statusSym = status switch
        {
            SymbolStatus.Internal => Startup.Keyword("INTERNAL"),
            SymbolStatus.External => Startup.Keyword("EXTERNAL"),
            SymbolStatus.Inherited => Startup.Keyword("INHERITED"),
            _ => Nil.Instance
        };
        var foundCanonical = status == SymbolStatus.None ? Nil.Instance : CanonicalizeSymbol(foundSym);
        MultipleValues.SetPair(foundCanonical, statusSym);
        return foundCanonical;
    }

    public static LispObject UninternSymbol(LispObject[] args)
    {
        // (unintern symbol &optional package)
        if (args.Length < 1 || args.Length > 2) throw MakeProgramError("UNINTERN", 1, 2, args.Length);
        var pkg = args.Length > 1 ? ResolvePackage(args[1], "UNINTERN") : CurrentPackage("UNINTERN");
        var sym = ResolveSymbol(args[0], "UNINTERN");   // T and NIL are symbols; a string is a TYPE-ERROR
        {
            // Only a symbol that is present in the package (not merely inherited) is touched.
            var (found, status) = pkg.FindSymbol(sym.Name);
            if (ReferenceEquals(found, sym) && status is SymbolStatus.Internal or SymbolStatus.External)
                CheckPackageNotLocked(pkg, "UNINTERN");
        }
        return pkg.Unintern(sym) ? T.Instance : Nil.Instance;
    }

    public static LispObject UnexportSymbol(LispObject sym, LispObject pkg)
    {
        var p = ResolvePackage(pkg, "UNEXPORT");
        var s = ResolveSymbol(sym, "UNEXPORT");
        p.Unexport(s);
        return T.Instance;
    }

    public static LispObject UnusePackage(LispObject pkgToRemove, LispObject fromPkg)
    {
        var from = ResolvePackage(fromPkg, "UNUSE-PACKAGE");
        var toRemove = ResolvePackage(pkgToRemove, "UNUSE-PACKAGE");
        from.UnusePackage(toRemove);
        return T.Instance;
    }

    public static LispObject ShadowingImport(LispObject sym, LispObject pkg)
    {
        var p = ResolvePackage(pkg, "SHADOWING-IMPORT");
        var s = ResolveSymbol(sym, "SHADOWING-IMPORT");
        p.ShadowingImport(s);
        return T.Instance;
    }

    public static LispObject PackageUsedByList(LispObject pkg)
    {
        var p = ResolvePackage(pkg, "PACKAGE-USED-BY-LIST");
        LispObject result = Nil.Instance;
        foreach (var used in p.UsedByList())
            result = new Cons(used, result);
        return result;
    }

    public static LispObject PackageUseListL(LispObject pkg)
    {
        var p = ResolvePackage(pkg, "PACKAGE-USE-LIST");
        LispObject result = Nil.Instance;
        foreach (var used in p.UseList)
            result = new Cons(used, result);
        return result;
    }

    public static LispObject PackageShadowingSymbols(LispObject pkg)
    {
        var p = ResolvePackage(pkg, "PACKAGE-SHADOWING-SYMBOLS");
        LispObject result = Nil.Instance;
        foreach (var name in p.ShadowingSymbolNames)
        {
            var (sym, _) = p.FindSymbol(name);
            if (sym != null) result = new Cons(CanonicalizeSymbol(sym), result);
        }
        return result;
    }

    public static LispObject PackageNicknamesList(LispObject pkg)
    {
        ValidatePackageDesignator(pkg, "PACKAGE-NICKNAMES");
        var p = ResolvePackage(pkg, "PACKAGE-NICKNAMES");
        LispObject result = Nil.Instance;
        foreach (var n in p.VisibleNicknames)
            result = new Cons(new LispString(n), result);
        return result;
    }

    public static LispObject ListAllPackages()
    {
        LispObject result = Nil.Instance;
        bool units = Package.UnitsInUse;
        foreach (var p in Package.AllPackages)
            if (!units || p.IsVisible)
                result = new Cons(p, result);
        return result;
    }

    /// <summary>Every package in every unit, whether or not the current one sees it.</summary>
    public static LispObject ListEveryPackage()
    {
        LispObject result = Nil.Instance;
        foreach (var p in Package.AllPackages)
            result = new Cons(p, result);
        return result;
    }

    public static LispObject ListAllPackagesV(LispObject[] args)
    {
        if (args.Length != 0)
            throw new LispErrorException(new LispProgramError(
                $"LIST-ALL-PACKAGES: expected 0 arguments, got {args.Length}"));
        return ListAllPackages();
    }

    private static void ValidatePackageDesignator(LispObject obj, string fname)
    {
        if (obj is Package || obj is LispString || obj is Symbol || obj is LispChar
            || obj is Nil || obj is T
            || (obj is LispVector v && v.IsCharVector))
            return;
        throw new LispErrorException(new LispTypeError(
            $"{fname}: {obj} is not a valid package designator",
            obj,
            new Cons(Startup.Sym("OR"),
                new Cons(Startup.Sym("PACKAGE"),
                new Cons(Startup.Sym("STRING"),
                new Cons(Startup.Sym("SYMBOL"),
                new Cons(Startup.Sym("CHARACTER"), Nil.Instance)))))));
    }

    private static LispErrorException MakeProgramError(string fname, int min, int max, int actual)
    {
        return new LispErrorException(new LispProgramError(
            $"{fname}: expected {min}-{max} arguments, got {actual}"));
    }

    internal static void RegisterPackageBuiltins()
    {
        Startup.RegisterUnary("%PACKAGE-ALL-SYMBOLS", Runtime.PackageAllSymbolsList);
        Startup.RegisterUnary("%PACKAGE-EXTERNAL-SYMBOLS", Runtime.PackageExternalSymbolsList);
        Startup.RegisterBinary("%COLLECT-PACKAGE-ITERATOR-ENTRIES", Runtime.CollectPackageIteratorEntries);
        // The lowering targets DEFPACKAGE / EXPORT / IMPORT / SHADOW / ... expand
        // into. compile-expr recognises them by SYMBOL-NAME and emits the direct
        // call, so a compiled caller never reaches these bindings: but the
        // tree-walk interpreter (the only evaluator on emit-free builds) resolves
        // an operator through SYMBOL-FUNCTION, and without a binding every
        // interpreted DEFPACKAGE died on "Undefined function: %MAKE-PACKAGE".
        // Registering them makes the compiler's name test a pure optimisation
        // rather than the only definition. DOTCL-INTERNAL (RegisterFunction's
        // fallback package) is deliberate: it is the package the macro expanders
        // intern these names in, and the cross-package bridge consults it only
        // after the caller's own package, so a foreign %MAKE-PACKAGE (SBCL's
        // package-structure constructor, say) still wins for its own callers.
        Startup.RegisterUnary("%MAKE-PACKAGE", Runtime.MakePackage);
        Startup.RegisterBinary("%PACKAGE-USE", Runtime.PackageUse);
        Startup.RegisterBinary("%PACKAGE-EXPORT", Runtime.PackageExport);
        Startup.RegisterBinary("%PACKAGE-IMPORT", Runtime.PackageImport);
        Startup.RegisterBinary("%PACKAGE-SHADOW", Runtime.PackageShadow);
        Startup.RegisterBinary("%PACKAGE-NICKNAME", Runtime.PackageNickname);
        Startup.RegisterBinary("%UNEXPORT", Runtime.UnexportSymbol);
        Startup.RegisterBinary("%UNUSE-PACKAGE", Runtime.UnusePackage);
        Startup.RegisterBinary("%SHADOWING-IMPORT", Runtime.ShadowingImport);
    }

}

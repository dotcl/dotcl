namespace DotCL;

public static partial class Runtime
{
    /// <summary>
    /// Read SLOTNAME off a condition, whichever shape it arrives in. A condition
    /// signalled from Lisp reaches its accessors either as the
    /// LispInstanceCondition the signalling machinery wraps it in, or as the bare
    /// LispInstance -- which is what a PRINT-OBJECT (i.e. a :report) method
    /// receives. An accessor that knew only the wrapper answered NIL inside the
    /// very method whose job is to report the condition.
    /// </summary>
    internal static LispObject ConditionSlot(LispObject obj, string slotName)
    {
        if (obj is LispInstanceCondition lic) obj = lic.Instance;
        if (obj is not LispInstance inst)
        {
            // A condition built by the runtime holds no slot of that name; anything else is no condition at all.
            if (obj is LispCondition) return Nil.Instance;
            throw new LispErrorException(new LispTypeError("not a condition", obj, Startup.Sym("CONDITION")));
        }
        inst.EnsureCurrent();
        if (inst.Class.SlotIndex.TryGetValue(slotName, out int idx) && idx < inst.Slots.Length)
            return inst.Slots[idx] ?? Nil.Instance;
        // SlotIndex is the class's own layout; a slot inherited from a
        // superclass is not in it, so fall through to the same lookup SLOT-VALUE
        // performs. Unbound reads as absent here -- an accessor asked while
        // reporting the condition must answer, not signal a second condition.
        try { return SlotValue(inst, Startup.Sym(slotName)); }
        catch { return Nil.Instance; }
    }

    // --- Error ---

    public static LispObject LispError(LispObject msg)
    {
        string message = msg switch
        {
            LispString s => s.Value,
            _ => msg.ToString()
        };
        return ConditionSystem.Error(new LispError(message));
    }

    /// <summary>The text of a format control that is a string. A string is not only a
    /// LispString: a character vector with a fill pointer, or a copy of one (COPY-SEQ
    /// of an adjustable string, as a reader that collects characters returns), is a
    /// string too, and must not be taken for some other object and printed as a
    /// vector of characters. Null for anything else.</summary>
    internal static string? FormatControlText(LispObject control) => control switch
    {
        LispString s => s.Value,
        LispVector v when v.IsCharVector && v.Rank == 1 => v.ToCharString(),
        _ => null
    };

    /// <summary>Render a function format control on a string stream; null if it signals.</summary>
    /// <summary>Render a function format control on a string stream, as the report of a condition being
    /// printed: an error the function signals is the printer's error, as in (FORMAT NIL FN ...), and
    /// is not turned into the default report.</summary>
    internal static string RenderFormatControlFunctionStrict(LispFunction fn, LispObject[] formatArgs)
    {
        var sw = new System.IO.StringWriter();
        var stream = new LispStringOutputStream(sw);
        var callArgs = new LispObject[formatArgs.Length + 1];
        callArgs[0] = stream;
        Array.Copy(formatArgs, 0, callArgs, 1, formatArgs.Length);
        fn.Invoke(callArgs);
        return stream.GetString();
    }

    internal static string? RenderFormatControlFunction(LispFunction fn, LispObject[] formatArgs)
    {
        var sw = new System.IO.StringWriter();
        var stream = new LispStringOutputStream(sw);
        var callArgs = new LispObject[formatArgs.Length + 1];
        callArgs[0] = stream;
        Array.Copy(formatArgs, 0, callArgs, 1, formatArgs.Length);
        try { fn.Invoke(callArgs); return stream.GetString(); }
        catch { return null; }
    }

    public static LispObject LispErrorFormat(LispObject[] args)
        => throw ConditionSystem.ErrorExit(ErrorCondition(args));

    private static string RenderErrorCondition(string fmtText, LispObject[] args)
    {
        if (fmtText == "~A" && args.Length == 2 && args[1] is LispString sa) return sa.Value;
        if (fmtText.IndexOf('~') < 0) return fmtText;
        if (TryFormatSimpleString(fmtText, args, 1, args.Length - 1) is string fastText)
            return fastText;
        try { return ((LispString)Format(Nil.Instance, args)).Value; }
        catch { return fmtText; }
    }

    /// <summary>The condition (ERROR datum . arguments) signals.</summary>
    private static LispCondition ErrorCondition(LispObject[] args)
    {
        if (args.Length == 0)
            return new LispError("Unknown error");
        // (error condition-object): pass through, but CLHS ERROR forbids extra arguments.
        if (args[0] is LispCondition cond)
        {
            if (args.Length > 1)
                throw new LispErrorException(new LispTypeError(
                    "ERROR: extra arguments with condition object",
                    Runtime.List(args.SubArray(1)), Startup.Sym("NULL")));
            return cond;
        }
        if (args[0] is LispInstance errInst)
        {
            if (args.Length > 1)
                throw new LispErrorException(new LispTypeError(
                    "ERROR: extra arguments with condition object",
                    Runtime.List(args.SubArray(1)), Startup.Sym("NULL")));
            return new LispInstanceCondition(errInst);
        }
        // (error <.NET exception object>): throw it. The condition keeps the CLR exception
        // and its type, so dotnet:exception-typep / dotnet:handler-bind see it as if a .NET
        // call had thrown it, and (error (dotnet:exception-object c)) rethrows a caught one.
        if (args[0] is LispDotNetObject { Value: Exception clrEx } && args.Length == 1)
            return (LispCondition)ConditionFromException(clrEx);
        // (error 'condition-type) or (error 'condition-type :initarg val ...); create condition instance
        if (args[0] is Symbol sym)
        {
            var conditionType = Startup.Sym("CONDITION");
            if (SubtypepClean(sym, conditionType) == Nil.Instance)
                throw new LispErrorException(new LispTypeError(
                    $"{sym} does not designate a condition class", sym, conditionType));
            var initargs = args.SubArray(1);
            return MakeConditionFromType(sym, initargs);
        }
        // (error function &rest args): function is a format control (e.g. from formatter)
        if (args[0] is LispFunction fn)
        {
            string msg = RenderFormatControlFunction(fn, args.SubArray(1)) ?? "";
            var simpleErr = new LispError(msg);
            simpleErr.ConditionTypeName = "SIMPLE-ERROR";
            simpleErr.FormatControl = args[0];
            simpleErr.FormatArguments = args.Length > 1 ? Runtime.List(args.SubArray(1)) : Nil.Instance;
            return simpleErr;
        }
        if (FormatControlText(args[0]) is not string fmtText)
            throw new LispErrorException(new LispTypeError(
                $"{args[0]} is not a condition designator", args[0],
                List(Startup.Sym("OR"), Startup.Sym("STRING"), Startup.Sym("FUNCTION"),
                     Startup.Sym("SYMBOL"), Startup.Sym("CONDITION"))));
        LispError err;
        if (fmtText.IndexOf('~') < 0)
            err = new LispError(fmtText);
        else if (fmtText == "~A" && args.Length == 2 && args[1] is LispString sa)
            err = new LispError(sa.Value);
        else
            err = new LispError(() => RenderErrorCondition(fmtText, args));
        err.RawFormatArgs = args;
        err.ConditionTypeName = "SIMPLE-ERROR";
        err.FormatControl = args[0];
        LispObject formatArgs = Nil.Instance;
        for (int i = args.Length - 1; i >= 1; i--)
            formatArgs = new Cons(args[i], formatArgs);
        err.FormatArguments = formatArgs;
        return err;
    }

    /// <summary>Signal the SIMPLE-ERROR of METHOD-COMBINATION-ERROR / INVALID-METHOD-ERROR:
    /// ARGS is (format-control . format-arguments), kept on the condition as given; the
    /// rendered message is PREFIX followed by the formatted text.</summary>
    internal static LispObject MethodCombinationSimpleError(string prefix, LispObject[] args)
    {
        string text;
        try { text = ((LispString)Format(Nil.Instance, args)).Value; }
        catch { text = FormatControlText(args[0]) ?? args[0].ToString(); }
        var err = new LispError(prefix + text);
        err.ConditionTypeName = "SIMPLE-ERROR";
        err.FormatControl = args[0];
        err.FormatArguments = Runtime.List(args.SubArray(1));
        return ConditionSystem.Error(err);
    }

    // --- Restart operations ---

    public static LispObject InvokeRestart(LispObject name, LispObject[] args)
    {
        LispRestart? restart;
        if (name is LispRestart r)
        {
            restart = RestartClusterStack.IsActive(r) ? r : null;
        }
        else
        {
            string restartName = name switch
            {
                Symbol sym => sym.Name,
                LispString s => s.Value,
                _ => name.ToString()
            };
            restart = RestartClusterStack.FindRestartByName(restartName);
        }
        if (restart == null)
            throw new LispErrorException(new LispControlError($"INVOKE-RESTART: restart not found: {name}"));
        if (restart.IsBindRestart)
        {
            // For restart-bind: call handler directly in current dynamic context
            return restart.Handler(args);
        }
        throw new RestartInvocationException(restart.Tag, args);
    }

    public static LispObject RestartArg(LispObject[] args, int index)
    {
        return index < args.Length ? args[index] : Nil.Instance;
    }

    public static LispObject RestartArgsToList(LispObject[] args)
    {
        LispObject result = Nil.Instance;
        for (int i = args.Length - 1; i >= 0; i--)
            result = new Cons(args[i], result);
        return result;
    }

    public static LispObject RestartArgsAsList(LispObject[] args, int startIndex)
    {
        if (args == null) return Nil.Instance;
        LispObject result = Nil.Instance;
        for (int i = args.Length - 1; i >= startIndex; i--)
            result = new Cons(args[i], result);
        return result;
    }

    public static LispObject RestartKeyArg(LispObject[] args, LispObject keyword, int startIndex)
    {
        if (args == null) return Nil.Instance;
        for (int i = startIndex; i + 1 < args.Length; i += 2)
        {
            if (args[i] == keyword) return args[i + 1];
        }
        return Nil.Instance;
    }

    public static LispObject FindRestart(LispObject name)
    {
        var restart = RestartClusterStack.FindRestart(name, null);
        return restart as LispObject ?? Nil.Instance;
    }

    public static LispObject FindRestart(LispObject name, LispObject condition)
    {
        var restart = RestartClusterStack.FindRestart(name, condition);
        return restart as LispObject ?? Nil.Instance;
    }

    public static LispObject ComputeRestarts()
    {
        return RestartClusterStack.ComputeRestarts(null);
    }

    public static LispObject ComputeRestarts(LispObject condition)
    {
        return RestartClusterStack.ComputeRestarts(condition);
    }

    public static LispObject FindRestartN(params LispObject[] args)
    {
        if (args.Length == 0) throw new LispErrorException(new LispProgramError("FIND-RESTART: too few arguments"));
        var condition = args.Length > 1 ? args[1] : null;
        var restart = RestartClusterStack.FindRestart(args[0], condition);
        return restart as LispObject ?? Nil.Instance;
    }

    public static LispObject ComputeRestartsN(params LispObject[] args)
    {
        var condition = args.Length > 0 ? args[0] : null;
        return RestartClusterStack.ComputeRestarts(condition);
    }

    // --- Signal / Warn ---

    public static LispObject LispSignal(LispObject condition)
        => LispSignalFormat(new[] { condition });

    public static LispObject LispSignalFormat(LispObject[] args)
    {
        if (args.Length == 0)
            return ConditionSystem.Signal(new LispCondition("Unknown signal"));
        // As for ERROR and WARN: a condition object takes no arguments (SBCL signals a TYPE-ERROR too).
        if (args.Length > 1 && args[0] is LispCondition or LispInstance)
            throw new LispErrorException(new LispTypeError(
                "SIGNAL: extra arguments with condition object",
                Runtime.List(args.SubArray(1)), Startup.Sym("NULL")));
        if (args[0] is LispCondition c)
            return ConditionSystem.Signal(c);
        if (args[0] is LispInstance inst)
            return ConditionSystem.Signal(new LispInstanceCondition(inst));
        if (args[0] is Symbol sym)
        {
            var initargs = args.Length > 1 ? args.SubArray(1) : Array.Empty<LispObject>();
            return ConditionSystem.Signal(MakeConditionFromType(sym, initargs));
        }
        var formatArgs = args.SubArray(1);
        // (signal function &rest args): function is a format control, as for ERROR.
        if (args[0] is LispFunction fn)
        {
            var fsc = new LispCondition(RenderFormatControlFunction(fn, formatArgs) ?? "");
            fsc.ConditionTypeName = "SIMPLE-CONDITION";
            fsc.FormatControl = args[0];
            fsc.FormatArguments = Runtime.List(formatArgs);
            return ConditionSystem.Signal(fsc);
        }
        // String message: preserve format control/arguments
        if (FormatControlText(args[0]) is not string fmtText)
            throw new LispErrorException(new LispTypeError(
                $"{args[0]} is not a condition designator", args[0],
                List(Startup.Sym("OR"), Startup.Sym("STRING"), Startup.Sym("FUNCTION"),
                     Startup.Sym("SYMBOL"), Startup.Sym("CONDITION"))));
        var sc = new LispCondition(fmtText);
        sc.ConditionTypeName = "SIMPLE-CONDITION";
        sc.FormatControl = args[0];
        sc.FormatArguments = Runtime.List(formatArgs);
        return ConditionSystem.Signal(sc);
    }

    public static LispObject MakeConditionPublic(LispObject typeSpec, LispObject[] initargs)
    {
        Symbol sym;
        // A condition coerces to itself. Callers that funnel an already-built condition
        // back through MAKE-CONDITION are common (SBCL's compiler does it while reporting
        // an error it just caught). Rejecting it replaced the real condition, an
        // UNDEFINED-FUNCTION naming the function that was actually missing, with an
        // unrelated TYPE-ERROR about MAKE-CONDITION's own argument, so the diagnosis was
        // destroyed at the point it mattered most. CLHS leaves a non-type-specifier
        // argument undefined, which makes returning it permitted and strictly more useful.
        // Any INITARGS are dropped: the condition already has its slots filled.
        if (typeSpec is LispCondition existing) return existing;
        if (typeSpec is Symbol s) sym = s;
        else if (typeSpec is LispClass lc) sym = lc.Name;
        else if (typeSpec is Cons cl)
        {
            // Handle compound type specifiers: (OR type1 type2 ...) or (AND type1 type2 ...)
            sym = ResolveCompoundConditionType(cl);
        }
        // Name what was actually passed. The old message said only "must be a symbol",
        // which gave the reader nothing to go on when the argument was a live object.
        else throw new LispErrorException(new LispTypeError(
            $"MAKE-CONDITION: {typeSpec} is not a condition type specifier", typeSpec, TypeSpecifierType()));
        // CLHS MAKE-CONDITION: TYPE names a subtype of CONDITION. A registered class that is
        // not a condition class (STANDARD-OBJECT, a user class) is a type error, as in SBCL.
        if (FindClassOrNil(sym) is LispClass named && !IsConditionClass(named))
            throw new LispErrorException(new LispTypeError(
                $"MAKE-CONDITION: {sym.Name} is not a condition type", typeSpec,
                Startup.Sym("CONDITION")));
        return MakeConditionFromType(sym, initargs);
    }

    private static Symbol ResolveCompoundConditionType(Cons typeSpec)
    {
        var head = typeSpec.Car;
        var orSym = Startup.Sym("OR");
        var andSym = Startup.Sym("AND");
        if (head is Symbol hs && hs == orSym)
        {
            // (OR type1 type2 ...): pick the first concrete condition type
            var rest = typeSpec.Cdr;
            while (rest is Cons c)
            {
                if (c.Car is Symbol ts) return ts;
                if (c.Car is Cons nested) return ResolveCompoundConditionType(nested);
                rest = c.Cdr;
            }
        }
        else if (head is Symbol ha && ha == andSym)
        {
            // (AND type1 type2 ...): collect types, find a subtype of all
            var types = new System.Collections.Generic.List<Symbol>();
            var rest = typeSpec.Cdr;
            while (rest is Cons c)
            {
                if (c.Car is Symbol ts) types.Add(ts);
                rest = c.Cdr;
            }
            if (types.Count > 0)
            {
                // Try each type: if one is a subtype of all others, use it
                foreach (var t in types)
                {
                    bool subtypeOfAll = true;
                    foreach (var other in types)
                    {
                        if (t == other) continue;
                        if (Runtime.SubtypepClean(t, other) is Nil)
                        {
                            subtypeOfAll = false;
                            break;
                        }
                    }
                    if (subtypeOfAll) return t;
                }
                // If no single type works, try known intersection types
                // e.g., (AND simple-condition type-error) -> simple-type-error
                return FindIntersectionConditionType(types);
            }
        }
        throw new LispErrorException(new LispTypeError("MAKE-CONDITION: cannot resolve compound type", typeSpec, TypeSpecifierType()));
    }

    private static Symbol FindIntersectionConditionType(System.Collections.Generic.List<Symbol> types)
    {
        // Try well-known intersection condition types
        var knownIntersections = new (string, string, string)[]
        {
            ("SIMPLE-ERROR", "TYPE-ERROR", "SIMPLE-TYPE-ERROR"),
            ("SIMPLE-CONDITION", "TYPE-ERROR", "SIMPLE-TYPE-ERROR"),
            ("SIMPLE-CONDITION", "ERROR", "SIMPLE-ERROR"),
            ("SIMPLE-CONDITION", "WARNING", "SIMPLE-WARNING"),
        };
        foreach (var (a, b, result) in knownIntersections)
        {
            var sa = Startup.Sym(a);
            var sb = Startup.Sym(b);
            var sr = Startup.Sym(result);
            if (types.Contains(sa) && types.Contains(sb)) return sr;
            if (types.Contains(sb) && types.Contains(sa)) return sr;
        }
        // Fallback: use the first type
        return types[0];
    }

    internal static LispCondition MakeConditionFromType(Symbol typeName, LispObject[] initargs)
    {
        // Try to make an instance of the condition class
        try
        {
            var inst = MakeInstanceWithInitargs(typeName, initargs);
            if (inst is LispInstance li)
            {
                var lic = new LispInstanceCondition(li);
                // Store format-control/format-arguments/package on wrapper
                bool wfcSeen = false, wfaSeen = false, wpkgSeen = false, wpathSeen = false,
                     wopSeen = false, woperandsSeen = false;
                for (int j = 0; j + 1 < initargs.Length; j += 2)
                {
                    if (initargs[j] is Symbol ik)
                    {
                        if (!wfcSeen && ik.Name == "FORMAT-CONTROL")
                        { lic.FormatControl = initargs[j+1]; wfcSeen = true; }
                        else if (!wfaSeen && ik.Name == "FORMAT-ARGUMENTS")
                        { lic.FormatArguments = initargs[j+1]; wfaSeen = true; }
                        else if (!wpkgSeen && ik.Name == "PACKAGE")
                        { lic.PackageRef = initargs[j+1]; wpkgSeen = true; }
                        else if (!wpathSeen && ik.Name == "PATHNAME")
                        { lic.FileErrorPathnameRef = initargs[j+1]; wpathSeen = true; }
                        else if (!wopSeen && ik.Name == "OPERATION")
                        { lic.OperationRef = initargs[j+1]; wopSeen = true; }
                        else if (!woperandsSeen && ik.Name == "OPERANDS")
                        { lic.OperandsRef = initargs[j+1]; woperandsSeen = true; }
                    }
                }
                return lic;
            }
        }
        catch (LispErrorException) { throw; }       // Propagate Lisp errors (e.g. invalid initarg)
        catch (BlockReturnException) { throw; }     // Propagate non-local exits
        catch (CatchThrowException) { throw; }
        catch (GoException) { throw; }
        catch (HandlerCaseInvocationException) { throw; }
        catch (RestartInvocationException) { throw; }
        catch { }
        // For built-in condition types, return the appropriate C# type
        // so that handler-case type checks work correctly
        string msg = typeName.Name;
        // Extract :format-control and :format-arguments if provided
        LispObject formatControl = Nil.Instance;
        LispObject formatArguments = Nil.Instance;
        bool fcSeen = false, faSeen = false;
        for (int i = 0; i + 1 < initargs.Length; i += 2)
        {
            if (initargs[i] is Symbol k)
            {
                if (!fcSeen && k.Name == "FORMAT-CONTROL")
                {
                    formatControl = initargs[i+1];
                    if (FormatControlText(initargs[i+1]) is string fs)
                        msg = fs;
                    fcSeen = true;
                }
                else if (!faSeen && k.Name == "FORMAT-ARGUMENTS")
                {
                    formatArguments = initargs[i+1];
                    faSeen = true;
                }
            }
        }
        var result = typeName.Name switch
        {
            "PROGRAM-ERROR" => (LispCondition)new LispProgramError(msg),
            "TYPE-ERROR" => ExtractTypeError(initargs, msg),
            "ERROR" or "SIMPLE-ERROR" => new LispError(msg),
            "CONTROL-ERROR" => new LispControlError(msg),
            "PACKAGE-ERROR" => new LispError(msg),
            "ARITHMETIC-ERROR" => new LispError(msg),
            "WARNING" or "SIMPLE-WARNING" => new LispWarning(msg),
            "SIMPLE-CONDITION" => new LispCondition(msg),
            "INTERACTIVE-INTERRUPT" => new LispInteractiveInterrupt(),
            _ => new LispCondition(msg)
        };
        result.FormatControl = formatControl;
        result.FormatArguments = formatArguments;
        // Extract :PACKAGE and :PATHNAME initargs for condition-specific slots
        bool pkgSeen = false, pathSeen = false, opSeen = false, operandsSeen = false;
        for (int i = 0; i + 1 < initargs.Length; i += 2)
        {
            if (initargs[i] is Symbol pk)
            {
                if (!pkgSeen && pk.Name == "PACKAGE")
                { result.PackageRef = initargs[i+1]; pkgSeen = true; }
                else if (!pathSeen && pk.Name == "PATHNAME")
                { result.FileErrorPathnameRef = initargs[i+1]; pathSeen = true; }
                else if (!opSeen && pk.Name == "OPERATION")
                { result.OperationRef = initargs[i+1]; opSeen = true; }
                else if (!operandsSeen && pk.Name == "OPERANDS")
                { result.OperandsRef = initargs[i+1]; operandsSeen = true; }
            }
        }
        // Set the CL condition type name so TYPE-OF returns correctly
        if (result.ConditionTypeName == "CONDITION" || result.ConditionTypeName == "ERROR")
            result.ConditionTypeName = typeName.Name;
        return result;
    }

    private static LispTypeError ExtractTypeError(LispObject[] initargs, string msg)
    {
        LispObject? datum = null;
        LispObject? expectedType = null;
        bool datumSeen = false, expectedSeen = false;
        for (int i = 0; i + 1 < initargs.Length; i += 2)
        {
            if (initargs[i] is Symbol k)
            {
                if (!datumSeen && k.Name == "DATUM") { datum = initargs[i+1]; datumSeen = true; }
                else if (!expectedSeen && k.Name == "EXPECTED-TYPE") { expectedType = initargs[i+1]; expectedSeen = true; }
            }
        }
        return new LispTypeError(msg, datum ?? Nil.Instance, expectedType ?? Nil.Instance);
    }

    public static LispObject LispWarn(LispObject msg)
    {
        if (msg is LispCondition c)
        {
            // Per CL spec: condition must be of type WARNING
            if (!IsTruthy(Typep(c, Startup.Sym("WARNING"))))
                throw new LispErrorException(new LispTypeError("WARN: condition is not of type WARNING", c, Startup.Sym("WARNING")));
            return ConditionSystem.Warn(c);
        }
        if (msg is LispInstance inst)
        {
            var lic = new LispInstanceCondition(inst);
            if (!IsTruthy(Typep(lic, Startup.Sym("WARNING"))))
                throw new LispErrorException(new LispTypeError("WARN: condition is not of type WARNING", lic, Startup.Sym("WARNING")));
            return ConditionSystem.Warn(lic);
        }
        if (msg is Symbol sym)
        {
            var condObj = MakeConditionFromType(sym, Array.Empty<LispObject>());
            // Check the created condition is a WARNING
            if (!IsTruthy(Typep(condObj, Startup.Sym("WARNING"))))
                throw new LispErrorException(new LispTypeError("WARN: condition type is not a subtype of WARNING", condObj, Startup.Sym("WARNING")));
            return ConditionSystem.Warn(condObj);
        }
        // A format control (a string or a function) => SIMPLE-WARNING; anything else is
        // no condition designator.
        return LispWarnFormat(new[] { msg });
    }

    public static double ObjToDouble(LispObject obj) => obj switch {
        DoubleFloat df => df.Value,
        SingleFloat sf => (double)sf.Value,
        Fixnum f => (double)f.Value,
        Bignum b => (double)b.Value,
        Ratio r => Arithmetic.RatioToDouble(r),
        _ => Convert.ToDouble(obj)
    };

    public static LispObject LispWarnFormat(LispObject[] args)
    {
        if (args.Length == 0)
        {
            throw new LispErrorException(new LispProgramError("WARN: too few arguments"));
        }
        if (args[0] is LispCondition c)
        {
            // Extra args with condition object -> type-error
            if (args.Length > 1)
                throw new LispErrorException(new LispTypeError("WARN: extra arguments with condition object", args[0]));
            if (!IsTruthy(Typep(c, Startup.Sym("WARNING"))))
                throw new LispErrorException(new LispTypeError("WARN: condition is not of type WARNING", c, Startup.Sym("WARNING")));
            return ConditionSystem.Warn(c);
        }
        if (args[0] is LispInstance inst)
        {
            if (args.Length > 1)
                throw new LispErrorException(new LispTypeError("WARN: extra arguments with condition object", args[0]));
            var lic = new LispInstanceCondition(inst);
            if (!IsTruthy(Typep(lic, Startup.Sym("WARNING"))))
                throw new LispErrorException(new LispTypeError("WARN: condition is not of type WARNING", lic, Startup.Sym("WARNING")));
            return ConditionSystem.Warn(lic);
        }
        if (args[0] is Symbol sym)
        {
            var initargs = args.SubArray(1);
            var condObj = MakeConditionFromType(sym, initargs);
            // Check if it's a WARNING type
            if (!IsTruthy(Typep(condObj, Startup.Sym("WARNING"))))
                throw new LispErrorException(new LispTypeError("WARN: condition type is not a subtype of WARNING", condObj, Startup.Sym("WARNING")));
            return ConditionSystem.Warn(condObj);
        }
        // (warn function &rest args): the function is a format control, as for ERROR.
        if (args[0] is LispFunction wfn)
        {
            var fwarn = new LispWarning(RenderFormatControlFunction(wfn, args.SubArray(1)) ?? "");
            fwarn.ConditionTypeName = "SIMPLE-WARNING";
            fwarn.FormatControl = args[0];
            fwarn.FormatArguments = Runtime.List(args.SubArray(1));
            return ConditionSystem.Warn(fwarn);
        }
        // CLHS 9.1.2.1: anything else is no condition designator; ERROR says so too.
        if (FormatControlText(args[0]) is not string fmtText)
            throw new LispErrorException(new LispTypeError(
                $"{args[0]} is not a condition designator", args[0],
                List(Startup.Sym("OR"), Startup.Sym("STRING"), Startup.Sym("FUNCTION"),
                     Startup.Sym("SYMBOL"), Startup.Sym("CONDITION"))));
        // Render on demand, not here: the arguments are the caller's objects and
        // running the printer over them now would use the printer variables of the
        // signalling site. A reporter that binds *PRINT-CIRCLE* (SBCL's compiler does)
        // must be the one whose bindings apply, or a cyclic argument prints forever.
        var warn = new LispWarning(() => {
            try { return ((LispString)Format(Nil.Instance, args)).Value; }
            catch { return fmtText; }
        });
        warn.ConditionTypeName = "SIMPLE-WARNING";
        warn.FormatControl = args[0];
        warn.FormatArguments = Runtime.List(args.SubArray(1));
        return ConditionSystem.Warn(warn);
    }

    /// <summary>Run HOOK-SYMBOL's function with the condition and the hook,
    /// binding the variable to NIL while it runs, as SBCL's RUN-HOOK does.</summary>
    private static void RunDebuggerHook(Symbol hookSymbol, LispObject condition)
    {
        if (!DynamicBindings.TryGet(hookSymbol, out var hookVal) || hookVal is Nil) return;
        DynamicBindings.Push(hookSymbol, Nil.Instance);
        try
        {
            if (hookVal is LispFunction fn)
                fn.InvokeNoFrame(condition, hookVal);
            else
                Runtime.Funcall(hookVal, new[] { condition, hookVal });
        }
        finally
        {
            DynamicBindings.Pop(hookSymbol);
        }
    }

    /// <summary>INVOKE-DEBUGGER's body: run dotcl:*INVOKE-DEBUGGER-HOOK*, then
    /// *DEBUGGER-HOOK*, then enter the debugger.</summary>
    private static LispObject EnterDebuggerWithHooks(LispObject condition)
    {
        RunDebuggerHook(Startup.SymInPkg("*INVOKE-DEBUGGER-HOOK*", "DOTCL"), condition);
        RunDebuggerHook(Startup.Sym("*DEBUGGER-HOOK*"), condition);
        return Debugger.Enter(condition);
    }

    internal static void RegisterConditionsBuiltins()
    {
        // CERROR: continuable error
        Emitter.CilAssembler.RegisterFunction("CERROR",
            new LispFunction(args => {
                if (args.Length < 2)
                    throw new LispErrorException(new LispProgramError("CERROR: too few arguments"));

                var continueFormatString = args[0];
                var datum = args[1];
                var restArgs = args.Length > 2 ? args.SubArray(2) : Array.Empty<LispObject>();

                // CLHS CERROR: with a condition datum the arguments belong to the
                // continue-format-control, not to the condition.
                var condition = datum is LispCondition or LispInstance
                    ? ErrorCondition(new LispObject[] { datum })
                    : ErrorCondition(new LispObject[] { datum }.Concat(restArgs).ToArray());

                var reportControl = continueFormatString;
                var reportArgs = restArgs;
                var reportFunction = new LispFunction(ra => Runtime.Format(ra[0],
                    new LispObject[] { reportControl }.Concat(reportArgs).ToArray()),
                    "CERROR-REPORT", 1);

                var restart = new LispRestart("CONTINUE",
                    _ => Nil.Instance,
                    description: null);
                restart.ReportFunction = reportFunction;
                RestartClusterStack.PushCluster(new[] { restart });
                try
                {
                    ConditionSystem.CheckBreakOnSignals(condition);   // *BREAK-ON-SIGNALS* sees CERROR too
                    HandlerClusterStack.Signal(condition);
                    // No handler took it: enter debugger with CONTINUE restart still on stack.
                    EnterDebuggerWithHooks(condition);
                    // Defensive: Debugger.Enter does not return. The handlers
                    // have seen this condition already.
                    throw LispErrorException.WithoutSignal(condition);
                }
                catch (RestartInvocationException rie) when (ReferenceEquals(rie.Tag, restart.Tag))
                {
                    return Nil.Instance;
                }
                finally
                {
                    RestartClusterStack.PopCluster();
                }
            }, "CERROR", -1));

        Emitter.CilAssembler.RegisterFunction("PRINT-NOT-READABLE-OBJECT",
            new LispFunction(args => {
                Runtime.CheckArityExact("PRINT-NOT-READABLE-OBJECT", args, 1);
                // Was a stub returning NIL, so a handler could not ask what failed
                // to print. The printer now records the object on the condition;
                // one built from Lisp keeps it in the OBJECT slot instead.
                if (args[0] is LispCondition c && c.PrintNotReadableObjectRef != null)
                    return c.PrintNotReadableObjectRef;
                return Runtime.ConditionSlot(args[0], "OBJECT");
            }, "PRINT-NOT-READABLE-OBJECT", -1));
        Emitter.CilAssembler.RegisterFunction("UNBOUND-SLOT-INSTANCE",
            new LispFunction(args => {
                Runtime.CheckArityExact("UNBOUND-SLOT-INSTANCE", args, 1);
                var cond = args[0];
                if (cond is LispInstanceCondition lic)
                    cond = lic.Instance;
                if (cond is LispInstance inst && inst.Class.SlotIndex.TryGetValue("INSTANCE", out int idx))
                {
                    inst.EnsureCurrent();
                    return inst.Slots[idx] ?? Nil.Instance;
                }
                return Nil.Instance;
            }, "UNBOUND-SLOT-INSTANCE", -1));

        Startup.RegisterUnary("CELL-ERROR-NAME", obj =>
            obj is LispCellError ce ? ce.Name : ConditionSlot(obj, "NAME"));

        // MAKE-CONDITION
        Emitter.CilAssembler.RegisterFunction("MAKE-CONDITION",
            new LispFunction(args => {
                if (args.Length == 0) throw new LispErrorException(new LispProgramError("MAKE-CONDITION: missing type argument"));
                var type = args[0];
                var initargs = args.Length > 1 ? args.SubArray(1) : Array.Empty<LispObject>();
                return Runtime.MakeConditionPublic(type, initargs);
            }));

        // Condition accessor functions
        Startup.RegisterUnary("FILE-ERROR-PATHNAME", obj => {
            if (obj is LispCondition cond && cond.FileErrorPathnameRef != null)
                return cond.FileErrorPathnameRef;
            return ConditionSlot(obj, "PATHNAME");
        });
        Startup.RegisterUnary("TYPE-ERROR-DATUM", obj => {
            if (obj is LispTypeError te) return te.Datum ?? Nil.Instance;
            if (!IsTruthy(Typep(obj, Startup.Sym("TYPE-ERROR"))))
                throw new LispErrorException(new LispTypeError("TYPE-ERROR-DATUM: not a TYPE-ERROR condition", obj, Startup.Sym("TYPE-ERROR")));
            return ConditionSlot(obj, "DATUM");
        });
        Startup.RegisterUnary("TYPE-ERROR-EXPECTED-TYPE", obj => {
            if (obj is LispTypeError te) return te.ExpectedType ?? Nil.Instance;
            if (!IsTruthy(Typep(obj, Startup.Sym("TYPE-ERROR"))))
                throw new LispErrorException(new LispTypeError("TYPE-ERROR-EXPECTED-TYPE: not a TYPE-ERROR condition", obj, Startup.Sym("TYPE-ERROR")));
            return ConditionSlot(obj, "EXPECTED-TYPE");
        });
        Startup.RegisterUnary("SIMPLE-CONDITION-FORMAT-CONTROL", obj => {
            if (obj is LispInstanceCondition lic)
            {
                lic.Instance.EnsureCurrent();
                if (lic.Instance.Class.SlotIndex.TryGetValue("FORMAT-CONTROL", out int idx)
                    && idx < lic.Instance.Slots.Length && lic.Instance.Slots[idx] != null)
                    return lic.Instance.Slots[idx]!;
                return lic.FormatControl;
            }
            if (obj is LispCondition cond) return cond.FormatControl;
            if (obj is LispInstance inst)
            {
                inst.EnsureCurrent();
                if (inst.Class.SlotIndex.TryGetValue("FORMAT-CONTROL", out int idx)
                    && idx < inst.Slots.Length && inst.Slots[idx] != null)
                    return inst.Slots[idx]!;
                return Nil.Instance;
            }
            throw new LispErrorException(new LispTypeError("not a condition", obj, Startup.Sym("CONDITION")));
        });
        Startup.RegisterUnary("SIMPLE-CONDITION-FORMAT-ARGUMENTS", obj => {
            if (obj is LispInstanceCondition lic)
            {
                lic.Instance.EnsureCurrent();
                if (lic.Instance.Class.SlotIndex.TryGetValue("FORMAT-ARGUMENTS", out int idx)
                    && idx < lic.Instance.Slots.Length && lic.Instance.Slots[idx] != null)
                    return lic.Instance.Slots[idx]!;
                return lic.FormatArguments;
            }
            if (obj is LispCondition cond) return cond.FormatArguments;
            if (obj is LispInstance inst)
            {
                inst.EnsureCurrent();
                if (inst.Class.SlotIndex.TryGetValue("FORMAT-ARGUMENTS", out int idx)
                    && idx < inst.Slots.Length && inst.Slots[idx] != null)
                    return inst.Slots[idx]!;
                return Nil.Instance;
            }
            throw new LispErrorException(new LispTypeError("not a condition", obj, Startup.Sym("CONDITION")));
        });

        // Restart functions
        Emitter.CilAssembler.RegisterFunction("INVOKE-RESTART",
            new LispFunction(args => {
                if (args.Length == 0) throw new LispErrorException(new LispProgramError("INVOKE-RESTART: too few arguments"));
                var rest = args.Skip(1).ToArray();
                return Runtime.InvokeRestart(args[0], rest);
            }, "INVOKE-RESTART", -1));
        Emitter.CilAssembler.RegisterFunction("FIND-RESTART", new LispFunction(args => {
            if (args.Length == 0) throw new LispErrorException(new LispProgramError("FIND-RESTART: too few arguments"));
            if (args.Length > 1)
                return Runtime.FindRestart(args[0], args[1]);
            return Runtime.FindRestart(args[0]);
        }, "FIND-RESTART", -1).WithArgCount(1, 2));
        Emitter.CilAssembler.RegisterFunction("COMPUTE-RESTARTS", new LispFunction(args => {
            if (args.Length > 0)
                return Runtime.ComputeRestarts(args[0]);
            return Runtime.ComputeRestarts();
        }, "COMPUTE-RESTARTS", -1).WithArgCount(0, 1));
        Startup.RegisterUnary("PACKAGE-ERROR-PACKAGE", obj => Runtime.PackageErrorPackage(obj));
        Startup.RegisterUnary("ARITHMETIC-ERROR-OPERATION", obj => {
            {
                var v = ConditionSlot(obj, "OPERATION");
                if (v is not Nil) return v;
            }
            if (obj is LispInstanceCondition lic && lic.OperationRef != null) return lic.OperationRef;
            if (obj is LispCondition lc && lc.OperationRef != null)
                return lc.OperationRef;
            return Nil.Instance;
        });
        Startup.RegisterUnary("ARITHMETIC-ERROR-OPERANDS", obj => {
            {
                var v = ConditionSlot(obj, "OPERANDS");
                if (v is not Nil) return v;
            }
            if (obj is LispInstanceCondition lic && lic.OperandsRef != null) return lic.OperandsRef;
            if (obj is LispCondition lc && lc.OperandsRef != null)
                return lc.OperandsRef;
            return Nil.Instance;
        });
        Startup.RegisterUnary("INVOKE-DEBUGGER", condition => {
            // Hook returned or was NIL -> enter standard debugger
            // Debugger.Enter never returns normally (exits via restart invocation)
            return EnterDebuggerWithHooks(condition);
        });
        DotCL.Emitter.CilAssembler.RegisterFunction("BREAK", new LispFunction(args => {
            // Build condition message
            string message = "Break";
            if (args.Length > 0)
            {
                // Use FORMAT to process format string + args
                var fmtArgs = new LispObject[args.Length];
                Array.Copy(args, fmtArgs, args.Length);
                var formatted = Runtime.Format(Nil.Instance, fmtArgs);
                if (formatted is LispString ls) message = ls.Value;
                else message = formatted.ToString() ?? "Break";
            }
            var condition = new LispCondition(message) { ConditionTypeName = "SIMPLE-CONDITION" };

            // Establish CONTINUE restart
            var continueTag = new object();
            var continueRestart = new LispRestart("CONTINUE",
                _ => Nil.Instance,
                description: "Return from BREAK.",
                tag: continueTag);
            RestartClusterStack.PushCluster(new[] { continueRestart });
            try
            {
                // Bind *debugger-hook* to NIL, as CLHS requires for BREAK, and
                // let the invoke-debugger path run *invoke-debugger-hook*.
                var hookSym = Startup.Sym("*DEBUGGER-HOOK*");
                DynamicBindings.Push(hookSym, Nil.Instance);
                try
                {
                    EnterDebuggerWithHooks(condition);
                }
                finally
                {
                    DynamicBindings.Pop(hookSym);
                }
            }
            catch (RestartInvocationException rie) when (ReferenceEquals(rie.Tag, continueTag))
            {
                // CONTINUE restart invoked -> return NIL from break
            }
            finally
            {
                RestartClusterStack.PopCluster();
            }
            return Nil.Instance;
        }, "BREAK", -1));
        Startup.RegisterUnary("RESTART-NAME", obj => {
            if (obj is LispRestart r)
            {
                if (r.NameSymbol != null) return CanonicalizeSymbol(r.NameSymbol);
                return r.Name != null ? Startup.SymValue(r.Name) : Nil.Instance;
            }
            throw new LispErrorException(new LispTypeError("RESTART-NAME: not a restart", obj));
        });
        Startup.RegisterUnary("INVOKE-RESTART-INTERACTIVELY", obj => {
            LispRestart? restart = null;
            if (obj is LispRestart r)
                restart = RestartClusterStack.IsActive(r) ? r : null;
            else
            {
                string name = obj is Symbol s ? s.Name : obj is LispString ls ? ls.Value : obj.ToString()!;
                restart = RestartClusterStack.FindRestartByName(name) as LispRestart;
            }
            if (restart == null)
                throw new LispErrorException(new LispControlError($"INVOKE-RESTART-INTERACTIVELY: restart not found: {obj}"));
            LispObject[] args;
            if (restart.InteractiveFunction != null)
            {
                var argList = Runtime.Funcall(restart.InteractiveFunction);
                var argsList = new System.Collections.Generic.List<LispObject>();
                var cur = argList;
                while (cur is Cons c) { argsList.Add(c.Car); cur = c.Cdr; }
                args = argsList.ToArray();
            }
            else
                args = Array.Empty<LispObject>();
            return Runtime.InvokeRestart(obj, args);
        });
        Emitter.CilAssembler.RegisterFunction("STORE-VALUE", new LispFunction(args => {
            var val = args.Length > 0 ? args[0] : Nil.Instance;
            LispObject? condition = args.Length > 1 ? args[1] : null;
            var restart = RestartClusterStack.FindRestartByName("STORE-VALUE", condition);
            if (restart == null) return Nil.Instance;
            if (restart.IsBindRestart) return restart.Handler(new[] { val });
            throw new RestartInvocationException(restart.Tag, new[] { val });
        }, "STORE-VALUE", -1).WithArgCount(1, 2));
        Emitter.CilAssembler.RegisterFunction("USE-VALUE", new LispFunction(args => {
            var val = args.Length > 0 ? args[0] : Nil.Instance;
            LispObject? condition = args.Length > 1 ? args[1] : null;
            var restart = RestartClusterStack.FindRestartByName("USE-VALUE", condition);
            if (restart == null) return Nil.Instance;
            if (restart.IsBindRestart) return restart.Handler(new[] { val });
            throw new RestartInvocationException(restart.Tag, new[] { val });
        }, "USE-VALUE", -1).WithArgCount(1, 2));
        Emitter.CilAssembler.RegisterFunction("CONTINUE", new LispFunction(args => {
            LispObject? condition = args.Length > 0 ? args[0] : null;
            var restart = RestartClusterStack.FindRestartByName("CONTINUE", condition);
            if (restart == null) return Nil.Instance;
            if (restart.IsBindRestart) return restart.Handler(Array.Empty<LispObject>());
            throw new RestartInvocationException(restart.Tag, Array.Empty<LispObject>());
        }, "CONTINUE", -1).WithArgCount(0, 1));
        Emitter.CilAssembler.RegisterFunction("ABORT", new LispFunction(args => {
            LispObject? condition = args.Length > 0 ? args[0] : null;
            var restart = RestartClusterStack.FindRestartByName("ABORT", condition);
            if (restart == null)
                throw new LispErrorException(new LispControlError("ABORT restart not found"));
            if (restart.IsBindRestart) return restart.Handler(Array.Empty<LispObject>());
            throw new RestartInvocationException(restart.Tag, Array.Empty<LispObject>());
        }, "ABORT", -1).WithArgCount(0, 1));
        Emitter.CilAssembler.RegisterFunction("MUFFLE-WARNING", new LispFunction(args => {
            LispObject? condition = args.Length > 0 ? args[0] : null;
            var restart = RestartClusterStack.FindRestartByName("MUFFLE-WARNING", condition);
            if (restart == null)
                throw new LispErrorException(new LispControlError("MUFFLE-WARNING restart not found"));
            if (restart.IsBindRestart) return restart.Handler(Array.Empty<LispObject>());
            throw new RestartInvocationException(restart.Tag, Array.Empty<LispObject>());
        }, "MUFFLE-WARNING", -1).WithArgCount(0, 1));
        // with-condition-restarts helper functions
        Emitter.CilAssembler.RegisterFunction("%ASSOCIATE-CONDITION-RESTARTS", new LispFunction(args => {
            RestartClusterStack.AssociateConditionRestarts(args[0], args[1]);
            return Nil.Instance;
        }, "%ASSOCIATE-CONDITION-RESTARTS", 2));
        Emitter.CilAssembler.RegisterFunction("%DISASSOCIATE-CONDITION-RESTARTS", new LispFunction(args => {
            RestartClusterStack.DisassociateConditionRestarts(args[0], args[1]);
            return Nil.Instance;
        }, "%DISASSOCIATE-CONDITION-RESTARTS", 2));
        Emitter.CilAssembler.RegisterFunction("%CONDITION-RESTARTS-MARK", new LispFunction(args =>
            Fixnum.Make(RestartClusterStack.AssociationMark()), "%CONDITION-RESTARTS-MARK", 0));
        Emitter.CilAssembler.RegisterFunction("%CONDITION-RESTARTS-RESTORE", new LispFunction(args => {
            if (args[0] is Fixnum m) RestartClusterStack.TruncateAssociations((int)m.Value);
            return Nil.Instance;
        }, "%CONDITION-RESTARTS-RESTORE", 1));
        Emitter.CilAssembler.RegisterFunction("%TOP-CLUSTER-RESTARTS", new LispFunction(args => {
            return RestartClusterStack.GetTopClusterRestarts();
        }, "%TOP-CLUSTER-RESTARTS", 0));
    }

}

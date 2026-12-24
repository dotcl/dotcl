namespace DotCL;

public static partial class Runtime
{
    /// <summary>Rejects the objects that can never be called (numbers, characters, strings, NIL)
    /// where a reader macro function is expected; anything else is left to FUNCALL.</summary>
    private static bool IsFunctionDesignatorForReader(LispObject o) =>
        !(o is Number || o is LispChar || o is LispString || o is Nil);

    /// <summary>A character argument. Bare casts to LispChar raise
    /// InvalidCastException, which the CLR-exception mapping reports as
    /// PROGRAM-ERROR carrying no datum; the spec wants a TYPE-ERROR naming the
    /// value and CHARACTER.</summary>
    private static char RequireChar(string who, LispObject arg)
        => arg is LispChar c ? c.Value
           : throw new LispErrorException(new LispTypeError(
               $"{who}: not a character", arg, Startup.Sym("CHARACTER")));

    /// <summary>A readtable argument that is only read: NIL means the standard readtable; anything else
    /// that is not a readtable is a type error.</summary>
    private static LispReadtable ReadtableArg(string who, LispObject arg)
    {
        if (arg is Nil) return Startup.StandardReadtable;
        if (arg is LispReadtable r) return r;
        throw new LispErrorException(new LispTypeError($"{who}: not a readtable", arg, Startup.Sym("READTABLE")));
    }

    /// <summary>A readtable argument that is modified: it has to be a readtable.</summary>
    private static LispReadtable ReadtableToModify(string who, LispObject arg)
    {
        if (arg is LispReadtable r) return r;
        throw new LispErrorException(new LispTypeError($"{who}: not a readtable", arg, Startup.Sym("READTABLE")));
    }

    // --- Setf support ---

    public static LispObject Rplaca(LispObject cons, LispObject val)
    {
        if (cons is not Cons c)
            throw new LispErrorException(new LispTypeError("RPLACA: not a cons", cons));
        c.Car = val;
        return c;
    }

    public static LispObject Rplacd(LispObject cons, LispObject val)
    {
        if (cons is not Cons c)
            throw new LispErrorException(new LispTypeError("RPLACD: not a cons", cons));
        c.Cdr = val;
        return c;
    }

    /// <summary>
    /// 2-arg NCONC, matching the stdlib Lisp implementation exactly:
    /// (nconc a b) = a is nil -> b; otherwise (rplacd (last a) b) then a;
    /// DESTRUCTIVE and structure-sharing per CL. NOT to be confused with
    /// Nconc2 above, which deliberately COPIES its first argument (a CLOS
    /// method-combination helper only). LAST on a non-cons A returns A itself
    /// (stdlib last semantics), so a non-list A falls through to Rplacd for
    /// the identical RPLACD type error; a dotted A has its final cdr replaced.
    /// Emitted directly by the compiler for 2-arg NCONC call sites.
    /// </summary>
    public static LispObject NconcDestructive2(LispObject a, LispObject b)
    {
        if (a is Nil) return b;
        if (a is not Cons)
        {
            throw new LispErrorException(new LispTypeError("NCONC: not a list: " + FormatObject(a, true), a, Startup.Sym("LIST")));
        }
        var last = a;
        while (last is Cons c && c.Cdr is Cons) last = c.Cdr;
        Rplacd(last, b);
        return a;
    }

    // --- List utilities ---

    public static LispObject Nreverse(LispObject list)
    {
        if (list is Nil) return Nil.Instance;
        if (list is LispString s)
        {
            var chars = s.Value.ToCharArray();
            Array.Reverse(chars);
            return new LispString(new string(chars));
        }
        if (list is LispVector nv)
        {
            if (ReverseVectorStorage(nv)) return nv;
            int lo = 0, hi = nv.Length - 1;
            while (lo < hi)
            {
                var tmp = nv.ElementAt(lo);
                nv.SetElement(lo, nv.ElementAt(hi));
                nv.SetElement(hi, tmp);
                lo++; hi--;
            }
            return nv;
        }
        if (list is Cons)
        {
            LispObject prev = Nil.Instance;
            LispObject current = list;
            while (current is Cons c)
            {
                LispObject next = c.Cdr;
                c.Cdr = prev;
                prev = c;
                current = next;
            }
            if (current is not Nil)
                throw new LispErrorException(new LispTypeError("NREVERSE: not a proper list", current, Startup.Sym("LIST")));
            return prev;
        }
        throw new LispErrorException(new LispTypeError("NREVERSE: not a sequence", list));
    }

    /// <summary>A non-negative integer index as a long: a bignum counts as the largest long, since the
    /// list is walked only as far as it goes. Anything else is a TYPE-ERROR.</summary>
    private static long IndexLimit(string who, LispObject n)
    {
        if (n is Fixnum f && f.Value >= 0) return f.Value;
        if (n is Bignum b && b.Value.Sign > 0) return long.MaxValue;
        throw new LispErrorException(new LispTypeError($"{who}: index must be a non-negative integer", n, Startup.Sym("UNSIGNED-BYTE")));
    }

    public static LispObject Nth(LispObject n, LispObject list)
    {
        // Any non-negative integer: past the end of the list the answer is NIL, however large.
        long idx = IndexLimit("NTH", n);
        LispObject current = list;
        for (long i = 0; i < idx; i++)
        {
            if (current is Cons c) { current = c.Cdr; continue; }
            // Running out of list is NIL; running into a non-list is an error.
            // Walking off the end silently returned NIL for both, so (nth 1 7)
            // and (nth 2 '(1 . 2)) answered NIL instead of reporting the
            // argument -- the rest of the traversal family (CDR, NTHCDR,
            // COPY-LIST) already rejects it, as does SBCL.
            if (current is Nil) return Nil.Instance;
            throw new LispErrorException(new LispTypeError(
                $"NTH: not a list: {current}", current, Startup.Sym("LIST")));
        }
        if (current is Cons cc) return cc.Car;
        if (current is Nil) return Nil.Instance;
        throw new LispErrorException(new LispTypeError(
            $"NTH: not a list: {current}", current, Startup.Sym("LIST")));
    }

    public static LispObject Nthcdr(LispObject n, LispObject list)
    {
        long idx = IndexLimit("NTHCDR", n);
        LispObject current = list;
        for (long i = 0; i < idx; i++)
        {
            if (current is Cons c) current = c.Cdr;
            else if (current is Nil) return Nil.Instance;
            else throw new LispErrorException(new LispTypeError("NTHCDR: not a proper list", current, Startup.Sym("LIST")));
        }
        return current;
    }

    public static LispObject Last(LispObject list)
    {
        if (list is Nil) return Nil.Instance;
        // Same check as the CIL-STDLIB definition: a dotted list is fine, a
        // non-list is not (the walk below would hand the argument back).
        if (list is not Cons)
            throw new LispErrorException(new LispTypeError(
                $"LAST: not a list: {list}", list, Startup.Sym("LIST")));
        LispObject current = list;
        while (current is Cons c && c.Cdr is Cons)
            current = c.Cdr;
        return current;
    }

    /// <summary>(LAST list n) for a list and a non-negative fixnum count: the same two-pointer walk as the
    /// CIL-STDLIB definition, without its argument processing. Anything else is that definition's.</summary>
    public static LispObject LastN(LispObject list, LispObject n)
    {
        if (n is Fixnum f && f.Value >= 0 && (list is Cons || list is Nil))
        {
            LispObject lead = list;
            for (long i = f.Value; i > 0; i--)
            {
                if (lead is not Cons lc) return list;
                lead = lc.Cdr;
            }
            LispObject lag = list;
            while (lead is Cons c2)
            {
                lead = c2.Cdr;
                lag = ((Cons)lag).Cdr;
            }
            return lag;
        }
        return CoerceToFunction(Startup.Sym("LAST")).Invoke2(list, n);
    }

    /// <summary>Binary nconc helper: copies a then appends b (non-destructive).
    /// Used only by CLOS method combination. User-visible nconc is in cil-stdlib.lisp
    /// and is properly destructive per CL spec.</summary>
    public static LispObject Nconc2(LispObject a, LispObject b)
    {
        if (a is Nil) return b;
        if (b is Nil) return a;
        // Copy a to avoid creating circular lists when backquote splicing
        // shares list structure (e.g., SBCL's BINDING* macro)
        var head = new Cons(((Cons)a).Car, Nil.Instance);
        var tail = head;
        var cur = ((Cons)a).Cdr;
        while (cur is Cons c)
        {
            var newCell = new Cons(c.Car, Nil.Instance);
            tail.Cdr = newCell;
            tail = newCell;
            cur = c.Cdr;
        }
        tail.Cdr = b;
        return head;
    }

    /// <summary>True when LIST, which may be dotted, is circular (tortoise and hare).</summary>
    internal static bool IsCircularList(LispObject list)
    {
        LispObject slow = list, fast = list;
        while (fast is Cons f1 && f1.Cdr is Cons f2)
        {
            fast = f2.Cdr;
            slow = ((Cons)slow).Cdr;
            if (ReferenceEquals(slow, fast) && fast is Cons) return true;
        }
        return false;
    }

    public static LispObject Butlast(LispObject list)
    {
        if (list is Nil || list is not Cons) return Nil.Instance;
        if (IsCircularList(list))
            throw new LispErrorException(new LispTypeError("not a proper or dotted list: circular", list, Startup.Sym("LIST")));
        var head = new Cons(((Cons)list).Car, Nil.Instance);
        var tail = head;
        var cur = ((Cons)list).Cdr;
        while (cur is Cons c && c.Cdr is Cons)
        {
            var newCell = new Cons(c.Car, Nil.Instance);
            tail.Cdr = newCell;
            tail = newCell;
            cur = c.Cdr;
        }
        // If list has only one element, head was created but we should return NIL
        if (((Cons)list).Cdr is not Cons) return Nil.Instance;
        return head;
    }

    public static LispObject CopyList(LispObject list)
    {
        if (list is Nil) return Nil.Instance;
        if (list is not Cons first)
            throw new LispErrorException(new LispTypeError("COPY-LIST: not a list", list));
        var head = new Cons(first.Car, Nil.Instance);
        var tail = head;
        var current = first.Cdr;
        while (current is Cons c)
        {
            var newCons = new Cons(c.Car, Nil.Instance);
            tail.Cdr = newCons;
            tail = newCons;
            current = c.Cdr;
        }
        tail.Cdr = current; // preserve dotted pair
        return head;
    }

    /// <summary>COPY-TREE: every cons of TREE copied, atoms shared. The CDR chain is walked by a loop and only a CAR
    /// that is a cons recurses, so a long list nests no frame per element.</summary>
    public static LispObject CopyTree(LispObject tree)
        => tree is Cons first ? CopyTreeCons(first, 0) : tree;

    private static Cons CopyTreeCons(Cons first, int depth)
    {
        if (depth > 64) System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack();
        var head = new Cons(first.Car is Cons fa ? CopyTreeCons(fa, depth + 1) : first.Car, Nil.Instance);
        var tail = head;
        var current = first.Cdr;
        while (current is Cons c)
        {
            var cell = new Cons(c.Car is Cons ca ? CopyTreeCons(ca, depth + 1) : c.Car, Nil.Instance);
            tail.Cdr = cell;
            tail = cell;
            current = c.Cdr;
        }
        tail.Cdr = current; // a dotted tail is an atom, shared
        return head;
    }

    /// <summary>COPY-ALIST: a new list whose pairs are new conses with the same car and cdr; an element that is not a
    /// cons (NIL, say) is shared. A list that is not a proper list is a type error.</summary>
    public static LispObject CopyAlist(LispObject alist)
    {
        if (alist is Nil) return Nil.Instance;
        if (alist is not Cons first)
            throw new LispErrorException(new LispTypeError("COPY-ALIST: not a list", alist, Startup.Sym("LIST")));
        var head = new Cons(first.Car is Cons p0 ? new Cons(p0.Car, p0.Cdr) : first.Car, Nil.Instance);
        var tail = head;
        var current = first.Cdr;
        while (current is Cons c)
        {
            var cell = new Cons(c.Car is Cons p ? new Cons(p.Car, p.Cdr) : c.Car, Nil.Instance);
            tail.Cdr = cell;
            tail = cell;
            current = c.Cdr;
        }
        if (current is not Nil)
            throw new LispErrorException(new LispTypeError("COPY-ALIST: not a proper list", current, Startup.Sym("LIST")));
        return head;
    }

    /// <summary>True when EQL with ITEM (already a primary value) is identity:
    /// ITEM is neither a number nor a character. MEMBER's compiler-side
    /// callers look symbols up in constant lists, and going through the full
    /// EQL for every element was a few percent of a COMPILE-FILE.</summary>
    internal static bool EqlIsIdentity(LispObject item) =>
        IsSymbolObj(item) || item is not (Number or LispChar);

    // Exact-type tests of the sealed object classes. In ReadyToRun code `x is Cons` is a call through an import cell
    // (a helper), where `x.GetType() == typeof(Cons)` is a load and a compare of the method table; a loop of a runtime
    // function that runs as ReadyToRun code (before the tiering promotes it, or when it never does) pays the call at
    // every test. The JIT folds both to the same compare, so promoted code is unchanged.
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    internal static bool IsConsObj(LispObject o) => o != null && o.GetType() == typeof(Cons);
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    internal static bool ExactNil(LispObject o) => o != null && o.GetType() == typeof(Nil);
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    internal static bool IsFixObj(LispObject o) => o != null && o.GetType() == typeof(Fixnum);
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    internal static bool IsCharObj(LispObject o) => o != null && o.GetType() == typeof(LispChar);
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    internal static bool IsSymbolObj(LispObject o) => o != null && o.GetType() == typeof(Symbol);
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    internal static bool IsMvReturnObj(LispObject o) => o != null && o.GetType() == typeof(MvReturn);
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    internal static Cons AsCons(LispObject o) => System.Runtime.CompilerServices.Unsafe.As<Cons>(o);
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    internal static Fixnum AsFix(LispObject o) => System.Runtime.CompilerServices.Unsafe.As<Fixnum>(o);
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    internal static LispChar AsChar(LispObject o) => System.Runtime.CompilerServices.Unsafe.As<LispChar>(o);

    public static LispObject Member(LispObject item, LispObject list)
    {
        if (!ExactNil(list) && !IsConsObj(list))
            throw new LispErrorException(new LispTypeError("MEMBER: not a list", list, Startup.Sym("LIST")));
        var current = list;
        if (EqlIsIdentity(item = Primary(item)))
        {
            while (IsConsObj(current) && AsCons(current) is var c)
            {
                if (ReferenceEquals(item, c.Car) || IsMvReturnObj(c.Car) && ReferenceEquals(item, Primary(c.Car)))
                    return current;
                current = c.Cdr;
            }
        }
        else if (IsCharObj(item) && AsChar(item) is var itemChar)
        {
            // A character is EQL to a character of the same code: a value compare of the
            // element, with no pass through the general EQL.
            char code = itemChar.Value;
            while (IsConsObj(current) && AsCons(current) is var c)
            {
                var e = c.Car;
                if (ReferenceEquals(e, item) || (IsCharObj(e) ? AsChar(e).Value == code : IsMvReturnObj(e) && IsTrueEql(item, e)))
                    return current;
                current = c.Cdr;
            }
        }
        else if (IsFixObj(item) && AsFix(item) is var itemFix)
        {
            long v = itemFix.Value;
            while (IsConsObj(current) && AsCons(current) is var c)
            {
                var e = c.Car;
                if (IsFixObj(e) ? AsFix(e).Value == v : (ReferenceEquals(e, item) || IsMvReturnObj(e) && IsTrueEql(item, e)))
                    return current;
                current = c.Cdr;
            }
        }
        else
        {
            while (IsConsObj(current) && AsCons(current) is var c)
            {
                if (IsTrueEql(item, c.Car)) return current;
                current = c.Cdr;
            }
        }
        // Walking off a dotted list without finding the item is a type error --
        // this is where MEMBER learns the list was improper. MemberCore, which
        // the keyword-taking entries use, has always checked; this two-argument
        // entry (what the compiler emits for (member x l)) did not, so the set
        // functions built on it silently accepted a dotted second argument.
        if (current is not Nil)
            throw new LispErrorException(new LispTypeError("MEMBER: not a proper list", current, Startup.Sym("LIST")));
        return Nil.Instance;
    }

    public static LispObject Assoc(LispObject key, LispObject alist)
    {
        if (!ExactNil(alist) && !IsConsObj(alist))
            throw new LispErrorException(new LispTypeError("ASSOC: not a list", alist, Startup.Sym("LIST")));
        // A symbol is EQL to exactly itself, so the test is an identity
        // check. The tree-walk evaluator's environment is an alist keyed by
        // symbols, and it looks names up in it several times per form.
        key = Primary(key);
        bool symKey = IsSymbolObj(key);
        // A character or a fixnum key is EQL to the same value only: the car compares by value,
        // no pass through the general EQL.
        int kind = IsCharObj(key) ? 1 : IsFixObj(key) ? 2 : 0;
        long kval = kind == 1 ? AsChar(key).Value : kind == 2 ? AsFix(key).Value : 0;
        var current = alist;
        while (IsConsObj(current) && AsCons(current) is var c)
        {
            var entry = c.Car;
            if (!ExactNil(entry) && !IsConsObj(entry))
                throw new LispErrorException(new LispTypeError("ASSOC: alist entry is not a cons", entry, Startup.Sym("LIST")));
            if (IsConsObj(entry) && AsCons(entry) is var pair)
            {
                var pk = pair.Car;
                bool hit = kind == 1 ? (IsCharObj(pk) ? AsChar(pk).Value == kval : IsMvReturnObj(pk) && IsTrueEql(key, pk))
                         : kind == 2 ? (IsFixObj(pk) ? AsFix(pk).Value == kval : IsMvReturnObj(pk) && IsTrueEql(key, pk))
                         : symKey ? ReferenceEquals(key, Primary(pk)) : IsTrueEql(key, pk);
                if (hit) return pair;
            }
            current = c.Cdr;
        }
        if (current is not Nil)
            throw new LispErrorException(new LispTypeError("ASSOC: not a proper list", current, Startup.Sym("LIST")));
        return Nil.Instance;
    }

    /// <summary>(MEMBER item list :test #'CHAR=) and (... :test #'CHAR-EQUAL): CI says which. An
    /// argument that is not a character is CHAR=/CHAR-EQUAL's error, so a list that holds a
    /// non-character before the match, or an item that is not a character, takes the general
    /// entry (MEMBER with the test function) and raises it from there.</summary>
    public static LispObject MemberChar(LispObject item, LispObject list, LispObject ciArg)
    {
        bool ci = ciArg is not Nil;
        item = Primary(item);
        if (item is LispChar ic)
        {
            char ch = ic.Value;
            char fold = ci ? CharFoldCase(ic) : ch;
            var current = list;
            while (current is Cons c)
            {
                if (c.Car is not LispChar ec) break;
                if (ci ? CharFoldCase(ec) == fold : ec.Value == ch) return current;
                current = c.Cdr;
            }
            if (current is Nil) return Nil.Instance;
        }
        var kw = new ListKwArgs { Test = Startup.Sym(ci ? "CHAR-EQUAL" : "CHAR=").Function as LispFunction };
        return MemberCore(item, list, kw);
    }

    [ThreadStatic] public static long MemberEqualAtomHits;

    private static readonly ListKwArgs s_equalListKw = new ListKwArgs { IsEqualTest = true };

    /// <summary>(member item list :test #'equal) as a direct call. EQUAL of a character, a number or a
    /// symbol is EQL, so such an item is searched like the default test; any other item takes the
    /// general search with EQUAL.</summary>
    public static LispObject MemberEqual(LispObject item, LispObject list)
    {
        var p = Primary(item);
        if (p is LispChar || p is Fixnum || p is Symbol || p is Nil || p is T)
        {
            MemberEqualAtomHits++;
            var r = Member(p, list);
            MultipleValues.Alone(r);
            return r;
        }
        var g = MemberCore(item, list, s_equalListKw);
        MultipleValues.Alone(g);
        return g;
    }

    /// <summary>
    /// Fast path for (member item list :test #'eq): uses reference equality.
    /// </summary>
    public static LispObject MemberEq(LispObject item, LispObject list)
    {
        var current = list;
        // Only a fixnum item can be EQ to a different object; skip that test otherwise.
        if (item is Fixnum)
        {
            while (current is Cons c)
            {
                if (IsEqRef(item, c.Car)) return current;
                current = c.Cdr;
            }
            return Nil.Instance;
        }
        while (current is Cons c)
        {
            if (ReferenceEquals(item, c.Car)) return current;
            current = c.Cdr;
        }
        return Nil.Instance;
    }

    /// <summary>
    /// Fast path for (assoc key alist :test #'eq): uses reference equality.
    /// </summary>
    public static LispObject AssocEq(LispObject key, LispObject alist)
    {
        var current = alist;
        if (key is Fixnum)
        {
            while (current is Cons c)
            {
                if (c.Car is Cons pair && IsEqRef(key, pair.Car))
                    return pair;
                current = c.Cdr;
            }
            return Nil.Instance;
        }
        while (current is Cons c)
        {
            if (c.Car is Cons pair && ReferenceEquals(key, pair.Car))
                return pair;
            current = c.Cdr;
        }
        return Nil.Instance;
    }

    // Compound accessors
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static LispObject Cadr(LispObject obj) => Car(Cdr(obj));
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static LispObject Cddr(LispObject obj) => Cdr(Cdr(obj));
    public static LispObject Caar(LispObject obj) => Car(Car(obj));
    public static LispObject Cdar(LispObject obj) => Cdr(Car(obj));
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static LispObject Caddr(LispObject obj) => Car(Cdr(Cdr(obj)));

    // --- Plist operations ---

    /// <summary>(GETF plist indicator) -- the two-argument shape, so the call does
    /// not build an args array just to supply the NIL default.</summary>
    // Entries the compiler calls directly (GETF is overloaded, and the emitter's method table
    // keys on a name).
    public static LispObject GetfNoDefault(LispObject plist, LispObject indicator) =>
        Getf(plist, indicator, Nil.Instance);
    public static LispObject GetfDefault(LispObject plist, LispObject indicator, LispObject defaultVal) =>
        Getf(plist, indicator, defaultVal);

    public static LispObject Getf(LispObject plist, LispObject indicator) =>
        Getf(plist, indicator, Nil.Instance);

    public static LispObject Getf(LispObject plist, LispObject indicator, LispObject defaultVal)
    {
        var cur = plist;
        while (cur is Cons c1)
        {
            if (c1.Cdr is not Cons c2)
                throw new LispErrorException(new LispTypeError($"GETF: not a proper plist {FormatObject(plist, true)}, bad tail", c1.Cdr, Startup.Sym("CONS")));
            if (IsTrueEq(c1.Car, indicator))
                return c2.Car;
            cur = c2.Cdr;
        }
        if (cur is not Nil)
            throw new LispErrorException(new LispTypeError($"GETF: not a proper plist {FormatObject(plist, true)}, bad tail", cur, Startup.Sym("CONS")));
        return defaultVal;
    }

    public static LispObject Putf(LispObject plist, LispObject indicator, LispObject value)
    {
        // Returns a new plist with indicator set to value.
        // If indicator already exists, replace its value.
        var cur = plist;
        while (cur is Cons c1 && c1.Cdr is Cons c2)
        {
            if (IsTrueEq(c1.Car, indicator))
            {
                c2.Car = value; // destructive update
                return plist;
            }
            cur = c2.Cdr;
        }
        // Not found: cons indicator and value onto front
        return new Cons(indicator, new Cons(value, plist));
    }

    // --- &key codegen helper ---

    public static LispObject? FindKeyArg(LispObject[] args, int startIndex, string keyName)
    {
        for (int i = startIndex; i < args.Length - 1; i += 2)
        {
            if (args[i] is Symbol sym && sym.Name == keyName && sym.HomePackage?.Name == "KEYWORD")
                return args[i + 1];
        }
        return null; // C# null = not found (distinct from Nil.Instance)
    }

    /// <summary>FindKeyArg for a keyword symbol the caller has in hand: keywords are interned,
    /// so the match is by identity, which is a reference compare per argument pair rather
    /// than a string compare.</summary>
    public static LispObject? FindKeyArgSym(LispObject[] args, int startIndex, LispObject keyword)
    {
        for (int i = startIndex; i < args.Length - 1; i += 2)
            if (ReferenceEquals(args[i], keyword))
                return args[i + 1];
        return null;
    }

    /// <summary>Find keyword arg by exact symbol identity (name + package) for explicit keyword specs like ((foo bar) default).</summary>
    public static LispObject? FindKeyArgByName(LispObject[] args, int startIndex, string keyName, string packageName)
    {
        for (int i = startIndex; i < args.Length - 1; i += 2)
        {
            if (args[i] is Symbol sym && sym.Name == keyName &&
                (packageName == "" ? sym.HomePackage == null : sym.HomePackage?.Name == packageName))
                return args[i + 1];
        }
        return null;
    }

    // --- Load-time-value slots ---
    // Two storage paths:
    //   1. Per-module (namespaced): FASLs compiled with *current-module-id* bound use
    //      _ltvSlotsPerModule[moduleId][slotId].  Each FASL has a unique moduleId so
    //      cross-run LTV slot ID collisions are impossible.
    //   2. Legacy (global): FASLs compiled without module context (old FASLs, eval, compile).
    // ConcurrentDictionary: parallel load of load-time-value-bearing FASLs writes
    // these slot tables concurrently; a plain Dictionary corrupts under that.
    private static System.Collections.Concurrent.ConcurrentDictionary<int, LispObject>? _lz__ltvSlots;
    private static System.Collections.Concurrent.ConcurrentDictionary<int, LispObject> _ltvSlots => System.Threading.Volatile.Read(ref _lz__ltvSlots) ?? System.Threading.Interlocked.CompareExchange(ref _lz__ltvSlots, new(), null) ?? _lz__ltvSlots!;
    private static System.Collections.Concurrent.ConcurrentDictionary<string, System.Collections.Concurrent.ConcurrentDictionary<int, LispObject>>? _lz__ltvSlotsPerModule;
    private static System.Collections.Concurrent.ConcurrentDictionary<string, System.Collections.Concurrent.ConcurrentDictionary<int, LispObject>> _ltvSlotsPerModule => System.Threading.Volatile.Read(ref _lz__ltvSlotsPerModule) ?? System.Threading.Interlocked.CompareExchange(ref _lz__ltvSlotsPerModule, new(), null) ?? _lz__ltvSlotsPerModule!;
    private static int _ltvNextId;

    public static int AllocateLtvSlot() => Interlocked.Increment(ref _ltvNextId);
    // The compiler's LOAD-TIME-VALUE slot ids (%NEXT-LTV-ID).
    internal static long _compilerLtvCounter;
    public static int MaxLtvId => _ltvNextId;

    // Legacy API (global slots)
    public static LispObject GetLtvSlot(int id)
    {
        return _ltvSlots.TryGetValue(id, out var val) ? val : Nil.Instance;
    }

    public static void SetLtvSlot(int id, LispObject value)
    {
        _ltvSlots[id] = value;
        if (id >= _ltvNextId)
            _ltvNextId = id + 1;
    }

    public static bool HasLtvSlot(int id) => _ltvSlots.ContainsKey(id);

    // Per-module API (namespaced by FASL module ID)
    public static bool HasLtvSlotIn(string moduleId, int id)
    {
        return _ltvSlotsPerModule.TryGetValue(moduleId, out var slots) && slots.ContainsKey(id);
    }

    public static LispObject GetLtvSlotIn(string moduleId, int id)
    {
        if (_ltvSlotsPerModule.TryGetValue(moduleId, out var slots) && slots.TryGetValue(id, out var v))
            return v;
        return Nil.Instance;
    }

    public static void SetLtvSlotIn(string moduleId, int id, LispObject value)
    {
        var slots = _ltvSlotsPerModule.GetOrAdd(moduleId,
            static _ => new System.Collections.Concurrent.ConcurrentDictionary<int, LispObject>());
        slots[id] = value;
    }

    // --- Multiple values ---

    public static LispObject MultipleValuesList()
    {
        var vals = MultipleValues.Get();
        return List(vals);
    }

    public static LispObject MultipleValuesList1(LispObject primary)
    {
        // Stack-based path: MvReturn carries all values directly
        if (primary is MvReturn mv)
        {
            MultipleValues.Reset(); // Consume MV state
            // Cons the list straight from the values. TOARRAY would build an array for
            // the inline shapes only for LIST to walk it and drop it again.
            LispObject list = Nil.Instance;
            for (int i = mv.Count - 1; i >= 0; i--) list = new Cons(mv[i], list);
            return list;
        }

        // Values a capture-mode return put in the bind snapshot.
        var snap = MultipleValues.TakeSnap(primary, out int sn);
        if (snap != null)
        {
            LispObject list = Nil.Instance;
            for (int i = sn - 1; i >= 0; i--) list = new Cons(snap[i], list);
            return list;
        }

        // Thread-state path: the values a callee published without an MvReturn
        // (a pair or an array), consed straight out of the state rather than
        // copied into an array first.
        int count = MultipleValues.OwnCount(primary);
        LispObject result;
        if (count > 0)
        {
            result = Nil.Instance;
            for (int i = count - 1; i >= 0; i--) result = new Cons(MultipleValues.OwnNth(i), result);
        }
        else if (count == 0)
            result = Nil.Instance;
        else
            result = new Cons(primary, Nil.Instance); // not this call's state: one value
        // Consume MV state so it doesn't leak to outer multiple-value-list
        MultipleValues.Reset();
        return result;
    }

    // --- Rest args ---

    public static LispObject CollectRestArgs(LispObject[] args, int startIndex)
    {
        LispObject result = Nil.Instance;
        for (int i = args.Length - 1; i >= startIndex; i--)
            result = new Cons(args[i], result);
        return result;
    }

    // --- Apply / Funcall ---

    public static LispObject Apply(LispObject func, LispObject argList)
    {
        var fn = CoerceToFunctionFor(func, "APPLY");
        // Walk once to learn the length. Collecting into a List<> and calling
        // ToArray cost three objects for a length that the walk already knows: the
        // List, its power-of-two backing array, and the copy. Nothing user-defined
        // runs during the walk, so counting first is free.
        int n = ApplyTailLength(argList);
        // Small arities go through the positional entries, which is what makes the
        // same call written as FUNCALL allocate nothing: when the callee has a direct
        // delegate there is no argument array at all. When it does not, InvokeN falls
        // back to InvokeSlow with the array these would have built anyway.
        // The cut is at 4: Invoke5..8 build a frame array of their own for a named
        // callee, so the saving past 4 is partial, and APPLY with that many spread
        // arguments is not a shape callers write.
        if (n <= 4)
        {
            var c0 = argList as Cons;
            switch (n)
            {
                case 0: return fn.Invoke0();
                case 1: return fn.Invoke1(c0!.Car);
                case 2:
                {
                    var c1 = (Cons)c0!.Cdr;
                    return fn.Invoke2(c0.Car, c1.Car);
                }
                case 3:
                {
                    var c1 = (Cons)c0!.Cdr; var c2 = (Cons)c1.Cdr;
                    return fn.Invoke3(c0.Car, c1.Car, c2.Car);
                }
                case 4:
                {
                    var c1 = (Cons)c0!.Cdr; var c2 = (Cons)c1.Cdr; var c3 = (Cons)c2.Cdr;
                    return fn.Invoke4(c0.Car, c1.Car, c2.Car, c3.Car);
                }
            }
        }
        var args = new LispObject[n];
        FillFromList(args, 0, argList, n);
        return fn.Invoke(args);
    }

    /// <summary>APPLY with one fixed argument ahead of the list: (APPLY F A LIST).
    /// The compiler used to rewrite this to (APPLY F (LIST* A LIST)), which conses a
    /// fresh prefix cell per call for a list that APPLY then immediately walks apart
    /// again. Passing the fixed arguments positionally makes (APPLY F A LIST) cost
    /// what (APPLY F LIST) costs.</summary>
    public static LispObject ApplySpread1(LispObject func, LispObject a, LispObject argList)
    {
        var fn = CoerceToFunctionFor(func, "APPLY");
        int n = ApplyTailLength(argList);
        switch (n)
        {
            case 0: return fn.Invoke1(a);
            case 1: return fn.Invoke2(a, ((Cons)argList).Car);
            case 2:
            {
                var c0 = (Cons)argList; var c1 = (Cons)c0.Cdr;
                return fn.Invoke3(a, c0.Car, c1.Car);
            }
            case 3:
            {
                var c0 = (Cons)argList; var c1 = (Cons)c0.Cdr; var c2 = (Cons)c1.Cdr;
                return fn.Invoke4(a, c0.Car, c1.Car, c2.Car);
            }
            case 4:
            {
                var c0 = (Cons)argList; var c1 = (Cons)c0.Cdr; var c2 = (Cons)c1.Cdr;
                var c3 = (Cons)c2.Cdr;
                return fn.Invoke5(a, c0.Car, c1.Car, c2.Car, c3.Car);
            }
        }
        var args = new LispObject[n + 1];
        args[0] = a;
        FillFromList(args, 1, argList, n);
        return fn.Invoke(args);
    }

    /// <summary>APPLY, APPLYSPREAD1 and APPLYSPREAD2 with the caller's value mode
    /// (MultipleValues.TakeMode), handed to the callee when it gets at most four
    /// arguments.</summary>
    /// <summary>(APPLY F A... REST) where REST is the &amp;REST variable of the calling function
    /// that this function would have built a list for: the arguments are taken from the
    /// calling function's own argument array from START on, so no list is made and no
    /// list is walked. FIXED is the array of the leading arguments, or null.</summary>
    public static LispObject ApplyArgs(LispObject func, LispObject[]? fixedArgs, LispObject[] rest, int start)
    {
        var fn = CoerceToFunctionFor(func, "APPLY");
        int nf = fixedArgs == null ? 0 : fixedArgs.Length;
        int nr = rest.Length > start ? rest.Length - start : 0;
        if (nf == 0)
        {
            switch (nr)
            {
                case 0: return fn.Invoke0();
                case 1: return fn.Invoke1(rest[start]);
                case 2: return fn.Invoke2(rest[start], rest[start + 1]);
                case 3: return fn.Invoke3(rest[start], rest[start + 1], rest[start + 2]);
                case 4: return fn.Invoke4(rest[start], rest[start + 1], rest[start + 2], rest[start + 3]);
            }
        }
        if (nf + nr <= 4)
        {
            // Few arguments: the callee's own fixed-arity entry, no array of the combined list.
            LispObject a0 = null!, a1 = null!, a2 = null!, a3 = null!;
            for (int i = 0; i < nf + nr; i++)
            {
                var v = i < nf ? fixedArgs![i] : rest[start + i - nf];
                if (i == 0) a0 = v; else if (i == 1) a1 = v; else if (i == 2) a2 = v; else a3 = v;
            }
            switch (nf + nr)
            {
                case 0: return fn.Invoke0();
                case 1: return fn.Invoke1(a0);
                case 2: return fn.Invoke2(a0, a1);
                case 3: return fn.Invoke3(a0, a1, a2);
                default: return fn.Invoke4(a0, a1, a2, a3);
            }
        }
        var all = new LispObject[nf + nr];
        if (nf > 0) Array.Copy(fixedArgs!, all, nf);
        if (nr > 0) Array.Copy(rest, start, all, nf, nr);
        return fn.Invoke(all);
    }

    internal static int ListLengthForValuesList(LispObject list)
    {
        int n = 0;
        var cur = list;
        while (cur is Cons c) { n++; cur = c.Cdr; }
        if (cur is not Nil)
            throw new LispErrorException(new LispTypeError("VALUES-LIST: not a proper list", list));
        return n;
    }

    /// <summary>(MULTIPLE-VALUE-CALL F (VALUES-LIST LIST) (VALUES-LIST REST)), REST taken from the frame's
    /// argument array from START (or in front of LIST when RESTFIRST): the elements go to F's own
    /// fixed-arity entry when there are four or fewer.</summary>
    public static LispObject ApplyListRest(LispObject func, LispObject list, LispObject[] rest, int start, int restFirst)
    {
        var fn = CoerceToFunctionFor(func, "APPLY");
        int nl = ListLengthForValuesList(list);
        int nr = rest.Length > start ? rest.Length - start : 0;
        int n = nl + nr;
        if (n <= 4)
        {
            LispObject a0 = null!, a1 = null!, a2 = null!, a3 = null!;
            int k = 0;
            void Put(LispObject v) { if (k == 0) a0 = v; else if (k == 1) a1 = v; else if (k == 2) a2 = v; else a3 = v; k++; }
            if (restFirst != 0) for (int i = 0; i < nr; i++) Put(rest[start + i]);
            for (var cur = list; cur is Cons c; cur = c.Cdr) Put(c.Car);
            if (restFirst == 0) for (int i = 0; i < nr; i++) Put(rest[start + i]);
            switch (n)
            {
                case 0: return fn.Invoke0();
                case 1: return fn.Invoke1(a0);
                case 2: return fn.Invoke2(a0, a1);
                case 3: return fn.Invoke3(a0, a1, a2);
                default: return fn.Invoke4(a0, a1, a2, a3);
            }
        }
        var all = new LispObject[n];
        int p = 0;
        if (restFirst != 0) { Array.Copy(rest, start, all, 0, nr); p = nr; }
        for (var cur = list; cur is Cons c; cur = c.Cdr) all[p++] = c.Car;
        if (restFirst == 0) Array.Copy(rest, start, all, p, nr);
        return fn.Invoke(all);
    }

    public static LispObject ApplyListRestM(LispObject func, LispObject list, LispObject[] rest, int start, int restFirst, int mode)
    {
        var fn = CoerceToFunctionFor(func, "APPLY");
        int nl = ListLengthForValuesList(list);
        int nr = rest.Length > start ? rest.Length - start : 0;
        int n = nl + nr;
        if (n <= 4)
        {
            LispObject a0 = null!, a1 = null!, a2 = null!, a3 = null!;
            int k = 0;
            void Put(LispObject v) { if (k == 0) a0 = v; else if (k == 1) a1 = v; else if (k == 2) a2 = v; else a3 = v; k++; }
            if (restFirst != 0) for (int i = 0; i < nr; i++) Put(rest[start + i]);
            for (var cur = list; cur is Cons c; cur = c.Cdr) Put(c.Car);
            if (restFirst == 0) for (int i = 0; i < nr; i++) Put(rest[start + i]);
            switch (n)
            {
                case 0: return fn.Invoke0M(mode);
                case 1: return fn.Invoke1M(a0, mode);
                case 2: return fn.Invoke2M(a0, a1, mode);
                case 3: return fn.Invoke3M(a0, a1, a2, mode);
                default: return fn.Invoke4M(a0, a1, a2, a3, mode);
            }
        }
        return ApplyListRest(fn, list, rest, start, restFirst);
    }

    /// <summary>ApplyArgs with one fixed argument passed directly (no array for it).</summary>
    public static LispObject ApplyArgs1(LispObject func, LispObject a0, LispObject[] rest, int start)
    {
        int nr = rest.Length > start ? rest.Length - start : 0;
        if (nr <= 3)
        {
            var fn = CoerceToFunctionFor(func, "APPLY");
            switch (nr)
            {
                case 0: return fn.Invoke1(a0);
                case 1: return fn.Invoke2(a0, rest[start]);
                case 2: return fn.Invoke3(a0, rest[start], rest[start + 1]);
                default: return fn.Invoke4(a0, rest[start], rest[start + 1], rest[start + 2]);
            }
        }
        return ApplyArgs(func, new[] { a0 }, rest, start);
    }

    public static LispObject ApplyArgs1M(LispObject func, LispObject a0, LispObject[] rest, int start, int mode)
    {
        int nr = rest.Length > start ? rest.Length - start : 0;
        if (nr <= 3)
        {
            var fn = CoerceToFunctionFor(func, "APPLY");
            switch (nr)
            {
                case 0: return fn.Invoke1M(a0, mode);
                case 1: return fn.Invoke2M(a0, rest[start], mode);
                case 2: return fn.Invoke3M(a0, rest[start], rest[start + 1], mode);
                default: return fn.Invoke4M(a0, rest[start], rest[start + 1], rest[start + 2], mode);
            }
        }
        return ApplyArgs(func, new[] { a0 }, rest, start);
    }


    /// <summary>ApplyArgs with two or three fixed arguments passed directly (no array for them).</summary>
    public static LispObject ApplyArgs2(LispObject func, LispObject a0, LispObject a1, LispObject[] rest, int start)
    {
        int nr = rest.Length > start ? rest.Length - start : 0;
        if (nr <= 2)
        {
            var fn = CoerceToFunctionFor(func, "APPLY");
            switch (nr)
            {
                case 0: return fn.Invoke2(a0, a1);
                case 1: return fn.Invoke3(a0, a1, rest[start]);
                default: return fn.Invoke4(a0, a1, rest[start], rest[start + 1]);
            }
        }
        return ApplyArgs(func, new[] { a0, a1 }, rest, start);
    }

    public static LispObject ApplyArgs2M(LispObject func, LispObject a0, LispObject a1, LispObject[] rest, int start, int mode)
    {
        int nr = rest.Length > start ? rest.Length - start : 0;
        if (nr <= 2)
        {
            var fn = CoerceToFunctionFor(func, "APPLY");
            switch (nr)
            {
                case 0: return fn.Invoke2M(a0, a1, mode);
                case 1: return fn.Invoke3M(a0, a1, rest[start], mode);
                default: return fn.Invoke4M(a0, a1, rest[start], rest[start + 1], mode);
            }
        }
        return ApplyArgs(func, new[] { a0, a1 }, rest, start);
    }

    public static LispObject ApplyArgs3(LispObject func, LispObject a0, LispObject a1, LispObject a2, LispObject[] rest, int start)
    {
        int nr = rest.Length > start ? rest.Length - start : 0;
        if (nr <= 1)
        {
            var fn = CoerceToFunctionFor(func, "APPLY");
            return nr == 0 ? fn.Invoke3(a0, a1, a2) : fn.Invoke4(a0, a1, a2, rest[start]);
        }
        return ApplyArgs(func, new[] { a0, a1, a2 }, rest, start);
    }

    public static LispObject ApplyArgs3M(LispObject func, LispObject a0, LispObject a1, LispObject a2, LispObject[] rest, int start, int mode)
    {
        int nr = rest.Length > start ? rest.Length - start : 0;
        if (nr <= 1)
        {
            var fn = CoerceToFunctionFor(func, "APPLY");
            return nr == 0 ? fn.Invoke3M(a0, a1, a2, mode) : fn.Invoke4M(a0, a1, a2, rest[start], mode);
        }
        return ApplyArgs(func, new[] { a0, a1, a2 }, rest, start);
    }
    /// <summary>ApplyArgs for a call site that takes the callee's value mode.</summary>
    public static LispObject ApplyArgsM(LispObject func, LispObject[]? fixedArgs, LispObject[] rest, int start, int mode)
    {
        var fn = CoerceToFunctionFor(func, "APPLY");
        int nf = fixedArgs == null ? 0 : fixedArgs.Length;
        int nr = rest.Length > start ? rest.Length - start : 0;
        if (nf == 0)
        {
            switch (nr)
            {
                case 0: return fn.Invoke0M(mode);
                case 1: return fn.Invoke1M(rest[start], mode);
                case 2: return fn.Invoke2M(rest[start], rest[start + 1], mode);
                case 3: return fn.Invoke3M(rest[start], rest[start + 1], rest[start + 2], mode);
                case 4: return fn.Invoke4M(rest[start], rest[start + 1], rest[start + 2], rest[start + 3], mode);
            }
        }
        if (nf + nr <= 4)
        {
            LispObject a0 = null!, a1 = null!, a2 = null!, a3 = null!;
            for (int i = 0; i < nf + nr; i++)
            {
                var v = i < nf ? fixedArgs![i] : rest[start + i - nf];
                if (i == 0) a0 = v; else if (i == 1) a1 = v; else if (i == 2) a2 = v; else a3 = v;
            }
            switch (nf + nr)
            {
                case 0: return fn.Invoke0M(mode);
                case 1: return fn.Invoke1M(a0, mode);
                case 2: return fn.Invoke2M(a0, a1, mode);
                case 3: return fn.Invoke3M(a0, a1, a2, mode);
                default: return fn.Invoke4M(a0, a1, a2, a3, mode);
            }
        }
        return ApplyArgs(fn, fixedArgs, rest, start);
    }

    public static LispObject ApplyM(LispObject func, LispObject argList, int mode)
    {
        var fn = CoerceToFunctionFor(func, "APPLY");
        switch (ApplyTailLength(argList))
        {
            case 0: return fn.Invoke0M(mode);
            case 1: return fn.Invoke1M(((Cons)argList).Car, mode);
            case 2:
            {
                var c0 = (Cons)argList; var c1 = (Cons)c0.Cdr;
                return fn.Invoke2M(c0.Car, c1.Car, mode);
            }
            case 3:
            {
                var c0 = (Cons)argList; var c1 = (Cons)c0.Cdr; var c2 = (Cons)c1.Cdr;
                return fn.Invoke3M(c0.Car, c1.Car, c2.Car, mode);
            }
            case 4:
            {
                var c0 = (Cons)argList; var c1 = (Cons)c0.Cdr; var c2 = (Cons)c1.Cdr; var c3 = (Cons)c2.Cdr;
                return fn.Invoke4M(c0.Car, c1.Car, c2.Car, c3.Car, mode);
            }
        }
        return Apply(fn, argList);
    }

    public static LispObject ApplySpread1M(LispObject func, LispObject a, LispObject argList, int mode)
    {
        var fn = CoerceToFunctionFor(func, "APPLY");
        switch (ApplyTailLength(argList))
        {
            case 0: return fn.Invoke1M(a, mode);
            case 1: return fn.Invoke2M(a, ((Cons)argList).Car, mode);
            case 2:
            {
                var c0 = (Cons)argList; var c1 = (Cons)c0.Cdr;
                return fn.Invoke3M(a, c0.Car, c1.Car, mode);
            }
            case 3:
            {
                var c0 = (Cons)argList; var c1 = (Cons)c0.Cdr; var c2 = (Cons)c1.Cdr;
                return fn.Invoke4M(a, c0.Car, c1.Car, c2.Car, mode);
            }
            case 4:
            {
                var c0 = (Cons)argList; var c1 = (Cons)c0.Cdr; var c2 = (Cons)c1.Cdr;
                var c3 = (Cons)c2.Cdr;
                return fn.Invoke5M(a, c0.Car, c1.Car, c2.Car, c3.Car, mode);
            }
        }
        return ApplySpread1(fn, a, argList);
    }

    public static LispObject ApplySpread2M(LispObject func, LispObject a, LispObject b,
                                           LispObject argList, int mode)
    {
        var fn = CoerceToFunctionFor(func, "APPLY");
        switch (ApplyTailLength(argList))
        {
            case 0: return fn.Invoke2M(a, b, mode);
            case 1: return fn.Invoke3M(a, b, ((Cons)argList).Car, mode);
            case 2:
            {
                var c0 = (Cons)argList; var c1 = (Cons)c0.Cdr;
                return fn.Invoke4M(a, b, c0.Car, c1.Car, mode);
            }
            case 3:
            {
                var c0 = (Cons)argList; var c1 = (Cons)c0.Cdr; var c2 = (Cons)c1.Cdr;
                return fn.Invoke5M(a, b, c0.Car, c1.Car, c2.Car, mode);
            }
        }
        return ApplySpread2(fn, a, b, argList);
    }

    /// <summary>APPLY with two fixed arguments ahead of the list. See APPLYSPREAD1.</summary>
    public static LispObject ApplySpread2(LispObject func, LispObject a, LispObject b,
                                          LispObject argList)
    {
        var fn = CoerceToFunctionFor(func, "APPLY");
        int n = ApplyTailLength(argList);
        switch (n)
        {
            case 0: return fn.Invoke2(a, b);
            case 1: return fn.Invoke3(a, b, ((Cons)argList).Car);
            case 2:
            {
                var c0 = (Cons)argList; var c1 = (Cons)c0.Cdr;
                return fn.Invoke4(a, b, c0.Car, c1.Car);
            }
            case 3:
            {
                var c0 = (Cons)argList; var c1 = (Cons)c0.Cdr; var c2 = (Cons)c1.Cdr;
                return fn.Invoke5(a, b, c0.Car, c1.Car, c2.Car);
            }
        }
        var args = new LispObject[n + 2];
        args[0] = a;
        args[1] = b;
        FillFromList(args, 2, argList, n);
        return fn.Invoke(args);
    }

    /// <summary>Length of APPLY's last argument, signalling if it is not a proper list.
    /// Shared so the spread entries report the same condition, naming the same object,
    /// as plain APPLY.</summary>
    private static int ApplyTailLength(LispObject argList)
    {
        int n = 0;
        for (var cur = argList; ; )
        {
            if (cur is Cons c) { n++; cur = c.Cdr; continue; }
            if (cur is not Nil)
                throw new LispErrorException(new LispTypeError(
                    "APPLY: last argument is not a proper list", argList, Startup.Sym("LIST")));
            return n;
        }
    }

    private static void FillFromList(LispObject[] args, int start, LispObject list, int n)
    {
        // Through a span: storing into an array parameter of a non-sealed element type makes the JIT check the
        // array's runtime type against every stored object (a Cons or a Fixnum is not exactly LispObject), a slow
        // helper call per element. A span checks the array type once.
        var span = args.AsSpan(start, n);
        var cur = list;
        for (int i = 0; i < span.Length; i++) { var c = (Cons)cur; span[i] = c.Car; cur = c.Cdr; }
    }

    // CL special operators: fdefinition on these should not throw; they are fbound
    public static readonly HashSet<string> _specialOperators = new(StringComparer.Ordinal)
    {
        "BLOCK", "CATCH", "EVAL-WHEN", "FLET", "FUNCTION", "GO", "IF", "LABELS",
        "LET", "LET*", "LOAD-TIME-VALUE", "LOCALLY", "MACROLET", "MULTIPLE-VALUE-CALL",
        "MULTIPLE-VALUE-PROG1", "PROGN", "PROGV", "QUOTE", "RETURN-FROM", "SETQ",
        "SYMBOL-MACROLET", "TAGBODY", "THE", "THROW", "UNWIND-PROTECT"
    };

    // A special operator is one of the 25 COMMON-LISP symbols above. A symbol
    // that merely shares the name (a SHADOWed LABELS, say) is not one.
    internal static bool IsSpecialOperator(Symbol sym)
        => sym.HomePackage == Startup.CL && _specialOperators.Contains(sym.Name);

    /// <summary>For a function name (SETF X) with X a symbol (NIL and T included,
    /// which have their own classes), the symbol X; otherwise null.</summary>
    internal static Symbol? SetfNameTarget(LispObject name)
    {
        if (name is Cons c && c.Car is Symbol setfKw && setfKw.Name == "SETF"
            && c.Cdr is Cons rest && rest.Cdr is Nil)
            return rest.Car switch
            {
                Symbol s => s,
                Nil => Startup.NIL_SYM,
                T => Startup.T_SYM,
                _ => null
            };
        return null;
    }

    public static LispObject Fdefinition(LispObject name)
    {
        // Handle (setf sym) names: sym.SetfFunction is authoritative.
        if (SetfNameTarget(name) is Symbol setfTarget)
        {
            if (setfTarget.SetfFunction is LispFunction setfFn) return setfFn;
            return UndefinedFunctionError(name);
        }
        // Any other cons is not a valid function name: signal type-error (CLHS).
        if (name is Cons)
            throw new LispErrorException(new LispTypeError(
                "FDEFINITION: not a valid function name (expected symbol or (setf symbol))", name,
                List(Startup.Sym("OR"), Startup.Sym("SYMBOL"), List(Startup.Sym("CONS"), List(Startup.Sym("EQL"), Startup.Sym("SETF")), List(Startup.Sym("CONS"), Startup.Sym("SYMBOL"), Startup.Sym("NULL"))))));
        var sym = GetSymbol(name, "FDEFINITION");
        if (sym.Function is LispFunction fn) return fn;
        // Check macro table before erroring
        if (_macroFunctions.TryGetValue(sym, out var mfn)) return mfn;
        // Special operators are fbound: return a stub rather than erroring
        if (IsSpecialOperator(sym))
            return SpecialOperatorFunction(sym);
        return UndefinedFunctionError(sym);
    }

    /// <summary>SYMBOL-FUNCTION: like FDEFINITION but only accepts symbols.</summary>
    public static LispObject SymbolFunction(LispObject name)
    {
        // NIL and T are symbols too; they are represented by their own classes.
        if (name is not Symbol && name is not Nil && name is not T)
            throw new LispErrorException(new LispTypeError(
                "SYMBOL-FUNCTION: argument must be a symbol", name));
        var sym = GetSymbol(name, "SYMBOL-FUNCTION");
        if (sym.Function is LispFunction fn) return fn;
        if (_macroFunctions.TryGetValue(sym, out var mfn)) return mfn;
        if (IsSpecialOperator(sym)) return SpecialOperatorFunction(sym);
        return UndefinedFunctionError(sym);
    }

    // Apart from SymbolFunction: the lambda captures SYM, and a capture in the method
    // that holds it allocates the closure object on every call.
    private static LispObject SpecialOperatorFunction(Symbol sym)
        => new LispFunction(_ => throw new LispErrorException(
            new LispError($"Cannot call special operator {sym.Name} as a function")), sym.Name);

    public static LispObject SpecialOperatorP(LispObject name)
    {
        var sym = GetSymbol(name, "SPECIAL-OPERATOR-P");
        return IsSpecialOperator(sym) ? T.Instance : Nil.Instance;
    }

    // Get the canonical string key for a function name (symbol or (setf sym))
    internal static string GetFunctionNameKey(LispObject name, string fn)
    {
        if (name is Symbol sym) return sym.Name;
        if (SetfNameTarget(name) is Symbol target)
            return $"(SETF {target.Name})";
        throw new LispErrorException(new LispTypeError($"{fn}: not a valid function name", name));
    }

    internal static void RemoveCompilerMacro(Symbol sym)
    {
        foreach (var pkgName in new[] { "DOTCL-INTERNAL", "DOTCL.CIL-COMPILER" })
        {
            var pkg = Package.FindPackage(pkgName);
            if (pkg != null)
            {
                var (macrosSym, status) = pkg.FindSymbol("*MACROS*");
                if (macrosSym != null && status != SymbolStatus.None
                    && macrosSym.Value is LispHashTable macrosTable)
                {
                    // *macros* is keyed by SYMBOL identity (eq test): matching
                    // %REGISTER-MACRO-FUNCTION-RT (macrosTable.Set(sym, ...)) and
                    // Startup.LookupCompilerMacro (TryGet(sym)). Removing by a
                    // LispString of the name left the symbol-keyed entry intact, so
                    // FBOUNDP/MACRO-FUNCTION still saw the macro after FMAKUNBOUND on
                    // a gensym macro (ANSI FMAKUNBOUND.3).
                    macrosTable.Remove(sym);
                    break;
                }
            }
        }
    }

    public static LispObject Fmakunbound(LispObject name)
    {
        // (setf sym) form: clear SetfFunction on the target symbol.
        if (SetfNameTarget(name) is Symbol ftarget)
        {
            ftarget.SetfFunction = null;
            // A later DEFGENERIC of the name makes a new generic function, not the old one with its methods.
            RemoveGfRegistryEntry(ftarget, isSetf: true);
            ForgetFunctionSources(ftarget, setf: true);
            return name;
        }
        if (name is Cons)
            throw new LispErrorException(new LispTypeError("FMAKUNBOUND: not a valid function name", name));
        var sym = GetSymbol(name, "FMAKUNBOUND");
        sym.Function = null;
        RemoveGfRegistryEntry(sym);
        UnregisterMacroFunction(sym);
        // Also remove from compiler's *macros* hash table (keyed by symbol identity)
        RemoveCompilerMacro(sym);
        // And drop any user define-compiler-macro: otherwise a stale compiler macro
        // keeps rewriting calls (e.g. $foo -> $foo-impl) after the function is killed
        // and redefined with a different signature, referencing a removed -IMPL.
        RemoveUserCompilerMacro(sym);
        ForgetFunctionSources(sym, setf: false);
        return sym;
    }

    public static LispObject Makunbound(LispObject name)
    {
        var sym = GetSymbol(name, "MAKUNBOUND");
        // Unbinding a constant destroys its value just as assigning to it would,
        // and NIL/T are constants: (makunbound 'nil) used to succeed.
        if (sym.IsConstant)
            throw new LispErrorException(new LispProgramError(
                $"MAKUNBOUND: {sym.Name} is a constant and cannot be made unbound"));
        return DynamicBindings.Makunbound(sym);
    }

    /// <summary>
    /// The error for assigning a constant variable. CONTEXT names the operator so
    /// the report says which form did it.
    /// </summary>
    internal static LispErrorException ConstantAssignmentError(Symbol sym, string context)
        => new LispErrorException(new LispProgramError(
            $"{context}: {sym.Name} is a constant and cannot be assigned"));

    /// <summary>Set during a project build in a process that has built before: the
    /// constants in the image may be another project's, so DEFCONSTANT takes the
    /// new value without signalling.</summary>
    internal static bool ReplaceConstants;

    /// <summary>
    /// DEFCONSTANT: set the value and mark the symbol constant, refusing a
    /// re-definition to a value that is not EQL to the old one (CLHS 11.1.2.1.2 --
    /// the whole point of the check is that code already compiled against the old
    /// value would disagree with the new). Re-evaluating the same DEFCONSTANT
    /// form, which is what loading a file twice does, stays quiet.
    /// </summary>
    public static LispObject DefineConstant(LispObject symObj, LispObject value)
    {
        if (symObj is not Symbol sym)
            throw new LispErrorException(new LispTypeError("DEFCONSTANT: not a symbol", symObj));
        // A keyword is already its own constant value; DEFCONSTANT to that same
        // value restates it, anything else would change what the keyword means.
        if (ReferenceEquals(sym.HomePackage, Startup.KeywordPkg) && !ReferenceEquals(value, sym))
            throw new LispErrorException(new LispProgramError(
                $"DEFCONSTANT: can't define :{sym.Name} as a constant with a value other than itself"));
        // COMPILE-FILE evaluates DEFCONSTANT at compile time so a macro later in
        // the file can read the value; loading the fasl in the same image then
        // evaluates the form again. For a list, string or vector value the second
        // object is a fresh one, similar to the first but not EQL. CLHS leaves
        // the redefinition undefined and also leaves it to the implementation
        // whether the compiler evaluates the form at all, so the second
        // evaluation is an artifact of dotcl's choice, not of the program. When
        // one side of the pair is that compile-time evaluation and the values
        // are similar, keep the first object and say nothing. Evaluating the
        // same DEFCONSTANT twice outside COMPILE-FILE still signals as before.
        bool compileTime = CompileFileInProgress;
        if (!ReplaceConstants
            && sym.IsConstant && DynamicBindings.TryGet(sym, out var old) && !IsTruthy(Eql(old, value)))
        {
            if ((compileTime || s_compileTimeConstants.TryGetValue(sym, out _))
                && SimilarConstantValues(old, value, 0))
            {
                MarkCompileTimeConstant(sym, compileTime);
                return sym;
            }
            // Correctable, as in SBCL: the writer may know the new value is the
            // one that counts. Without the restart there is no way past this
            // short of UNINTERN, and the commonest way to arrive here is a list
            // or string constant whose file was compiled and loaded in one
            // image -- the same form twice, the second value not EQL to the
            // first because it is a fresh object.
            var restart = new LispRestart("CONTINUE",
                _ => Nil.Instance,
                description: $"Set {sym.Name} to the new value.");
            RestartClusterStack.PushCluster(new[] { restart });
            try
            {
                ConditionSystem.Error(new LispError(
                    $"DEFCONSTANT: {sym.Name} is already a constant with the value {old}; "
                    + $"redefining it to {value} would disagree with code compiled against the old value"));
            }
            catch (RestartInvocationException rie) when (ReferenceEquals(rie.Tag, restart.Tag))
            {
                // CONTINUE: fall through to the assignment below.
            }
            finally
            {
                RestartClusterStack.PopCluster();
            }
        }
        DynamicBindings.Set(sym, value);
        sym.IsConstant = true;
        MarkCompileTimeConstant(sym, compileTime);
        return sym;
    }

    /// <summary>
    /// DEFVAR / DEFPARAMETER of a name that is a constant variable: the name cannot
    /// also be a special variable (SBCL: "Cannot proclaim a CONSTANT variable
    /// SPECIAL"). Without this DEFPARAMETER stored a value the compiled references
    /// to the constant never saw.
    /// </summary>
    public static LispObject CheckSpecialProclamation(LispObject symObj, LispObject operatorName)
    {
        if (symObj is Symbol sym
            && (sym.IsConstant || ReferenceEquals(sym.HomePackage, Startup.KeywordPkg)))
            throw new LispErrorException(new LispProgramError(
                $"{(operatorName as Symbol)?.Name ?? "DEFVAR"}: {sym.Name} is a constant variable and cannot be made special"));
        return symObj;
    }

    /// <summary>
    /// True when DEFINE-SYMBOL-MACRO may not take NAME: it is a constant variable or
    /// a special (global) variable (CLHS DEFINE-SYMBOL-MACRO).
    /// </summary>
    public static bool SymbolMacroNameConflicts(LispObject nameObj)
        => nameObj is Symbol sym
            && (sym.IsConstant || sym.IsSpecial || ReferenceEquals(sym.HomePackage, Startup.KeywordPkg));

    // Constants whose current value was installed (or last confirmed) by a
    // DEFCONSTANT evaluated while COMPILE-FILE was running. The next load-time
    // evaluation of the same constant clears the mark.
    private static readonly System.Runtime.CompilerServices.ConditionalWeakTable<Symbol, Symbol>
        s_compileTimeConstants = new();

    private static void MarkCompileTimeConstant(Symbol sym, bool compileTime)
    {
        s_compileTimeConstants.Remove(sym);
        if (compileTime)
        {
            try { s_compileTimeConstants.Add(sym, sym); }
            catch (ArgumentException) { /* another thread marked it first */ }
        }
    }

    /// <summary>
    /// Whether two DEFCONSTANT values are the same literal as far as a fasl can
    /// tell: EQUAL, extended into vectors and arrays element by element (a
    /// vector read at compile time and the copy the fasl rebuilds are not EQUAL).
    /// </summary>
    private static bool SimilarConstantValues(LispObject a, LispObject b, int depth)
    {
        if (depth > 200) return false;
        while (true)
        {
            if (IsTruthy(Equal(a, b))) return true;
            if (a is Cons ca && b is Cons cb)
            {
                if (!SimilarConstantValues(ca.Car, cb.Car, depth + 1)) return false;
                a = ca.Cdr; b = cb.Cdr;
                continue;
            }
            if (a is LispVector va && b is LispVector vb
                && !va.IsCharVector && !vb.IsCharVector
                && SameElementTypeName(va.ElementTypeName, vb.ElementTypeName)
                && System.Linq.Enumerable.SequenceEqual(va.Dimensions, vb.Dimensions)
                && va.Length == vb.Length)
            {
                for (int i = 0; i < va.Length; i++)
                    if (!SimilarConstantValues(va.ElementAt(i), vb.ElementAt(i), depth + 1)) return false;
                return true;
            }
            return false;
        }
    }

    public static LispObject SymbolConstantP(LispObject obj)
    {
        if (obj is Symbol sym && sym.IsConstant)
            return T.Instance;
        return Nil.Instance;
    }

    public static LispObject SetSymbolConstant(LispObject obj)
    {
        if (obj is Symbol sym)
            sym.IsConstant = true;
        return obj;
    }

    public static LispObject MarkSpecial(LispObject obj)
    {
        if (obj is Symbol sym)
            sym.IsSpecial = true;
        return obj;
    }

    // Convert element-type specifier to an ElementTypeName string for LispVector:
    // the UPGRADED element type (CLHS 15.1.2.1), so an array made from it reports
    // the same element type UPGRADED-ARRAY-ELEMENT-TYPE answers, and an element
    // type with no specialized storage (INTEGER, NUMBER, FLOAT, (unsigned-byte
    // 128), ...) makes an ordinary general array, which SIMPLE-VECTOR-P accepts.
    // Expands user-defined types (deftype) before parsing.
    internal static string ParseElementTypeName(LispObject typeSpec)
    {
        // A compound specifier that reaches the SUBTYPEP chain of ParseRequestedElementTypeName costs
        // tens of microseconds, and TYPEP of (VECTOR et) asks it on every call. The answer is kept per
        // specifier object and DEFTYPE epoch, in a small direct-mapped table. A list can be written into, so an
        // answer is used only while its conses hold what they held.
        if (typeSpec is not Cons) return UpgradeElementTypeName(ParseRequestedElementTypeName(typeSpec));
        int epoch = System.Threading.Volatile.Read(ref TypeExpanderEpoch);
        int slot = System.Runtime.CompilerServices.RuntimeHelpers.GetHashCode(typeSpec) & (ElementTypeMemoSize - 1);
        var e = System.Threading.Volatile.Read(ref s_elementTypeMemo[slot]);
        if (e != null && ReferenceEquals(e.Spec, typeSpec) && e.Epoch == epoch && e.Snapshot.StillHolds()) return e.Name;
        var snapshot = ConsTreeSnapshot.Take((Cons)typeSpec);
        string name = UpgradeElementTypeName(ParseRequestedElementTypeName(typeSpec));
        if (snapshot != null)
            System.Threading.Volatile.Write(ref s_elementTypeMemo[slot], new ElementTypeMemoEntry(typeSpec, snapshot, epoch, name));
        return name;
    }

    private sealed class ElementTypeMemoEntry
    {
        internal readonly LispObject Spec; internal readonly ConsTreeSnapshot Snapshot;
        internal readonly int Epoch; internal readonly string Name;
        internal ElementTypeMemoEntry(LispObject spec, ConsTreeSnapshot snapshot, int epoch, string name)
        { Spec = spec; Snapshot = snapshot; Epoch = epoch; Name = name; }
    }
    private const int ElementTypeMemoSize = 64;
    private static readonly ElementTypeMemoEntry?[] s_elementTypeMemo = new ElementTypeMemoEntry?[ElementTypeMemoSize];

    /// <summary>The integer element types with storage, narrowest first, as specifiers and names.</summary>
    private static readonly (Func<LispObject> Spec, string Name)[] IntegerElementCandidates =
    {
        (() => Startup.Sym("BIT"), "BIT"),
        (() => Runtime.List(Startup.Sym("UNSIGNED-BYTE"), Fixnum.Make(2)), "UNSIGNED-BYTE-2"),
        (() => Runtime.List(Startup.Sym("UNSIGNED-BYTE"), Fixnum.Make(4)), "UNSIGNED-BYTE-4"),
        (() => Runtime.List(Startup.Sym("UNSIGNED-BYTE"), Fixnum.Make(7)), "UNSIGNED-BYTE-7"),
        (() => Runtime.List(Startup.Sym("UNSIGNED-BYTE"), Fixnum.Make(8)), "UNSIGNED-BYTE-8"),
        (() => Runtime.List(Startup.Sym("UNSIGNED-BYTE"), Fixnum.Make(15)), "UNSIGNED-BYTE-15"),
        (() => Runtime.List(Startup.Sym("UNSIGNED-BYTE"), Fixnum.Make(16)), "UNSIGNED-BYTE-16"),
        (() => Runtime.List(Startup.Sym("UNSIGNED-BYTE"), Fixnum.Make(31)), "UNSIGNED-BYTE-31"),
        (() => Runtime.List(Startup.Sym("UNSIGNED-BYTE"), Fixnum.Make(32)), "UNSIGNED-BYTE-32"),
        (() => Runtime.List(Startup.Sym("UNSIGNED-BYTE"), Fixnum.Make(62)), "UNSIGNED-BYTE-62"),
        (() => Runtime.List(Startup.Sym("UNSIGNED-BYTE"), Fixnum.Make(63)), "UNSIGNED-BYTE-63"),
        (() => Runtime.List(Startup.Sym("UNSIGNED-BYTE"), Fixnum.Make(64)), "UNSIGNED-BYTE-64"),
        (() => Runtime.List(Startup.Sym("SIGNED-BYTE"), Fixnum.Make(8)), "SIGNED-BYTE-8"),
        (() => Runtime.List(Startup.Sym("SIGNED-BYTE"), Fixnum.Make(16)), "SIGNED-BYTE-16"),
        (() => Runtime.List(Startup.Sym("SIGNED-BYTE"), Fixnum.Make(32)), "SIGNED-BYTE-32"),
        (() => Runtime.List(Startup.Sym("SIGNED-BYTE"), Fixnum.Make(64)), "SIGNED-BYTE-64"),
    };

    /// <summary>INTEGER-LENGTH of X: the bits X needs, sign bit excluded.</summary>
    private static int IntegerLength(long x)
    {
        ulong u = (ulong)(x < 0 ? ~x : x);
        int n = 0;
        while (u != 0) { u >>= 1; n++; }
        return n;
    }

    /// <summary>NAME if arrays are specialized on it, otherwise "T".</summary>
    internal static string UpgradeElementTypeName(string name)
    {
        name = CanonicalElementTypeName(name);
        return IsSpecializedElementTypeName(name) ? name : "T";
    }

    // 7/15/31/63 keep upgrading monotonic: (unsigned-byte 7) is in (signed-byte 8).
    // As in SBCL, (signed-byte 33..63) upgrades to FIXNUM, which here is the same
    // type and storage as (signed-byte 64).
    private static readonly int[] UnsignedElementWidths = { 2, 4, 7, 8, 15, 16, 31, 32, 62, 63, 64 };

    internal static bool SameElementTypeName(string a, string b)
        => a == b || (a is "FIXNUM" or "SIGNED-BYTE-64" && b is "FIXNUM" or "SIGNED-BYTE-64");

    internal static string CanonicalElementTypeName(string name)
    {
        if (name == "STANDARD-CHAR") return "BASE-CHAR";
        const string ub = "UNSIGNED-BYTE-";
        const string sb = "SIGNED-BYTE-";
        if (name.StartsWith(ub, StringComparison.Ordinal)
            && int.TryParse(name.Substring(ub.Length), System.Globalization.NumberStyles.Integer, System.Globalization.CultureInfo.InvariantCulture, out int un) && un >= 1)
        {
            if (un == 1) return "BIT";
            foreach (int w in UnsignedElementWidths)
                if (un <= w) return w == un ? name : ub + w;
            return "T";
        }
        if (name.StartsWith(sb, StringComparison.Ordinal)
            && int.TryParse(name.Substring(sb.Length), System.Globalization.NumberStyles.Integer, System.Globalization.CultureInfo.InvariantCulture, out int sn) && sn >= 1)
        {
            if (sn > 32 && sn < 64) return "FIXNUM";
            int w = sn <= 8 ? 8 : sn <= 16 ? 16 : sn <= 32 ? 32 : sn == 64 ? 64 : 0;
            return w == 0 ? "T" : w == sn ? name : sb + w;
        }
        return name;
    }

    /// <summary>True for the element type names that have storage of their own:
    /// only these may come back from UPGRADED-ARRAY-ELEMENT-TYPE as themselves.</summary>
    internal static bool IsSpecializedElementTypeName(string name)
        => name is "BIT" or "CHARACTER" or "BASE-CHAR" or "STANDARD-CHAR" or "NIL" or "T"
           || LispVector.NumKindForElementType(name) != 0
           || ComplexElementPartClass(name) != 'O';

    /// <summary>The element type name for TYPESPEC before upgrading. MAKE-ARRAY
    /// uses it only to pick the default fill: (make-array n :element-type
    /// 'integer) is a general array, but its elements start as 0, not NIL.</summary>
    internal static string ParseRequestedElementTypeName(LispObject typeSpec)
    {
        // A class object names its class: (make-array n :element-type (find-class (quote integer))).
        bool fromClassObject = typeSpec is LispClass;
        if (typeSpec is LispClass specClass) typeSpec = specClass.Name;
        if (typeSpec is Nil) return "NIL";
        if (typeSpec is T) return "T";
        if (typeSpec is Symbol ets)
        {
            // Only the COMMON-LISP symbols name these types: another package's
            // SINGLE-FLOAT (SBCL's SB-XC:SINGLE-FLOAT, say) is a different type.
            var known = ets.HomePackage != Startup.CL ? null : ets.Name switch
            {
                "T" => "T",
                "NIL" => "NIL",
                "CHARACTER" or "BASE-CHAR" or "STANDARD-CHAR" => ets.Name,
                "BIT" => "BIT",
                "FIXNUM" => "FIXNUM",
                "INTEGER" => "INTEGER",
                "UNSIGNED-BYTE" => "UNSIGNED-BYTE",
                "SIGNED-BYTE" => "SIGNED-BYTE",
                "SINGLE-FLOAT" or "SHORT-FLOAT" => "SINGLE-FLOAT",
                "DOUBLE-FLOAT" or "LONG-FLOAT" => "DOUBLE-FLOAT",
                "FLOAT" => "FLOAT",
                "RATIONAL" => "RATIONAL",
                "REAL" => "REAL",
                "NUMBER" => "NUMBER",
                _ => (string?)null
            };
            if (known != null) return known;
            // Try expanding via deftype (e.g. 'octet -> '(unsigned-byte 8))
            if (Runtime.TryGetTypeExpander(ets, out var expander))
            {
                var expanded = Funcall(expander);
                if (expanded != typeSpec)
                    return ParseElementTypeName(expanded);
            }
            // Not a type arrays are specialized on (a class name, say), so the
            // storage is general and the element type upgrades to T (CLHS
            // 15.1.2.1). Keeping the name instead made ARRAY-ELEMENT-TYPE report
            // it and SIMPLE-VECTOR-P reject the array. A symbol that names no
            // type at all (a misspelling) is an error, not a general array.
            // (A class object is a type specifier whatever its name: one made with MAKE-INSTANCE
            // is not registered under it.)
            if (!fromClassObject && IsUnknownTypeSymbol(ets)) throw UnknownTypeSpecifier(typeSpec);
            // A named subtype of CHARACTER without storage of its own (EXTENDED-CHAR) upgrades to CHARACTER.
            if (ets.HomePackage == Startup.CL
                && Runtime.SubtypepClean(typeSpec, Startup.Sym("CHARACTER")) is not Nil
                && Runtime.SubtypepClean(typeSpec, Nil.Instance) is Nil)
                return "CHARACTER";
            return "T";
        }
        if (typeSpec is Cons etCons && etCons.Car is Symbol etHead)
        {
            string hname = etHead.HomePackage == Startup.CL ? etHead.Name : "";
            if ((hname == "UNSIGNED-BYTE" || hname == "SIGNED-BYTE") && etCons.Cdr is Cons nbC && nbC.Car is Fixnum nbF)
                return $"{hname}-{nbF.Value}";
            if (hname == "UNSIGNED-BYTE" || hname == "SIGNED-BYTE") return hname;
            if (hname is "SINGLE-FLOAT" or "SHORT-FLOAT") return "SINGLE-FLOAT";
            if (hname is "DOUBLE-FLOAT" or "LONG-FLOAT") return "DOUBLE-FLOAT";
            if (hname == "FLOAT") return "FLOAT";
            // Narrow integer types have to land in the same lattice as the wide
            // ones: (eql 1) is a subtype of BIT, so upgrading it to T while BIT
            // upgrades to BIT would break the rule that upgrading preserves
            // subtype relations (CLHS 15.1.2.1). Normalize them to (integer lo hi)
            // and fall through to the range logic below.
            if (hname == "EQL" && etCons.Cdr is Cons eqlC && eqlC.Car is Fixnum eqlF)
                return ParseElementTypeName(
                    Runtime.List(Startup.Sym("INTEGER"), eqlF, eqlF));
            if (hname == "MOD" && etCons.Cdr is Cons modC && modC.Car is Fixnum modF
                && modF.Value > 0)
                return ParseElementTypeName(
                    Runtime.List(Startup.Sym("INTEGER"), Fixnum.Make(0),
                                 Fixnum.Make(modF.Value - 1)));
            if (hname == "MOD" && etCons.Cdr is Cons modBC && modBC.Car is Bignum modB
                && modB.Value <= System.Numerics.BigInteger.One << 64)
                return "UNSIGNED-BYTE-64";
            if (hname == "INTEGER")
            {
                // Exclusive bounds are written as a one-element list: (integer 0 (256))
                // is 0..255, which is what makes it an (unsigned-byte 8) rather than
                // the general storage an unrecognized specifier would get.
                if (etCons.Cdr is Cons xloC && xloC.Cdr is Cons xhiC)
                {
                    var lowSpec = xloC.Car;
                    var highSpec = xhiC.Car;
                    var lowFix = lowSpec is Cons lc && lc.Car is Fixnum lf
                                 ? Fixnum.Make(lf.Value + 1) : lowSpec;
                    var highFix = highSpec is Cons hc && hc.Car is Fixnum hf
                                  ? Fixnum.Make(hf.Value - 1) : highSpec;
                    if (!ReferenceEquals(lowFix, lowSpec) || !ReferenceEquals(highFix, highSpec))
                        return ParseElementTypeName(
                            Runtime.List(Startup.Sym("INTEGER"), lowFix, highFix));
                }
            }
            if (hname == "INTEGER")
            {
                // (integer LO HI) with constant bounds is named as the
                // (unsigned-byte N) / (signed-byte N) that holds it, so it
                // upgrades the way that spelling does.
                if (etCons.Cdr is Cons loC && loC.Car is Fixnum loF
                    && loC.Cdr is Cons hiC && hiC.Car is Fixnum hiF
                    && loF.Value <= hiF.Value)
                {
                    long lo = loF.Value, hi = hiF.Value;
                    if (lo >= 0 && hi <= 1) return "BIT";
                    if (lo >= 0) return $"UNSIGNED-BYTE-{IntegerLength(hi)}";
                    return $"SIGNED-BYTE-{System.Math.Max(IntegerLength(lo), IntegerLength(hi)) + 1}";
                }
                // A non-negative range whose upper bound needs the 64th bit is an
                // (unsigned-byte 64), which has storage of its own.
                if (etCons.Cdr is Cons ulC && ulC.Cdr is Cons uhC
                    && IsU64(ulC.Car) && uhC.Car is Bignum uhB && IsU64(uhB)
                    && (ulC.Car is Fixnum || ((Bignum)ulC.Car).Value <= uhB.Value))
                    return "UNSIGNED-BYTE-64";
                return "INTEGER";
            }
            if (hname == "COMPLEX") return etCons.Cdr is Cons cc && cc.Car is Symbol cs ? $"COMPLEX-{cs.Name}" : "COMPLEX";
            // Try expanding compound user-defined types
            if (Runtime.TryGetTypeExpander(etHead, out var compExpander))
            {
                var compArgs = Runtime.ToList(etCons.Cdr).ToArray();
                var expanded = Funcall(compExpander, compArgs);
                if (expanded != typeSpec)
                    return ParseElementTypeName(expanded);
            }
            // A compound specifier for characters only, such as
            // (member #\0 #\1) or (eql #\a), is a subtype of CHARACTER, so it
            // has to upgrade the way CHARACTER does (CLHS 15.1.2.1): the array
            // is a string. The empty type is left out (it is a subtype of
            // everything).
            // The empty type upgrades to NIL; a set of base characters to BASE-CHAR, so that
            // upgrading is monotonic ((eql #\a) is in BASE-CHAR, and so must its upgrade be).
            // Only a specifier of the COMMON-LISP symbols: another package's UNSIGNED-BYTE is a
            // different, unknown type, which upgrades to T.
            if (hname == "") return "T";
            if (Runtime.SubtypepClean(typeSpec, Nil.Instance) is not Nil)
                return "NIL";
            if (Runtime.SubtypepClean(typeSpec, Startup.Sym("BASE-CHAR")) is not Nil)
                return "BASE-CHAR";
            if (Runtime.SubtypepClean(typeSpec, Startup.Sym("CHARACTER")) is not Nil)
                return "CHARACTER";
            // A set of integers ((member 0 255), (or (integer 0 9) (integer 20 30)), an AND with a
            // range) upgrades like the narrowest integer type with storage that holds it, so
            // upgrading stays monotonic: (member 0 1) is in BIT, and so must its upgrade be.
            if (Runtime.SubtypepClean(typeSpec, Startup.Sym("INTEGER")) is not Nil
                && Runtime.SubtypepClean(typeSpec, Nil.Instance) is Nil)
            {
                foreach (var (candidate, name) in IntegerElementCandidates)
                    if (Runtime.SubtypepClean(typeSpec, candidate()) is not Nil)
                        return name;
            }
            // Same for a compound specifier nothing above specializes:
            // (or null viewport) is stored generally, so it upgrades to T. The
            // head alone ("OR") is not a type the array could report, and TYPEP
            // against (simple-array (or null viewport) (32)) then failed.
            return "T";
        }
        return "T";
    }

    // LispFunction is not sealed (GenericFunction derives from it), so `designator as LispFunction` is a
    // call to the cast helper even when the object is a plain LispFunction, which a closure is. The exact
    // type is one inline compare; every other object takes the ordinary cast.
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static LispFunction CoerceToFunction(LispObject designator)
    {
        if (designator is not null && designator.GetType() == typeof(LispFunction))
            return System.Runtime.CompilerServices.Unsafe.As<LispFunction>(designator);
        return designator as LispFunction ?? CoerceToFunctionSlow(designator!);
    }

    /// <summary>The LispObject in a closure's environment slot. The compiler stores only LispObjects
    /// there (boxed variables are the LispBox and LispObject[] slots, read separately), so the cast is
    /// not checked: the checked one walks the class hierarchy of an abstract base on every read.</summary>
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static LispObject EnvSlot(object slot) => System.Runtime.CompilerServices.Unsafe.As<LispObject>(slot);

    // The same, for a function argument of the Lisp function CALLER (a :test, :key or
    // predicate argument): what is not a function designator is a TYPE-ERROR that
    // names CALLER.
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    /// <summary>Marks the closure FN, just made from a lambda of the form RestForward describes, with the kind and slots CODE packs.</summary>
    public static LispObject InstallRestForwarder(LispObject fn, int code)
    {
        if (fn is LispFunction f && f.Environment != null) { f._fwdKind = (byte)(code >>> 24); f._fwdA = (byte)((code >> 16) & 255); f._fwdB = (byte)((code >> 8) & 255); }
        return fn;
    }

    public static LispFunction CoerceToFunctionFor(LispObject designator, string caller)
        => designator as LispFunction ?? CoerceToFunctionSlow(designator, caller);

    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
    private static LispFunction CoerceToFunctionSlow(LispObject designator, string caller)
    {
        var d = Primary(designator);
        if (d is LispFunction or Symbol or Nil or T or LispDotNetObject { Value: Delegate })
            return CoerceToFunctionSlow(designator);
        throw new LispErrorException(new LispTypeError(
            $"{caller}: not a function designator: {FormatObject(d, true)}", d,
            List(Startup.Sym("OR"), Startup.Sym("FUNCTION"), Startup.Sym("SYMBOL"))));
    }

    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
    private static LispFunction CoerceToFunctionSlow(LispObject designator)
    {
        designator = Primary(designator);
        if (designator is LispFunction fn) return fn;
        if (designator is Symbol sym)
        {
            if (sym.Function is LispFunction sfn) return sfn;
            // Cross-package bridge: a helper the C# runtime registered on a
            // CL / DOTCL-INTERNAL symbol is reachable through (funcall 'name)
            // read in another package. Only dotcl's own packages may answer (a name COMMON-LISP
            // exports does not: that is the standard operator, not a helper), and
            // the hit is not written back to sym (see FindFunctionAcrossPackages).
            if (Emitter.CilAssembler.FindFunctionAcrossPackages(sym, skipStandardNames: true)
                is LispFunction otherFn)
                return otherFn;
            return UndefinedFunctionError(sym);
        }
        if (designator is LispDotNetObject { Value: Delegate del })
            return DelegateAsFunction(del);
        // NIL and T are symbols of the language, though not Symbol objects here: calling one is a
        // call of an undefined function, as for any other symbol with no function.
        if (designator is Nil or T) return UndefinedFunctionError(designator);
        throw new LispErrorException(new LispTypeError("FUNCALL: not a function designator", designator));
    }

    public static LispObject Funcall(LispObject func, params LispObject[] args)
    {
        var fn = CoerceToFunctionFor(func, "FUNCALL");
        return fn.Invoke(args);
    }

    // --- Mapcar ---

    public static LispObject Mapcar(LispObject func, LispObject list)
    {
        if (list is not Nil && list is not Cons)
            throw new LispErrorException(new LispTypeError("MAPCAR: not a list", list, Startup.Sym("LIST")));
        var fn = CoerceToFunctionFor(func, "MAPCAR");
        if (list is not Cons firstCons)
            return Nil.Instance; // Empty list
        // Build result list directly without intermediate List<>
        var head = new Cons(UnwrapMv(fn.Invoke1(firstCons.Car)), Nil.Instance);
        var tail = head;
        var current = firstCons.Cdr;
        while (current is Cons c)
        {
            var next = new Cons(UnwrapMv(fn.Invoke1(c.Car)), Nil.Instance);
            tail.Cdr = next;
            tail = next;
            current = c.Cdr;
        }
        if (current is not Nil)
            throw new LispErrorException(new LispTypeError("MAPCAR: not a proper list", current, Startup.Sym("LIST")));
        return head;
    }

    /// <summary>MAPCAR over exactly two lists, as a direct entry: (MAPCAR f a b) is
    /// the common multi-list shape, and reaching it without an argument array means
    /// the call allocates nothing before the walk begins.</summary>
    /// <summary>True when the MAPCAR cursor CUR has run out (NIL); false for a cons; any other
    /// object is not a list, which is a type error rather than the end of the list.</summary>
    private static bool MapCursorEnded(LispObject cur)
    {
        if (cur is Cons) return false;
        if (cur is Nil) return true;
        throw new LispErrorException(new LispTypeError("not a list", cur, Startup.Sym("LIST")));
    }

    public static LispObject Mapcar2(LispObject func, LispObject l1, LispObject l2)
    {
        var fn = CoerceToFunctionFor(func, "MAPCAR");
        Cons? head = null, tail = null;
        LispObject a = l1, b = l2;
        while (!MapCursorEnded(a) && !MapCursorEnded(b))
        {
            var c0 = (Cons)a; var c1 = (Cons)b;
            a = c0.Cdr; b = c1.Cdr;
            var cell = new Cons(UnwrapMv(fn.Invoke2(c0.Car, c1.Car)), Nil.Instance);
            if (tail == null) { head = cell; tail = cell; }
            else { tail.Cdr = cell; tail = cell; }
        }
        return (LispObject?)head ?? Nil.Instance;
    }

    /// <summary>MAPCAR over two or more lists.
    ///
    /// The result conses are built as the walk goes, the way the one-list MAPCAR
    /// above already did. This used to collect into a List, call ToArray, and hand
    /// that to LIST -- three intermediates for a result it could write directly --
    /// and build a fresh argument array for the callee on EVERY element on top of
    /// that. Two lists of three elements cost 663.9 bytes where SBCL costs 47.2,
    /// against a 94.4-byte floor (a .NET cons is twice the size of an SBCL cons).
    ///
    /// Two, three and four lists call through the per-arity entries, so those need
    /// no argument array at all. Beyond that one is still built per element: it
    /// cannot be reused, because a callee with andrest may keep it.</summary>
    public static LispObject MapcarN(LispObject func, LispObject[] lists)
    {
        var fn = CoerceToFunctionFor(func, "MAPCAR");
        int nLists = lists.Length;
        var cursors = new LispObject[nLists];
        for (int i = 0; i < nLists; i++) cursors[i] = lists[i];
        Cons? head = null, tail = null;
        while (true)
        {
            LispObject value;
            if (nLists == 2)
            {
                if (MapCursorEnded(cursors[0]) || MapCursorEnded(cursors[1])) break;
                var c0 = (Cons)cursors[0]; var c1 = (Cons)cursors[1];
                cursors[0] = c0.Cdr; cursors[1] = c1.Cdr;
                value = UnwrapMv(fn.Invoke2(c0.Car, c1.Car));
            }
            else if (nLists == 3)
            {
                if (MapCursorEnded(cursors[0]) || MapCursorEnded(cursors[1]) ||
                    MapCursorEnded(cursors[2])) break;
                var c0 = (Cons)cursors[0]; var c1 = (Cons)cursors[1]; var c2 = (Cons)cursors[2];
                cursors[0] = c0.Cdr; cursors[1] = c1.Cdr; cursors[2] = c2.Cdr;
                value = UnwrapMv(fn.Invoke3(c0.Car, c1.Car, c2.Car));
            }
            else if (nLists == 4)
            {
                if (MapCursorEnded(cursors[0]) || MapCursorEnded(cursors[1]) ||
                    MapCursorEnded(cursors[2]) || MapCursorEnded(cursors[3])) break;
                var c0 = (Cons)cursors[0]; var c1 = (Cons)cursors[1];
                var c2 = (Cons)cursors[2]; var c3 = (Cons)cursors[3];
                cursors[0] = c0.Cdr; cursors[1] = c1.Cdr;
                cursors[2] = c2.Cdr; cursors[3] = c3.Cdr;
                value = UnwrapMv(fn.Invoke4(c0.Car, c1.Car, c2.Car, c3.Car));
            }
            else
            {
                var args = new LispObject[nLists];
                bool done = false;
                for (int i = 0; i < nLists; i++)
                {
                    if (MapCursorEnded(cursors[i])) { done = true; break; }
                    var c = (Cons)cursors[i]; args[i] = c.Car; cursors[i] = c.Cdr;
                }
                if (done) break;
                value = UnwrapMv(fn.Invoke(args));
            }
            var cell = new Cons(value, Nil.Instance);
            if (tail == null) { head = cell; tail = cell; }
            else { tail.Cdr = cell; tail = cell; }
        }
        return (LispObject?)head ?? Nil.Instance;
    }

    // --- Multiple values ---

    public static LispObject Values(params LispObject[] args) =>
        MultipleValues.Values(args);

    /// <summary>The two-value entry the compiler emits for (VALUES A B), which is the
    /// overwhelmingly common shape. Skips the argument array the general entry needs.</summary>
    /// <summary>The N-th value of what a form returned, without building the list of
    /// all of them. NTH-VALUE otherwise expands to (NTH n (MULTIPLE-VALUE-LIST
    /// form)), which conses once per value to hand back one.
    ///
    /// PRIMARY is the form's result. The values reach here two ways and both have
    /// to be read, exactly as MULTIPLEVALUESLIST1 does it: an MvReturn carries them
    /// itself, while a callee that only published to the thread state (every C#
    /// builtin returning several values, FIND-SYMBOL and GETHASH among them)
    /// returns the primary alone. The thread state is this call's only when its
    /// count is set and its first value is that primary -- otherwise it belongs to
    /// some earlier call and index 0 is the whole answer.
    ///
    /// The state is consumed either way, so a surrounding MULTIPLE-VALUE-LIST does
    /// not see values NTH-VALUE already reduced to one.</summary>
    public static LispObject NthValueOf(LispObject primary, int n) =>
        NthValueOfLong(primary, n);

    /// <summary>NTH-VALUE with a computed index, checked as NTH checks it.</summary>
    public static LispObject NthValueOfVariable(LispObject primary, LispObject index) =>
        NthValueOfLong(primary, IndexLimit("NTH-VALUE", index));

    private static LispObject NthValueOfLong(LispObject primary, long n)
    {
        if (primary is MvReturn mv)
        {
            MultipleValues.Reset();
            return n >= 0 && n < mv.Count ? mv[(int)n] : Nil.Instance;
        }
        var snap = MultipleValues.TakeSnap(primary, out int sn);
        if (snap != null)
            return n >= 0 && n < sn ? snap[(int)n] : Nil.Instance;
        int count = MultipleValues.OwnCount(primary);
        LispObject result = count > 0
            ? (n >= 0 && n < count ? MultipleValues.OwnNth((int)n) : Nil.Instance)
            : (n == 0 ? primary : Nil.Instance);
        MultipleValues.Reset();
        return result;
    }

    public static LispObject Values2(LispObject a, LispObject b) =>
        MultipleValues.Values2(a, b);

    /// <summary>The single-value twin of VALUES2, for the peephole. A written
    /// (VALUES A B) in single-value position compiles to VALUES2 followed by
    /// UNWRAPMV, and UNWRAPMV of what VALUES2 returns is MULTIPLEVALUES.PRIMARY of
    /// A -- so the MvReturn VALUES2 builds is dead the instant it is made.</summary>
    public static LispObject Values2Primary(LispObject a, LispObject b) =>
        MultipleValues.Values2Primary(a, b);

    public static LispObject Values2Pair(LispObject a, LispObject b) =>
        MultipleValues.Values2Pair(a, b);

    /// <summary>A fresh one-element cell holding V (see BoxStore).</summary>
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static LispObject[] NewBox(LispObject v)
    {
        var a = new LispObject[1];
        BoxStore(a, v);
        return a;
    }

    /// <summary>Store V into the one-element cell A of a captured, assigned variable. A plain STELEM.REF checks that
    /// V fits the element type of A, and V is nearly always a subclass of LispObject, so the check takes the slow
    /// path; a cell this compiler made only ever holds LispObjects, so the check is skipped.</summary>
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static void BoxStore(LispObject[] a, LispObject v)
    {
#if NETSTANDARD2_0
        a[0] = v;
#else
        System.Runtime.InteropServices.MemoryMarshal.GetArrayDataReference(a) = v;
#endif
    }

    /// <summary>
    /// Unwrap MvReturn to its primary value. Inserted by compiler at non-MV positions.
    /// </summary>
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    public static LispObject UnwrapMv(LispObject obj)
    {
        // Not "is MvReturn": the JIT lays that out with the usual, non-null
        // case as the branch taken out of line.
        if (obj is not null && obj.GetType() == typeof(MvReturn))
            return UnwrapMvSlow(System.Runtime.CompilerServices.Unsafe.As<MvReturn>(obj));
        return obj!;
    }

    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
    private static LispObject UnwrapMvSlow(MvReturn mv)
    {
        var primary = mv.PrimaryValue;
        // Also update thread-static to single value for backward compat
        MultipleValues.PrimaryAlone(primary);
        return primary;
    }

    /// <summary>VALUES-LIST. Counts the list first and fills one array of exactly
    /// that size: the previous version grew a List and then copied it with ToArray,
    /// so a three-element list paid for the List, its backing array, and the copy
    /// on top of the array MvReturn keeps. The count walk is cheap next to that,
    /// and it is also where an improper list has to be caught anyway.
    ///
    /// Zero, one and two values need no array at all -- MvReturn carries up to two
    /// inline -- so those go to the entries that take them as arguments.</summary>
    /// <summary>VALUES-LIST's function object, whose arity-1 entry takes the
    /// caller's value mode (MultipleValues.TakeMode).</summary>
    internal static LispObject ValuesListTakingMode(LispObject list)
    {
        int mode = MultipleValues.TakeMode();
        return mode == MultipleValues.ModeNone ? ValuesList(list) : MultipleValues.ValuesListMode(list, mode);
    }

    public static LispObject ValuesList(LispObject list)
    {
        int n = 0;
        var cur = list;
        while (cur is Cons c) { n++; cur = c.Cdr; }
        if (cur is not Nil)
            throw new LispErrorException(new LispTypeError("VALUES-LIST: not a proper list", list));
        switch (n)
        {
            case 0: return MultipleValues.Values0();
            case 1: return MultipleValues.Primary(((Cons)list).Car);
            case 2:
            {
                var c0 = (Cons)list;
                return MultipleValues.Values2(c0.Car, ((Cons)c0.Cdr).Car);
            }
        }
        var items = new LispObject[n];
        cur = list;
        for (int i = 0; i < n; i++) { var c = (Cons)cur; items[i] = c.Car; cur = c.Cdr; }
        return MultipleValues.Values(items);
    }

    // --- Control flow helpers ---

    /// <summary>
    /// Throws BlockReturnException. Return type is LispObject so it can be used
    /// in expression positions (ternary branches, assignment RHS).
    /// </summary>
    public static LispObject ThrowBlockReturn(object tag, LispObject value) =>
        throw new BlockReturnException(tag, value);

    /// <summary>
    /// Throws GoException. Same expression-position trick as ThrowBlockReturn.
    /// </summary>
    public static LispObject ThrowGo(object tagbodyId, int targetLabel) =>
        throw new GoException(tagbodyId, targetLabel);

    /// <summary>
    /// Wrap a raw .NET exception message as a LispCondition for handler-case.
    /// Retained (alongside WrapDotNetExceptionObj) for ABI compatibility: FASLs
    /// compiled before the type-preserving change still reference this overload.
    /// </summary>
    public static LispObject WrapDotNetException(string message)
    {
        return new LispProgramError(message);
    }

    /// <summary>
    /// Wrap a raw .NET exception as a LispCondition for handler-case, preserving
    /// the CLR exception type on the condition (ClrExceptionType) so
    /// dotnet:exception-type / dotnet:handler-bind can dispatch on the specific
    /// .NET type. Newly compiled handler-case catch blocks call this (passing the
    /// Exception object); the message keeps the dotcl:*debug-stacktrace* formatting.
    /// </summary>
    /// <summary>
    /// Map a well-known CLR exception to its ANSI condition type so handler-case /
    /// handler-bind can catch it specifically, instead of the generic PROGRAM-ERROR
    /// wrapper. A raw .NET DivideByZeroException (integer 0-divide via ratio
    /// construction, TRUNCATE/REM/MOD, etc.) must surface as DIVISION-BY-ZERO, a
    /// subtype of ARITHMETIC-ERROR, not PROGRAM-ERROR. Returns null when there is
    /// no specific mapping (caller falls back to PROGRAM-ERROR).
    /// </summary>
    private static LispCondition? MapWellKnownClrException(Exception ex)
    {
        if (ex is DivideByZeroException)
            return new LispError("arithmetic error DIVISION-BY-ZERO signalled")
            { ConditionTypeName = "DIVISION-BY-ZERO", ClrExceptionType = ex.GetType(), ClrException = ex };
        // Heap exhaustion must surface as STORAGE-CONDITION, not PROGRAM-ERROR:
        // a raw OutOfMemoryException is catchable in .NET, and the CL spelling
        // for "allocation failed" is storage-condition (like SBCL's
        // heap-exhausted-error). Storage-conditions are not ERRORs, so
        // handler-case (error ...) deliberately does not catch this.
        if (ex is OutOfMemoryException)
            return new LispStorageCondition("Heap exhausted: the allocation could not be satisfied")
            { ClrExceptionType = ex.GetType(), ClrException = ex };
        // A subscript outside the array. The helper paths raise this as a
        // TYPE-ERROR themselves, and so must the paths that index a concrete
        // element buffer directly and let the CLR do the bounds check -- the
        // condition a program sees for an out-of-range AREF should not depend
        // on which lowering the compiler picked.
        // A real LispTypeError, not a LispError wearing the name: HANDLER-CASE
        // matches clause types with TYPEP, which asks what the object IS.
        // The subscript itself is not recoverable from the CLR exception, so
        // DATUM stays NIL where the helper paths can name the index.
        // A failed cast in compiled code: a value of the wrong type reached code
        // that assumed a type (safety 0 code handed NIL where it declared a
        // fixnum, and the like). That is a TYPE-ERROR in CL terms, and HANDLER-BIND
        // and HANDLER-CASE clauses for TYPE-ERROR have to see it as one. The
        // offending object is not recoverable from the CLR exception; the target
        // type in its message names the expected type where it is one of ours.
        if (ex is InvalidCastException)
        {
            var (datum, expected) = CastFailureTypes(ex.Message);
            return new LispTypeError(LispCastMessage(ex.Message), datum, expected)
            { ClrExceptionType = ex.GetType(), ClrException = ex };
        }
        if (ex is IndexOutOfRangeException)
            return new LispTypeError(ex.Message, Nil.Instance,
                                     new Cons(Startup.Sym("INTEGER"),
                                         new Cons(Fixnum.Make(0),
                                             new Cons(Startup.Sym("*"), Nil.Instance))))
            { ClrExceptionType = ex.GetType(), ClrException = ex };
        return null;
    }

    /// <summary>
    /// DATUM and EXPECTED-TYPE for the TYPE-ERROR a failed cast becomes, read
    /// from the CLR message "Unable to cast object of type 'A' to type 'B'."
    /// The datum is known only when the source type is NIL's; the expected type
    /// is known for the runtime types that stand for one Lisp type, else T.
    /// </summary>
    /// <summary>The Lisp name for a runtime class in a CLR cast message, or null.</summary>
    private static string? LispNameOfClr(string clr) => clr switch
    {
        "DotCL.Fixnum" => "FIXNUM", "DotCL.Bignum" => "BIGNUM", "DotCL.Ratio" => "RATIO",
        "DotCL.SingleFloat" => "SINGLE-FLOAT", "DotCL.DoubleFloat" => "DOUBLE-FLOAT", "DotCL.LispComplex" => "COMPLEX",
        "DotCL.LispChar" => "CHARACTER", "DotCL.LispString" => "STRING", "DotCL.LispVector" => "VECTOR",
        "DotCL.Cons" => "CONS", "DotCL.Nil" => "NULL", "DotCL.T" => "T", "DotCL.Symbol" => "SYMBOL",
        "DotCL.Package" => "PACKAGE", "DotCL.LispClass" => "CLASS", "DotCL.LispFunction" => "FUNCTION",
        "DotCL.LispHashTable" => "HASH-TABLE", "DotCL.LispPathname" => "PATHNAME", "DotCL.LispFileStream" => "STREAM",
        "DotCL.Number" => "NUMBER", "System.IConvertible" => "NUMBER",
        _ => null
    };

    /// <summary>"Unable to cast object of type 'A' to type 'B'." as a Lisp message when both classes
    /// have a Lisp name: "The value is not of type B (it is a A)". Otherwise the CLR text.</summary>
    private static string LispCastMessage(string clrMessage)
    {
        var m = System.Text.RegularExpressions.Regex.Match(clrMessage ?? "", @"type '([^']+)' to type '([^']+)'");
        if (!m.Success) return clrMessage ?? "";
        var from = LispNameOfClr(m.Groups[1].Value);
        var to = LispNameOfClr(m.Groups[2].Value);
        if (to == null) return clrMessage ?? "";
        return $"The value is not of type {to}" + (from != null ? $" (it is a {from})" : "");
    }

    private static (LispObject datum, LispObject expected) CastFailureTypes(string message)
    {
        LispObject expected = T.Instance;
        LispObject datum = Nil.Instance;
        var m = System.Text.RegularExpressions.Regex.Match(
            message ?? "", @"type '([^']+)' to type '([^']+)'");
        if (m.Success)
        {
            var name = m.Groups[2].Value switch
            {
                "DotCL.Fixnum" => "FIXNUM",
                "DotCL.Bignum" => "INTEGER",
                "DotCL.Cons" => "CONS",
                "DotCL.Symbol" => "SYMBOL",
                "DotCL.LispString" => "STRING",
                "DotCL.LispChar" => "CHARACTER",
                "DotCL.LispVector" => "VECTOR",
                "DotCL.SingleFloat" => "SINGLE-FLOAT",
                "DotCL.DoubleFloat" => "DOUBLE-FLOAT",
                "DotCL.Ratio" => "RATIO",
                "DotCL.LispFunction" => "FUNCTION",
                "DotCL.LispHashTable" => "HASH-TABLE",
                "DotCL.Package" => "PACKAGE",
                _ => null
            };
            if (name != null) expected = Startup.Sym(name);
        }
        return (datum, expected);
    }

    public static LispObject WrapDotNetExceptionObj(Exception ex)
    {
        var mapped = MapWellKnownClrException(ex);
        if (mapped != null) return mapped;
        var message = ClrExceptionText(ex);
        return new LispProgramError(message) { ClrExceptionType = ex.GetType(), ClrException = ex };
    }

    /// <summary>
    /// For handler-bind catch(System.Exception): rethrow Lisp control exceptions
    /// (BlockReturn, CatchThrow, Go, Restart, LispError), wrap others as LispError.
    /// Takes the exception object from the stack.
    ///
    /// ThreadInterruptedException counts as control flow too: it is how
    /// DESTROY-THREAD ends a thread (and how a not-ours interrupt propagates
    /// out of a blocking primitive). Wrapping it as a PROGRAM-ERROR let any
    /// (handler-case ... (error ...)) swallow a DESTROY-THREAD, the thread
    /// refused to die, and defeated MakeThread's silent-termination catch,
    /// which reports "Thread ... error" for what is a routine retirement
    /// (bordeaux-threads' WITH-TIMEOUT destroys its watchdog on every
    /// successful body). SBCL behaves the same way: thread termination is a
    /// control transfer, not a condition handlers can intercept.
    /// </summary>
    /// <summary>The managed thread that runs a script and will catch
    /// <see cref="ScriptExitException"/> at the top, or -1 when nothing will (a REPL,
    /// an embedded host). Exiting from any other thread ends the process at once.</summary>
    public static int ScriptExitThreadId = -1;

    /// <summary>End the process with CODE. On the thread that runs a script the stack is
    /// unwound first, so UNWIND-PROTECT cleanup forms run (as SBCL's EXIT does);
    /// anywhere else, or when ABORT, the process ends at once.</summary>
    public static void ExitProcess(int code, bool abort = false)
    {
        if (InExitHook) throw new ExitHookAbort(code);
        if (!abort && ScriptExitThreadId == Environment.CurrentManagedThreadId)
            throw new ScriptExitException(code);
        Environment.Exit(code);
    }

    public static bool IsLispControlFlowException(Exception ex)
        => ex is BlockReturnException || ex is CatchThrowException ||
           ex is GoException || ex is RestartInvocationException ||
           ex is HandlerCaseInvocationException || ex is ScriptExitException ||
           ex is System.Threading.ThreadInterruptedException;

    /// <summary>
    /// The CONTROL-ERROR that a THROW with no outstanding CATCH has to become
    /// (CLHS 5.2: "if there is no outstanding catcher ... an error of type
    /// control-error is signaled"), or null when EX is not such a throw -- either
    /// it is not a throw at all, or a CATCH for its tag is still on the stack and
    /// the exception is on its way there.
    ///
    /// Every boundary where a Lisp form stops being evaluated needs this, and
    /// each one that forgets it turns a Lisp-level error into a dead process:
    /// EVAL had the check and LOAD did not, so a library whose load-time THROW
    /// missed its catcher killed the host instead of signalling
    /// (fset, and serapeum behind it).
    /// </summary>
    public static LispErrorException? UnmatchedThrowError(Exception ex)
        => ex is CatchThrowException cte && !CatchTagStack.HasMatchingCatch(cte.Tag)
           ? new LispErrorException(new LispControlError(
               $"Attempt to THROW to tag {cte.Tag} but no catching CATCH form was found"))
           : null;

    /// <summary>
    /// The exception a compiled THROW raises -- unless no CATCH for TAG is
    /// outstanding, in which case this signals the CLHS 5.2 CONTROL-ERROR instead
    /// and does not return normally.
    ///
    /// The check belongs here, at the throw site, and not at the boundary the
    /// exception eventually reaches: a HANDLER-CASE for CONTROL-ERROR around the
    /// THROW is gone by the time the exception leaves EVAL or LOAD, so converting
    /// it there produces an error nothing can catch -- and, where no boundary
    /// converted it at all, a .NET exception that killed the process.
    ///
    /// Cost: a walk of the thread's catch-tag list, which is empty or a few deep,
    /// against an exception construction and unwind that is already orders of
    /// magnitude more. A matched throw finds its tag at the top of that list.
    /// </summary>
    public static CatchThrowException MakeCatchThrow(LispObject tag, LispObject value)
    {
        // Inside an async continuation this thread's catch tags are not the whole
        // answer: the awaiting thread's are reachable through the Task fault this
        // exception is about to become, and AWAIT rethrows it there. Deferring the
        // decision one step keeps the condition intact; see AsyncContinuation.
        if (!AsyncContinuation.Active && !CatchTagStack.HasMatchingCatch(tag))
            ConditionSystem.Error(new LispControlError(
                $"Attempt to THROW to tag {tag} but no catching CATCH form was found"));
        return new CatchThrowException(tag, value);
    }

    /// <summary>
    /// Signal CONTROL-ERROR for unmatched THROW (no active CATCH for the tag).
    /// Called from compiled throw when CatchTagStack.HasMatchingCatch returns false.
    /// </summary>
    public static void ThrowControlError(LispObject formatStr, LispObject tag)
    {
        string msg = $"Attempt to THROW to tag {tag} but no matching CATCH is active";
        ConditionSystem.Error(new LispControlError(msg));
    }

    public static void RewrapNonLispException(Exception ex)
    {
        // Rethrow Lisp control flow exceptions as-is. ThreadInterruptedException
        // is control flow too (thread termination): see IsLispControlFlowException.
        if (ex is BlockReturnException || ex is CatchThrowException ||
            ex is GoException || ex is RestartInvocationException ||
            ex is LispErrorException || ex is HandlerCaseInvocationException ||
            ex is System.Threading.ThreadInterruptedException)
            throw ex;
        var signalled = AlreadySignalled(ex);
        if (signalled != null)
            System.Runtime.ExceptionServices.ExceptionDispatchInfo.Capture(signalled).Throw();
        // Well-known CLR exceptions (e.g. DivideByZeroException) map to their ANSI
        // condition type so handler-bind can catch division-by-zero / arithmetic-error.
        var mapped = MapWellKnownClrException(ex);
        if (mapped != null) throw new LispErrorException(mapped);
        // Wrap unknown .NET exceptions and signal through handler-bind. The .NET
        // type + StackTrace is appended only under dotcl:*debug-stacktrace*, so
        // ordinary error reports stay clean and don't leak the .NET internal stack.
        var condition = new LispProgramError(ClrExceptionText(ex))
        { ClrExceptionType = ex.GetType(), ClrException = ex };
        throw new LispErrorException(condition);
    }

    /// <summary>What signalling one raw .NET exception found: the condition it
    /// became, and the non-local exit a handler (or the debugger) took, if any.</summary>
    internal sealed class HandlerBindOutcome
    {
        public LispCondition Condition = null!;
        public Exception? Transfer;
        public bool DebuggerConsidered;
        private LispErrorException? _unwind;
        /// <summary>What the exception stands for while it unwinds: the transfer,
        /// or the condition as an error that is not signalled again.</summary>
        public Exception Effective
            => Transfer ?? (_unwind ??= LispErrorException.WithoutSignal(Condition));
    }

    private static readonly System.Runtime.CompilerServices.ConditionalWeakTable<Exception, HandlerBindOutcome>
        _handlerBindOutcomes = new();

    /// <summary>
    /// Signal a raw .NET exception as a condition, once. The first exception
    /// filter on its way out does this (HANDLER-BIND, HANDLER-CASE, RESTART-CASE,
    /// CATCH, BLOCK, TAGBODY), during the first pass of exception dispatch, so
    /// the handlers run with the raising frames and everything they established
    /// (restarts, catch tags, special bindings) still in place, as CLHS 9.1.4
    /// requires. A filter cannot let an exception escape, so the non-local exit
    /// a handler takes is recorded, and the frame it targets takes the raw
    /// exception in its own filter and continues that exit.
    /// </summary>
    internal static HandlerBindOutcome SignalRawException(Exception ex)
    {
        if (_handlerBindOutcomes.TryGetValue(ex, out var outcome)) return outcome;
        outcome = new HandlerBindOutcome { Condition = ClrExceptionCondition(ex) };
        _handlerBindOutcomes.Add(ex, outcome);
        var saved = t_rawSignalled;
        t_rawSignalled = outcome.Condition;
        try
        {
            // An error the runtime raises directly is signalled here, so *BREAK-ON-SIGNALS* is
            // consulted as for ERROR.
            ConditionSystem.CheckBreakOnSignals(outcome.Condition);
            outcome.Transfer = HandlerClusterStack.SignalForExit(outcome.Condition);
        }
        catch (Exception transfer)
        {
            outcome.Transfer = Detached(transfer);
        }
        finally
        {
            t_rawSignalled = saved;
        }
        return outcome;
    }

    [ThreadStatic] private static LispCondition? t_rawSignalled;

    /// <summary>True while CONDITION is being signalled for a raw .NET exception
    /// that is still on its way out (SignalRawException).</summary>
    internal static bool IsRawExceptionCondition(LispObject condition)
        => condition != null && ReferenceEquals(condition, t_rawSignalled);

    /// <summary>
    /// For a boundary that converts a raw .NET exception into a Lisp error after
    /// catching it: when a filter already signalled EX, the exception to throw
    /// instead of signalling it a second time (the handler's transfer, or the
    /// same condition unsignalled, after the debugger step ERROR would take),
    /// else null.
    /// </summary>
    internal static Exception? AlreadySignalled(Exception ex)
    {
        if (!_handlerBindOutcomes.TryGetValue(ex, out var outcome)) return null;
        _handlerBindOutcomes.Remove(ex);
        if (outcome.Transfer == null && !outcome.DebuggerConsidered)
        {
            outcome.DebuggerConsidered = true;
            if (ConditionSystem.UnhandledErrorsInvokeDebugger)
                ConditionSystem.InvokeDebugger(outcome.Condition);
        }
        return outcome.Effective;
    }

    /// <summary>A recorded transfer is taken only after the frames in between
    /// have unwound, and their cleanup forms may THROW again: the per-thread
    /// cached CatchThrowException must not be the one recorded.</summary>
    private static Exception Detached(Exception transfer)
        => transfer is CatchThrowException c ? new CatchThrowException(c.Tag, c.Value) : transfer;

    /// <summary>The exception a raw .NET exception stands for (see
    /// SignalRawException), or EX itself when it is not a raw .NET exception.</summary>
    internal static object EffectiveException(object ex, bool take)
    {
        if (ex is not Exception e || !NeedsRewrap(e)) return ex;
        var effective = SignalRawException(e).Effective;
        if (take) _handlerBindOutcomes.Remove(e);
        return effective;
    }

    /// <summary>
    /// Exception filter for HANDLER-BIND. A raw .NET exception is signalled
    /// (SignalRawException) unless a filter nearer the raise point already did.
    /// If no handler took it, this is where ERROR would enter the debugger, with
    /// the raising frames still there to look at. The catch block then continues
    /// the recorded transfer (HandlerBindRethrow).
    ///
    /// Lisp conditions and non-local exits are not taken (0): they were
    /// signalled where they were raised, or are on their way elsewhere.
    /// </summary>
    public static int HandlerBindFilter(object exObj)
    {
        if (exObj is not Exception ex || !NeedsRewrap(ex)) return 0;
        var outcome = SignalRawException(ex);
        if (outcome.Transfer == null && !outcome.DebuggerConsidered)
        {
            outcome.DebuggerConsidered = true;
            if (ConditionSystem.UnhandledErrorsInvokeDebugger)
            {
                try
                {
                    ConditionSystem.InvokeDebugger(outcome.Condition);
                }
                catch (Exception transfer)
                {
                    outcome.Transfer = Detached(transfer);
                }
            }
        }
        return 1;
    }

    /// <summary>
    /// The catch block of HANDLER-BIND, after HandlerBindFilter took the
    /// exception: continue the non-local exit a handler took, or unwind with the
    /// already signalled condition. Always throws.
    /// </summary>
    public static void HandlerBindRethrow(object exObj)
    {
        var ex = (Exception)exObj;
        if (_handlerBindOutcomes.TryGetValue(ex, out var outcome))
        {
            _handlerBindOutcomes.Remove(ex);
            if (outcome.Transfer != null)
            {
                var stale = StaleTransferError(outcome.Transfer);
                if (stale != null) throw stale;
                System.Runtime.ExceptionServices.ExceptionDispatchInfo.Capture(outcome.Transfer).Throw();
            }
            throw LispErrorException.WithoutSignal(outcome.Condition);
        }
        RewrapNonLispException(ex);
    }

    /// <summary>
    /// The CONTROL-ERROR for a handler transfer whose target was established
    /// inside this HANDLER-BIND (a restart or a CATCH between it and the raise
    /// point), or null when the target is still there. Those frames have been
    /// unwound by the time the transfer can be taken; rethrowing the transfer
    /// would travel to the top of the thread with nothing to receive it. It is
    /// signalled without this HANDLER-BIND's own cluster, the handlers that
    /// were disabled while the handler that asked for the transfer ran.
    /// </summary>
    private static LispErrorException? StaleTransferError(Exception transfer)
    {
        string? what = transfer switch
        {
            RestartInvocationException rie when !RestartClusterStack.HasTag(rie.Tag) => "restart",
            CatchThrowException cte when !CatchTagStack.HasMatchingCatch(cte.Tag) => "catch tag",
            _ => null
        };
        if (what == null) return null;
        var top = HandlerClusterStack.Top;
        if (top != null) HandlerClusterStack.PopCluster();
        try
        {
            return new LispErrorException(new LispControlError(
                $"A HANDLER-BIND handler for a .NET exception transferred to a {what} established inside that HANDLER-BIND, which was unwound before the transfer could be taken"));
        }
        finally
        {
            if (top != null) HandlerClusterStack.PushCluster(top);
        }
    }

    /// <summary>The condition a raw .NET exception becomes: the ANSI type for
    /// the well-known ones, else a PROGRAM-ERROR carrying the CLR type. Same
    /// conversion as RewrapNonLispException, without the throw.</summary>
    private static LispCondition ClrExceptionCondition(Exception ex)
    {
        var mapped = MapWellKnownClrException(ex);
        if (mapped != null) return mapped;
        return new LispProgramError(ClrExceptionText(ex))
        { ClrExceptionType = ex.GetType(), ClrException = ex };
    }

    /// <summary>The text of the PROGRAM-ERROR a raw .NET exception becomes: its message, with the
    /// type and the whole stack under dotcl:*debug-stacktrace*. An InvalidOperationException that says a
    /// collection was changed by two threads at once ("concurrent update" / "exclusive access", from
    /// Dictionary, HashSet and List) also gets the first frames of its stack, because that failure
    /// shows up once in a long run and the Lisp condition otherwise names no table.</summary>
    internal static string ClrExceptionText(Exception ex)
    {
        var stack = ex.StackTrace;
        if (string.IsNullOrEmpty(stack)) return ex.Message;
        if (Startup.DebugStacktrace)
            return ex.Message + "\n[.NET " + ex.GetType().Name + "]\n" + stack;
        if (ex is InvalidOperationException
            && (ex.Message.IndexOf("concurrent update", StringComparison.OrdinalIgnoreCase) >= 0
                || ex.Message.IndexOf("exclusive access", StringComparison.OrdinalIgnoreCase) >= 0))
        {
            var lines = stack.Split('\n');
            var take = Math.Min(lines.Length, 12);
            return ex.Message + "\n[.NET " + ex.GetType().Name + ", first " + take + " frames]\n"
                + string.Join("\n", lines, 0, take).TrimEnd('\r', '\n');
        }
        return ex.Message;
    }

    /// <summary>
    /// Establish a handler-bind cluster and run a thunk under it. Mirrors what
    /// compile-handler-bind emits (PushCluster / try body / catch -> rewrap /
    /// finally PopCluster), but callable from Lisp so the emit-free tree-walk
    /// interpreter (%mini-eval) can implement handler-bind / handler-case
    /// without generating code. Uses no Reflection.Emit.
    /// args: (handler-alist thunk) where handler-alist is a list of
    /// (type-spec . handler-function) and thunk is a 0-arg function.
    /// </summary>
    public static LispObject CallWithHandlerCluster(LispObject[] args)
    {
        var alist = args[0];
        var thunk = CoerceToFunction(args[1]);
        var bindings = new System.Collections.Generic.List<HandlerBinding>();
        for (var c = alist; c is Cons cc; c = cc.Cdr)
        {
            if (cc.Car is Cons pair)
                bindings.Add(new HandlerBinding(pair.Car, CoerceToFunction(pair.Cdr)));
        }
        HandlerClusterStack.PushCluster(bindings.ToArray());
        try
        {
            return thunk.Invoke();
        }
        // The filter is what keeps this frame out of the way of everything it does
        // not convert. Catching every exception and letting RewrapNonLispException
        // rethrow the pass-through ones restarted dispatch from inside this handler
        // at every level, and each restarted dispatch stays on the stack while the
        // exception keeps travelling: so a condition escaping deep interpreted
        // recursion (one of these frames per interpreted HANDLER-BIND / HANDLER-CASE)
        // cost stack proportional to the depth and died as an uncatchable .NET
        // StackOverflowException. Same defect the compiled HANDLER-CASE had.
        // Raw .NET exceptions are signalled from the filter, before the frames
        // that raised them unwind: see HandlerBindFilter.
        catch (Exception e) when (HandlerBindFilter(e) != 0)
        {
            HandlerBindRethrow(e); // always throws
            throw; // unreachable
        }
        finally
        {
            HandlerClusterStack.PopCluster();
        }
    }

    /// <summary>
    /// HANDLER-CASE for the tree-walk interpreter. Same arguments and the same
    /// cluster as CallWithHandlerCluster: each handler function performs the
    /// clause's non-local exit, so a condition that is SIGNALLED to a clause
    /// never reaches this frame as an exception.
    ///
    /// What this adds is the other half of what a compiled HANDLER-CASE takes: a
    /// LispErrorException that arrives here unsignalled, or signalled while this
    /// cluster was not active, is matched by its condition's type against the
    /// clause types, first match wins (ControlFlowFilters.HandlerCaseClause).
    /// Without it the interpreter's HANDLER-CASE, a HANDLER-BIND underneath,
    /// only ever saw signalled conditions, so an error that unwinds without a
    /// signal (the debugger's own report once a returning *DEBUGGER-HOOK* has
    /// had its turn) was caught by compiled code and escaped interpreted code.
    ///
    /// The clause runs after the cluster is popped, as the compiled clause body
    /// runs after its finally.
    /// </summary>
    public static LispObject CallWithHandlerCase(LispObject[] args)
    {
        var alist = args[0];
        var thunk = CoerceToFunction(args[1]);
        var bindings = new System.Collections.Generic.List<HandlerBinding>();
        for (var c = alist; c is Cons cc; c = cc.Cdr)
        {
            if (cc.Car is Cons pair)
                bindings.Add(new HandlerBinding(pair.Car, CoerceToFunction(pair.Cdr)) { ForHandlerCase = true });
        }
        var cluster = bindings.ToArray();
        int clause = -1;
        LispCondition? caught = null;
        HandlerClusterStack.PushCluster(cluster);
        try
        {
            return thunk.Invoke();
        }
        catch (Exception e) when (HandlerBindFilter(e) != 0)
        {
            HandlerBindRethrow(e); // always throws
            throw; // unreachable
        }
        catch (LispErrorException lee) when ((clause = UnsignalledClause(lee, cluster)) >= 0)
        {
            caught = lee.Condition;
        }
        finally
        {
            HandlerClusterStack.PopCluster();
        }
        return cluster[clause].Handler!.Invoke(new LispObject[] { caught! });
    }

    /// <summary>The first clause of CLUSTER whose type the condition LEE carries
    /// satisfies, or -1. The type test a compiled HANDLER-CASE filter applies to a
    /// LispErrorException.</summary>
    private static int UnsignalledClause(LispErrorException lee, HandlerBinding[] cluster)
    {
        for (int i = 0; i < cluster.Length; i++)
            if (IsTruthy(Typep(lee.Condition, cluster[i].TypeSpec))) return i;
        return -1;
    }

    /// <summary>Index of TAG in TAGS by identity, or -1. Used from an exception
    /// filter, so it must not allocate or signal.</summary>
    private static int IndexOfTag(System.Collections.Generic.List<object> tags, object tag)
    {
        for (int i = 0; i < tags.Count; i++)
            if (ReferenceEquals(tags[i], tag)) return i;
        return -1;
    }

    /// <summary>True for an exception RewrapNonLispException would actually convert.
    /// Everything else it rethrows untouched, so there is no reason to catch it.</summary>
    private static bool NeedsRewrap(Exception ex)
        => ex is not LispErrorException && !IsLispControlFlowException(ex);

    /// <summary>
    /// restart-case for the tree-walk interpreter. args: (specs thunk) where specs
    /// is a list of (name-symbol . handler-function). Establishes the restart
    /// cluster, runs the body thunk; if an invoke-restart targets one of these
    /// restarts (matched by tag via RestartInvocationException), pops the cluster
    /// and runs that restart's handler with the invocation arguments: mirroring
    /// compile-restart-case. Emit-free.
    /// </summary>
    public static LispObject CallWithRestartCluster(LispObject[] args)
    {
        var names = new System.Collections.Generic.List<Symbol?>();
        var handlers = new System.Collections.Generic.List<LispFunction>();
        var tags = new System.Collections.Generic.List<object>();
        var options = new System.Collections.Generic.List<LispObject[]?>();
        for (var c = args[0]; c is Cons cc; c = cc.Cdr)
        {
            // Two spec shapes: (name . handler), and (name handler report
            // interactive test) with each option NIL when absent.
            var pair = (Cons)cc.Car;
            names.Add(pair.Car as Symbol);
            if (pair.Cdr is Cons opts)
            {
                handlers.Add(CoerceToFunction(opts.Car));
                var o = new LispObject[3];
                var tail = opts.Cdr;
                for (int k = 0; k < 3; k++)
                {
                    o[k] = tail is Cons t ? t.Car : Nil.Instance;
                    tail = tail is Cons t2 ? t2.Cdr : Nil.Instance;
                }
                options.Add(o);
            }
            else
            {
                handlers.Add(CoerceToFunction(pair.Cdr));
                options.Add(null);
            }
            tags.Add(new object());
        }
        var thunk = CoerceToFunction(args[1]);
        var restarts = new LispRestart[names.Count];
        for (int i = 0; i < names.Count; i++)
        {
            var o = options[i];
            var report = o?[0];
            restarts[i] = new LispRestart(names[i]?.Name ?? "NIL", _ => Nil.Instance,
                (report as LispString)?.Value, tags[i], false)
            { NameSymbol = names[i] };
            if (o == null) continue;
            if (report is not Nil && report is not LispString) restarts[i].ReportFunction = report;
            if (o[1] is not Nil) restarts[i].InteractiveFunction = o[1];
            if (o[2] is not Nil) restarts[i].TestFunction = o[2];
        }
        RestartClusterStack.PushCluster(restarts);
        bool popped = false;
        try
        {
            return thunk.Invoke();
        }
        // Filter rather than catch-and-rethrow, for the reason spelled out on
        // CallWithHandlerCluster: an invoke-restart aimed at an OUTER restart-case
        // must not enter this frame at all, or nested restart-cases stack one
        // restarted dispatch each on the way out.
        catch (Exception e) when (EffectiveException(e, false) is RestartInvocationException rie0
                                  && IndexOfTag(tags, rie0.Tag) >= 0)
        {
            var rie = (RestartInvocationException)EffectiveException(e, true);
            int idx = IndexOfTag(tags, rie.Tag);
            RestartClusterStack.PopCluster();
            popped = true;
            return handlers[idx].Invoke(rie.Arguments); // handler runs outside the cluster
        }
        finally
        {
            if (!popped) RestartClusterStack.PopCluster();
        }
    }

    /// <summary>
    /// restart-bind for the tree-walk interpreter. args: (specs thunk) where specs
    /// is a list of (name-symbol . handler-function). The handlers run in place
    /// (IsBindRestart) when their restart is invoked. Emit-free.
    /// </summary>
    public static LispObject CallWithRestartBind(LispObject[] args)
    {
        var restarts = new System.Collections.Generic.List<LispRestart>();
        for (var c = args[0]; c is Cons cc; c = cc.Cdr)
        {
            var pair = (Cons)cc.Car;
            var name = (Symbol)pair.Car;
            var hfn = CoerceToFunction(pair.Cdr);
            restarts.Add(new LispRestart(name.Name, a => hfn.Invoke(a), null, new object(), true)
            { NameSymbol = name });
        }
        var thunk = CoerceToFunction(args[1]);
        RestartClusterStack.PushCluster(restarts.ToArray());
        try
        {
            return thunk.Invoke();
        }
        finally
        {
            RestartClusterStack.PopCluster();
        }
    }

    /// <summary>Push a handler cluster from ((type-spec . handler-fn) ...). Paired with
    /// %POP-HANDLER-CLUSTER (via unwind-protect) by the HANDLER-BIND macro expansion, so
    /// the expansion keeps the body INLINE (progn) rather than in a lambda thunk; code
    /// walkers can then walk into the body. Same cluster mechanism as the
    /// HANDLER-BIND special form; HandlerClusterStack.Signal restores clusters in a
    /// finally, so the pop stays balanced even on a non-local exit from a handler.</summary>
    public static LispObject PushHandlerCluster(LispObject bindingsList)
    {
        var bindings = new System.Collections.Generic.List<HandlerBinding>();
        for (var c = bindingsList; c is Cons cc; c = cc.Cdr)
            if (cc.Car is Cons pair)
                bindings.Add(new HandlerBinding(pair.Car, CoerceToFunction(pair.Cdr)));
        HandlerClusterStack.PushCluster(bindings.ToArray());
        return Nil.Instance;
    }

    public static LispObject PopHandlerCluster()
    {
        HandlerClusterStack.PopCluster();
        return Nil.Instance;
    }

    /// <summary>Push a restart cluster from ((name . handler-fn) ...). Paired with
    /// %POP-RESTART-CLUSTER by the RESTART-BIND macro expansion.</summary>
    public static LispObject PushRestartCluster(LispObject bindingsList)
    {
        var restarts = new System.Collections.Generic.List<LispRestart>();
        for (var c = bindingsList; c is Cons cc; c = cc.Cdr)
        {
            // An ANONYMOUS restart: (nil () :report ... ) in RESTART-CASE, or
            // WITH-SIMPLE-RESTART with a NIL name: is legal (CLHS): it cannot be
            // found by name, but it is still established and still shows up in
            // COMPUTE-RESTARTS. NIL is its own class here rather than a Symbol, so
            // the `pair.Car is Symbol` test silently DROPPED it and the restart was
            // never established at all (ansi-test RESTART-CASE.35,
            // WITH-SIMPLE-RESTART.8). COMPILE-RESTART-CASE emits the name as the
            // string "NIL" with no NameSymbol, which is what is mirrored here.
            if (cc.Car is Cons pair && (pair.Car is Symbol || pair.Car is Nil))
            {
                var name = pair.Car as Symbol;
                // Two spec shapes. (name . handler) is the original; the RESTART-BIND
                // expansion now emits (name handler desc report test interactive) so
                // the options survive into the interpreted path (they used to be
                // dropped by the macro). Telling them apart is unambiguous: in the
                // old shape the cdr IS the handler, in the new one it is a list.
                LispObject rest = pair.Cdr;
                LispFunction hfn;
                LispObject? desc = null, report = null, test = null, inter = null;
                if (rest is Cons opts)
                {
                    hfn = CoerceToFunction(opts.Car);
                    var tail = opts.Cdr;
                    LispObject Pop()
                    {
                        if (tail is not Cons t) return Nil.Instance;
                        tail = t.Cdr;
                        return t.Car;
                    }
                    var d = Pop(); var r = Pop(); var te = Pop(); var i = Pop();
                    if (d is not Nil) desc = d;
                    if (r is not Nil) report = r;
                    if (te is not Nil) test = te;
                    if (i is not Nil) inter = i;
                }
                else hfn = CoerceToFunction(rest);
                var restart = new LispRestart(name?.Name ?? "NIL", a => hfn.Invoke(a),
                    (desc as LispString)?.Value, new object(), true) { NameSymbol = name };
                if (report != null) restart.ReportFunction = report;
                if (test != null) restart.TestFunction = test;
                if (inter != null) restart.InteractiveFunction = inter;
                restarts.Add(restart);
            }
        }
        RestartClusterStack.PushCluster(restarts.ToArray());
        return Nil.Instance;
    }

    public static LispObject PopRestartCluster()
    {
        RestartClusterStack.PopCluster();
        return Nil.Instance;
    }

    internal static void RegisterCoreBuiltins()
    {
        // CAR, CDR
        Startup.RegisterUnary("CAR", Runtime.Car);
        Startup.RegisterUnary("CDR", Runtime.Cdr);
        // cXXr compound accessors
        Startup.RegisterUnary("CAAR", o => Runtime.Car(Runtime.Car(o)));
        Startup.RegisterUnary("CADR", o => Runtime.Car(Runtime.Cdr(o)));
        Startup.RegisterUnary("CDAR", o => Runtime.Cdr(Runtime.Car(o)));
        Startup.RegisterUnary("CDDR", o => Runtime.Cdr(Runtime.Cdr(o)));
        Startup.RegisterUnary("CAAAR", o => Runtime.Car(Runtime.Car(Runtime.Car(o))));
        Startup.RegisterUnary("CAADR", o => Runtime.Car(Runtime.Car(Runtime.Cdr(o))));
        Startup.RegisterUnary("CADAR", o => Runtime.Car(Runtime.Cdr(Runtime.Car(o))));
        Startup.RegisterUnary("CADDR", o => Runtime.Car(Runtime.Cdr(Runtime.Cdr(o))));
        Startup.RegisterUnary("CDAAR", o => Runtime.Cdr(Runtime.Car(Runtime.Car(o))));
        Startup.RegisterUnary("CDADR", o => Runtime.Cdr(Runtime.Car(Runtime.Cdr(o))));
        Startup.RegisterUnary("CDDAR", o => Runtime.Cdr(Runtime.Cdr(Runtime.Car(o))));
        Startup.RegisterUnary("CDDDR", o => Runtime.Cdr(Runtime.Cdr(Runtime.Cdr(o))));
        Startup.RegisterUnary("CAAAAR", o => Runtime.Car(Runtime.Car(Runtime.Car(Runtime.Car(o)))));
        Startup.RegisterUnary("CAAADR", o => Runtime.Car(Runtime.Car(Runtime.Car(Runtime.Cdr(o)))));
        Startup.RegisterUnary("CAADAR", o => Runtime.Car(Runtime.Car(Runtime.Cdr(Runtime.Car(o)))));
        Startup.RegisterUnary("CAADDR", o => Runtime.Car(Runtime.Car(Runtime.Cdr(Runtime.Cdr(o)))));
        Startup.RegisterUnary("CADAAR", o => Runtime.Car(Runtime.Cdr(Runtime.Car(Runtime.Car(o)))));
        Startup.RegisterUnary("CADADR", o => Runtime.Car(Runtime.Cdr(Runtime.Car(Runtime.Cdr(o)))));
        Startup.RegisterUnary("CADDAR", o => Runtime.Car(Runtime.Cdr(Runtime.Cdr(Runtime.Car(o)))));
        Startup.RegisterUnary("CADDDR", o => Runtime.Car(Runtime.Cdr(Runtime.Cdr(Runtime.Cdr(o)))));
        Startup.RegisterUnary("CDAAAR", o => Runtime.Cdr(Runtime.Car(Runtime.Car(Runtime.Car(o)))));
        Startup.RegisterUnary("CDAADR", o => Runtime.Cdr(Runtime.Car(Runtime.Car(Runtime.Cdr(o)))));
        Startup.RegisterUnary("CDADAR", o => Runtime.Cdr(Runtime.Car(Runtime.Cdr(Runtime.Car(o)))));
        Startup.RegisterUnary("CDADDR", o => Runtime.Cdr(Runtime.Car(Runtime.Cdr(Runtime.Cdr(o)))));
        Startup.RegisterUnary("CDDAAR", o => Runtime.Cdr(Runtime.Cdr(Runtime.Car(Runtime.Car(o)))));
        Startup.RegisterUnary("CDDADR", o => Runtime.Cdr(Runtime.Cdr(Runtime.Car(Runtime.Cdr(o)))));
        Startup.RegisterUnary("CDDDAR", o => Runtime.Cdr(Runtime.Cdr(Runtime.Cdr(Runtime.Car(o)))));
        Startup.RegisterUnary("CDDDDR", o => Runtime.Cdr(Runtime.Cdr(Runtime.Cdr(Runtime.Cdr(o)))));

        // LENGTH
        Startup.RegisterUnary("LENGTH", Runtime.Length);

        // Symbol accessors
        Startup.RegisterUnary("SYMBOL-NAME", Runtime.SymbolName);
        Startup.RegisterUnary("SYMBOL-VALUE", Runtime.SymbolValue);
        Startup.RegisterUnary("SYMBOL-PACKAGE", Runtime.SymbolPackage);
        Emitter.CilAssembler.RegisterFunction("(SETF SYMBOL-VALUE)", new LispFunction(args => {
            if (args.Length != 2)
                throw new LispErrorException(new LispProgramError("(SETF SYMBOL-VALUE): expected 2 arguments"));
            return Runtime.SetSymbolValue(args[1], args[0]);
        }, "(SETF SYMBOL-VALUE)", 2));
        Emitter.CilAssembler.RegisterFunction("(SETF SYMBOL-FUNCTION)", new LispFunction(args => {
            if (args.Length != 2)
                throw new LispErrorException(new LispProgramError("(SETF SYMBOL-FUNCTION): expected 2 arguments"));
            if (args[0] is not LispFunction fn)
                throw new LispErrorException(new LispTypeError("(SETF SYMBOL-FUNCTION): not a function", args[0]));
            var sym = Runtime.GetSymbol(args[1], "(SETF SYMBOL-FUNCTION)");
            Runtime.ForgetMacroOnFunctionDefinition(sym);
            sym.Function = fn;
            Emitter.CilAssembler.RegisterFunction(sym.Name, fn);
            return args[0];
        }, "(SETF SYMBOL-FUNCTION)", 2));

        // FIND-ALL-SYMBOLS
        Startup.RegisterUnary("FIND-ALL-SYMBOLS", Runtime.FindAllSymbols);

        // %PROGV-BIND, %PROGV-UNBIND
        Startup.RegisterBinary("%PROGV-BIND", DynamicBindings.ProgvBind);
        Startup.RegisterBinary("%SET-SYMBOL-VALUE-UNCHECKED", (sym, val) => Runtime.SetSymbolValueUnchecked(sym, val));
        // (%SET-SYMBOL-DECLARED-TYPE sym type): the proclaimed type of a special variable (T clears it).
        Startup.RegisterBinary("%SET-SYMBOL-DECLARED-TYPE", (sym, ty) =>
        {
            if (sym is Symbol s) s.DeclaredType = ty is T ? null : ty;
            return ty;
        });
        Startup.RegisterUnary("%PROGV-UNBIND", DynamicBindings.ProgvUnbind);

        // %MAKE-UNREGISTERED-SYMBOL name package: a fresh symbol whose home
        // package is PACKAGE but which PACKAGE does not hold, so FIND-SYMBOL and
        // INTERN never return it and it is garbage once nothing refers to it.
        // The compiler uses it for names it makes up while compiling one form
        // that must still read as belonging to its own package.
        Startup.RegisterBinary("%MAKE-UNREGISTERED-SYMBOL", (name, pkg) =>
            new Symbol(name is LispString s ? s.Value
                           : throw new LispErrorException(new LispTypeError(
                               "%MAKE-UNREGISTERED-SYMBOL: name is not a string", name, Startup.Sym("STRING"))),
                       pkg as Package
                           ?? throw new LispErrorException(new LispTypeError(
                               "%MAKE-UNREGISTERED-SYMBOL: not a package", pkg, Startup.Sym("PACKAGE")))));

        // %OBJECT-ID, FUNCTION-LAMBDA-EXPRESSION
        Startup.RegisterUnary("%OBJECT-ID", obj =>
            new Fixnum(System.Runtime.CompilerServices.RuntimeHelpers.GetHashCode(obj)));
        // FUNCTION-LAMBDA-EXPRESSION: (values lambda-expression closure-p name).
        // We don't retain source lambda expressions, so the first value is nil.
        // The SECOND value must be true unless the function was DEFINITELY not
        // produced by closing over a non-null lexical environment (CLHS). A
        // LispFunction with a captured Environment is a closure -> true; otherwise
        // nil. Always returning nil mislabelled real closures (ANSI
        // FUNCTION-LAMBDA-EXPRESSION.2). The third value (name) is returned when
        // the function carries one.
        // The name is the symbol whose function cell holds the function. Failing
        // that, a symbol of that name already visible from DOTCL-INTERNAL (the
        // built-ins, which reach CL), and otherwise an uninterned symbol: the
        // name must not be interned anywhere just to be returned.
        static LispObject FunctionLambdaExpressionName(LispFunction nf)
        {
            if (Runtime.FunctionNameObject(nf) is { } found) return found;
            var name = nf.Name!;
            var internalPkg = Package.FindPackage("DOTCL-INTERNAL");
            if (internalPkg != null)
            {
                var (sym, status) = internalPkg.FindSymbol(name);
                if (sym != null && status != SymbolStatus.None) return sym;
            }
            return new Symbol(name, null);
        }
        Startup.RegisterUnary("FUNCTION-LAMBDA-EXPRESSION", obj =>
        {
            if (obj is not LispFunction)
                throw new LispErrorException(new LispTypeError("FUNCTION-LAMBDA-EXPRESSION: not a function", obj, Startup.Sym("FUNCTION")));
            var closureP = (obj is LispFunction lf && lf.Environment != null)
                ? T.Instance : (LispObject)Nil.Instance;
            // A generic function answers the name GENERIC-FUNCTION-NAME answers:
            // (SETF accessor) for a setf one, not its internal key symbol.
            // A macro's expander is named (MACRO-FUNCTION name), as on SBCL.
            LispObject name = obj is GenericFunction gfn ? Runtime.PublicFunctionName(gfn.Name)
                : (obj is LispFunction mf && Runtime.MacroFunctionName(mf) is { } macroName)
                ? new Cons(Startup.Sym("MACRO-FUNCTION"), new Cons(macroName, Nil.Instance))
                : (obj is LispFunction nf && !string.IsNullOrEmpty(nf.Name))
                ? FunctionLambdaExpressionName(nf) : Nil.Instance;
            return MultipleValues.Values(Nil.Instance, closureP, name);
        });

        // BOUNDP
        Emitter.CilAssembler.RegisterFunction("BOUNDP", new LispFunction(args => {
            if (args.Length != 1) throw new LispErrorException(new LispProgramError($"BOUNDP: wrong number of arguments: {args.Length}"));
            return Runtime.Boundp(args[0]);
        }));
        // %SYMBOL-SPECIAL-P
        Startup.RegisterUnary("%SYMBOL-SPECIAL-P", obj => {
            var sym = Runtime.GetSymbol(obj, "%SYMBOL-SPECIAL-P");
            return sym.IsSpecial ? T.Instance : Nil.Instance;
        });
        // %SYMBOL-SPECIAL-SINCE: the number of symbols proclaimed special when SYM became special (0: not special)
        Startup.RegisterUnary("%SYMBOL-SPECIAL-SINCE", obj => Fixnum.Make(Runtime.GetSymbol(obj, "%SYMBOL-SPECIAL-SINCE").SpecialSince));
        // %SPECIAL-EPOCH: how many symbols have been proclaimed special so far (one ignored argument)
        Startup.RegisterUnary("%SPECIAL-EPOCH", _ => Fixnum.Make(Symbol.SpecialEpoch));
        // %GET-VARIABLE-DOCUMENTATION
        Startup.RegisterUnary("%GET-VARIABLE-DOCUMENTATION", Runtime.GetVariableDocumentation);
        // %SET-VARIABLE-DOCUMENTATION symbol doc: NIL removes it
        Startup.RegisterBinary("%SET-VARIABLE-DOCUMENTATION", Runtime.SetVariableDocumentation);
        // %GET-FUNCTION-DOCUMENTATION: bridge [LispDoc]/SetFunctionDoc to the DOCUMENTATION GF
        Startup.RegisterUnary("%GET-FUNCTION-DOCUMENTATION", Runtime.GetFunctionDocumentation);

        // SPECIAL-OPERATOR-P (re-register as variadic for funcall compatibility)
        Startup.RegisterUnary("SPECIAL-OPERATOR-P", Runtime.SpecialOperatorP);

        // SET, SYMBOL-CONSTANT-P, SET-SYMBOL-CONSTANT
        // The shared setter also refuses NIL, T and keywords.
        Startup.RegisterBinary("SET", (symObj, val) => Runtime.SetSymbolValue(symObj, val));
        // Replaces the value of a symbol even when it is a constant (tests of what compiled code does
        // when a constant's storage changes underneath it).
        Startup.RegisterBinary("%FORCE-SYMBOL-VALUE", (symObj, val) => {
            if (symObj is not Symbol sym)
                throw new LispErrorException(new LispTypeError("%FORCE-SYMBOL-VALUE: not a symbol", symObj));
            DynamicBindings.Set(sym, val);
            return val;
        });
        Startup.RegisterUnary("SYMBOL-CONSTANT-P", Runtime.SymbolConstantP);
        Startup.RegisterUnary("SET-SYMBOL-CONSTANT", Runtime.SetSymbolConstant);
        // The DEFCONSTANT primitive: set + mark + refuse a non-EQL redefinition.
        // The interpreter's DEFCONSTANT calls this rather than SET, which now
        // (correctly) refuses to assign a symbol that is already constant.
        Startup.RegisterBinary("%CHECK-SPECIAL-PROCLAMATION", (symObj, op) => Runtime.CheckSpecialProclamation(symObj, op));
        Startup.RegisterUnary("%SYMBOL-MACRO-NAME-CONFLICTS-P", nameObj => Runtime.SymbolMacroNameConflicts(nameObj) ? T.Instance : Nil.Instance);
        Startup.RegisterBinary("%DEFINE-CONSTANT", (symObj, val) => Runtime.DefineConstant(symObj, val));

        // COPY-STRUCTURE, MAKE-SYMBOL
        Startup.RegisterUnary("COPY-STRUCTURE", obj => {
            if (!LispStruct.TryAs(obj, out var s))
                throw new LispErrorException(new LispTypeError("COPY-STRUCTURE: not a structure", obj));
            return LispStruct.Copy(s);
        });
        Startup.RegisterUnary("MAKE-SYMBOL", obj =>
            obj is LispString ls ? new Symbol(ls.Value)
            : obj is LispVector lv && lv.IsCharVector ? new Symbol(lv.ToCharString())
            : throw new LispErrorException(new LispTypeError("MAKE-SYMBOL: not a string", obj)));

        // MAPCAR (variadic). Direct entries for one and two lists, the shapes real
        // code writes: without them the call built an argument array before MAPCAR
        // even started, and the two-list entry also skips copying the lists out of
        // that array into another one.
        var mapcarFn = new LispFunction(args => {
                if (args.Length < 2)
                    throw new LispErrorException(new LispProgramError("MAPCAR: too few arguments"));
                if (args.Length == 2)
                    return Runtime.Mapcar(args[0], args[1]);
                var lists = new LispObject[args.Length - 1];
                Array.Copy(args, 1, lists, 0, lists.Length);
                return Runtime.MapcarN(args[0], lists);
            });
        mapcarFn.SetDirectDelegate((Func<LispObject, LispObject, LispObject>)Runtime.Mapcar);
        mapcarFn.SetDirectDelegate(
            (Func<LispObject, LispObject, LispObject, LispObject>)Runtime.Mapcar2);
        Emitter.CilAssembler.RegisterFunction("MAPCAR", mapcarFn);

        // STRING-TRIM, STRING-LEFT-TRIM, STRING-RIGHT-TRIM
        Startup.RegisterBinary("STRING-TRIM", Runtime.StringTrim);
        Startup.RegisterBinary("STRING-LEFT-TRIM", Runtime.StringLeftTrim);
        Startup.RegisterBinary("STRING-RIGHT-TRIM", Runtime.StringRightTrim);

        // %ATTACH-NUMERIC-COMPARE-FAST-PATHS: called once by cil-stdlib right
        // after its n-ary numeric comparison wrapper defuns (< > <= >= =).
        // Attaches a 2-arg direct delegate to exactly those function INSTANCES
        // (#'< handed to SORT as a comparator is a hot InvokeSlow source: the
        // wrapper is a &rest defun, so every comparison went through the
        // args-array path). The wrapper's 2-arg path reduces to the same
        // Runtime.LessThan-family call and returns the same T/NIL, so the
        // delegate result is identical incl. type errors (same C# comparator).
        // A later user redefinition replaces sym.Function with a fresh object
        // that simply lacks the delegate: clean fallback; a shadowing package
        // defines a different symbol and is unaffected.
        // %ATTACH-ARITH-FAST-PATHS: the same treatment for the n-ary arithmetic
        // wrappers (+ - * /). Handing #'+ to REDUCE cost 104 B per call -- the
        // args array plus the &rest list the wrapper's own lambda list builds --
        // for an addition; two through eight arguments reduce to the same fold.
        Emitter.CilAssembler.RegisterFunction("%ATTACH-ARITH-FAST-PATHS",
            new LispFunction(_ => {
                static void Attach(string name, Func<LispObject, LispObject, LispObject> op)
                {
                    var (sym, status) = Startup.CL.FindSymbol(name);
                    if (status != SymbolStatus.None && sym.Function is LispFunction f
                        && f is not GenericFunction)
                    {
                        f.SetDirectDelegate(op);
                        // Three through eight: the left fold, without the args array and &rest list.
                        f.SetDirectDelegate((Func<LispObject, LispObject, LispObject, LispObject>)
                            ((a, b, c) => op(op(a, b), c)));
                        f.SetDirectDelegate((Func<LispObject, LispObject, LispObject, LispObject, LispObject>)
                            ((a, b, c, d) => op(op(op(a, b), c), d)));
                        f.SetDirectDelegate((Func<LispObject, LispObject, LispObject, LispObject,
                                                 LispObject, LispObject>)
                            ((a, b, c, d, e) => op(op(op(op(a, b), c), d), e)));
                        f.SetDirectDelegate((Func<LispObject, LispObject, LispObject, LispObject,
                                                 LispObject, LispObject, LispObject>)
                            ((a, b, c, d, e, g) => op(op(op(op(op(a, b), c), d), e), g)));
                        f.SetDirectDelegate((Func<LispObject, LispObject, LispObject, LispObject,
                                                 LispObject, LispObject, LispObject, LispObject>)
                            ((a, b, c, d, e, g, h) => op(op(op(op(op(op(a, b), c), d), e), g), h)));
                        f.SetDirectDelegate((Func<LispObject, LispObject, LispObject, LispObject,
                                                 LispObject, LispObject, LispObject, LispObject,
                                                 LispObject>)
                            ((a, b, c, d, e, g, h, i) =>
                                op(op(op(op(op(op(op(a, b), c), d), e), g), h), i)));
                    }
                }
                Attach("+", Runtime.Add);
                Attach("-", Runtime.Subtract);
                Attach("*", Runtime.Multiply);
                Attach("/", Runtime.Divide);
                return Nil.Instance;
            }, "%ATTACH-ARITH-FAST-PATHS", 0));

        Emitter.CilAssembler.RegisterFunction("%ATTACH-NUMERIC-COMPARE-FAST-PATHS",
            new LispFunction(_ => {
                static void Attach(string name, Func<LispObject, LispObject, LispObject> cmp)
                {
                    var (sym, status) = Startup.CL.FindSymbol(name);
                    if (status != SymbolStatus.None && sym.Function is LispFunction f
                        && f is not GenericFunction)
                        f.SetDirectDelegate(cmp);
                }
                Attach("<", Runtime.LessThan);
                Attach(">", Runtime.GreaterThan);
                Attach("<=", Runtime.LessEqual);
                Attach(">=", Runtime.GreaterEqual);
                Attach("=", Runtime.NumEqual);
                return Nil.Instance;
            }, "%ATTACH-NUMERIC-COMPARE-FAST-PATHS", 0));

        // Character comparisons (variadic N-arg). Each chained comparison also
        // gets 2-/3-arg direct entries: exact unrolls of the pairwise loop
        // (same cmp order and errors), skipping the args-array InvokeSlow for
        // the dominant call shapes, e.g. (char<= #\0 c #\9) in digit-char-p.
        static LispFunction NaryCharChain(string opName,
            Func<LispObject, LispObject, LispObject> cmp)
        {
            var fn = new LispFunction(args => {
                if (args.Length == 0) throw new LispErrorException(new LispProgramError($"{opName}: requires at least 1 argument"));
                if (args.Length == 1 && args[0] is not LispChar)
                    throw new LispErrorException(new LispTypeError($"{opName}: not a character", args[0], Startup.Sym("CHARACTER")));
                foreach (var o in args)
                    if (o is not LispChar)
                        throw new LispErrorException(new LispTypeError($"{opName}: not a character", o, Startup.Sym("CHARACTER")));
                for (int i = 1; i < args.Length; i++)
                    if (!Runtime.IsTruthy(cmp(args[i-1], args[i]))) return Nil.Instance;
                return T.Instance;
            });
            fn.SetDirectDelegate((Func<LispObject, LispObject, LispObject>)((a, b) =>
                Runtime.IsTruthy(cmp(a, b)) ? T.Instance : (LispObject)Nil.Instance));
            static void chr(string op, LispObject o)
            {
                if (o is not LispChar)
                    throw new LispErrorException(new LispTypeError($"{op}: not a character", o, Startup.Sym("CHARACTER")));
            }
            fn.SetDirectDelegate((Func<LispObject, LispObject, LispObject, LispObject>)((a, b, c) =>
            { chr(opName, a); chr(opName, b); chr(opName, c);
                return Runtime.IsTruthy(cmp(a, b)) && Runtime.IsTruthy(cmp(b, c))
                    ? T.Instance : (LispObject)Nil.Instance; }));
            fn.SetDirectDelegate((Func<LispObject, LispObject, LispObject, LispObject, LispObject>)((a, b, c, d) =>
            { chr(opName, a); chr(opName, b); chr(opName, c); chr(opName, d);
                return Runtime.IsTruthy(cmp(a, b)) && Runtime.IsTruthy(cmp(b, c))
                && Runtime.IsTruthy(cmp(c, d)) ? T.Instance : (LispObject)Nil.Instance; }));
            return fn;
        }
        Emitter.CilAssembler.RegisterFunction("CHAR=",  NaryCharChain("CHAR=",  Runtime.CharEqual));
        Emitter.CilAssembler.RegisterFunction("CHAR<",  NaryCharChain("CHAR<",  Runtime.CharLt));
        Emitter.CilAssembler.RegisterFunction("CHAR>",  NaryCharChain("CHAR>",  Runtime.CharGt));
        Emitter.CilAssembler.RegisterFunction("CHAR<=", NaryCharChain("CHAR<=", Runtime.CharLe));
        Emitter.CilAssembler.RegisterFunction("CHAR>=", NaryCharChain("CHAR>=", Runtime.CharGe));
        var charNeFn = new LispFunction(args => {
            if (args.Length == 0) throw new LispErrorException(new LispProgramError("CHAR/=: requires at least 1 argument"));
            if (args.Length == 1 && args[0] is not LispChar)
                throw new LispErrorException(new LispTypeError("CHAR/=: not a character", args[0], Startup.Sym("CHARACTER")));
            for (int i = 0; i < args.Length; i++)
                for (int j = i + 1; j < args.Length; j++)
                    if (Runtime.IsTruthy(Runtime.CharEqual(args[i], args[j]))) return Nil.Instance;
            return T.Instance;
        });
        // All-pairs inequality: (0,1) / (0,1),(0,2),(1,2): same pair order.
        charNeFn.SetDirectDelegate((Func<LispObject, LispObject, LispObject>)((a, b) =>
            Runtime.IsTruthy(Runtime.CharEqual(a, b)) ? Nil.Instance : (LispObject)T.Instance));
        charNeFn.SetDirectDelegate((Func<LispObject, LispObject, LispObject, LispObject>)((a, b, c) =>
            Runtime.IsTruthy(Runtime.CharEqual(a, b)) || Runtime.IsTruthy(Runtime.CharEqual(a, c))
            || Runtime.IsTruthy(Runtime.CharEqual(b, c)) ? Nil.Instance : (LispObject)T.Instance));
        Emitter.CilAssembler.RegisterFunction("CHAR/=", charNeFn);
        // Case-insensitive character comparisons
        static char foldCI(LispObject o, string fn) => o is LispChar c ? Runtime.CharFoldCase(c)
            : throw new LispErrorException(new LispTypeError($"{fn}: not a character", o));
        var charEqualFn = new LispFunction(args => {
            if (args.Length < 1) throw new LispErrorException(new LispProgramError("CHAR-EQUAL: requires at least 1 argument"));
            foreach (var o in args) foldCI(o, "CHAR-EQUAL");
            for (int i = 1; i < args.Length; i++)
                if (foldCI(args[i-1], "CHAR-EQUAL") != foldCI(args[i], "CHAR-EQUAL")) return Nil.Instance;
            if (args.Length == 1) foldCI(args[0], "CHAR-EQUAL");
            return T.Instance;
        });
        // 2-arg direct entry: exactly the args.Length==2 loop iteration
        // (one pairwise fold-compare; the length-1 branch can't fire).
        charEqualFn.SetDirectDelegate((Func<LispObject, LispObject, LispObject>)((a, b) =>
            foldCI(a, "CHAR-EQUAL") != foldCI(b, "CHAR-EQUAL") ? Nil.Instance : (LispObject)T.Instance));
        charEqualFn.SetDirectDelegate((Func<LispObject, LispObject, LispObject, LispObject>)((a, b, c) =>
        {
            var fa = foldCI(a, "CHAR-EQUAL"); var fb = foldCI(b, "CHAR-EQUAL"); var fc = foldCI(c, "CHAR-EQUAL");
            return fa != fb || fb != fc ? Nil.Instance : (LispObject)T.Instance;
        }));
        charEqualFn.SetDirectDelegate((Func<LispObject, LispObject, LispObject, LispObject, LispObject>)((a, b, c, d) =>
        {
            var fa = foldCI(a, "CHAR-EQUAL"); var fb = foldCI(b, "CHAR-EQUAL");
            var fc = foldCI(c, "CHAR-EQUAL"); var fd = foldCI(d, "CHAR-EQUAL");
            return fa != fb || fb != fc || fc != fd ? Nil.Instance : (LispObject)T.Instance;
        }));
        Emitter.CilAssembler.RegisterFunction("CHAR-EQUAL", charEqualFn);
        Emitter.CilAssembler.RegisterFunction("CHAR-NOT-EQUAL", new LispFunction(args => {
            if (args.Length < 1) throw new LispErrorException(new LispProgramError("CHAR-NOT-EQUAL: requires at least 1 argument"));
            foreach (var o in args) foldCI(o, "CHAR-NOT-EQUAL");
            for (int i = 0; i < args.Length; i++)
                for (int j = i+1; j < args.Length; j++)
                    if (foldCI(args[i], "CHAR-NOT-EQUAL") == foldCI(args[j], "CHAR-NOT-EQUAL")) return Nil.Instance;
            if (args.Length == 1) foldCI(args[0], "CHAR-NOT-EQUAL");
            return T.Instance;
        }));
        var charLesspFn = new LispFunction(args => {
            if (args.Length < 1) throw new LispErrorException(new LispProgramError("CHAR-LESSP: requires at least 1 argument"));
            foreach (var o in args) foldCI(o, "CHAR-LESSP");
            for (int i = 1; i < args.Length; i++)
                if (foldCI(args[i-1], "CHAR-LESSP") >= foldCI(args[i], "CHAR-LESSP")) return Nil.Instance;
            if (args.Length == 1) foldCI(args[0], "CHAR-LESSP");
            return T.Instance;
        });
        charLesspFn.SetDirectDelegate((Func<LispObject, LispObject, LispObject>)((a, b) =>
            foldCI(a, "CHAR-LESSP") >= foldCI(b, "CHAR-LESSP") ? Nil.Instance : (LispObject)T.Instance));
        Emitter.CilAssembler.RegisterFunction("CHAR-LESSP", charLesspFn);
        Emitter.CilAssembler.RegisterFunction("CHAR-GREATERP", new LispFunction(args => {
            if (args.Length < 1) throw new LispErrorException(new LispProgramError("CHAR-GREATERP: requires at least 1 argument"));
            foreach (var o in args) foldCI(o, "CHAR-GREATERP");
            for (int i = 1; i < args.Length; i++)
                if (foldCI(args[i-1], "CHAR-GREATERP") <= foldCI(args[i], "CHAR-GREATERP")) return Nil.Instance;
            if (args.Length == 1) foldCI(args[0], "CHAR-GREATERP");
            return T.Instance;
        }));
        Emitter.CilAssembler.RegisterFunction("CHAR-NOT-LESSP", new LispFunction(args => {
            if (args.Length < 1) throw new LispErrorException(new LispProgramError("CHAR-NOT-LESSP: requires at least 1 argument"));
            foreach (var o in args) foldCI(o, "CHAR-NOT-LESSP");
            for (int i = 1; i < args.Length; i++)
                if (foldCI(args[i-1], "CHAR-NOT-LESSP") < foldCI(args[i], "CHAR-NOT-LESSP")) return Nil.Instance;
            if (args.Length == 1) foldCI(args[0], "CHAR-NOT-LESSP");
            return T.Instance;
        }));
        Emitter.CilAssembler.RegisterFunction("CHAR-NOT-GREATERP", new LispFunction(args => {
            if (args.Length < 1) throw new LispErrorException(new LispProgramError("CHAR-NOT-GREATERP: requires at least 1 argument"));
            foreach (var o in args) foldCI(o, "CHAR-NOT-GREATERP");
            for (int i = 1; i < args.Length; i++)
                if (foldCI(args[i-1], "CHAR-NOT-GREATERP") > foldCI(args[i], "CHAR-NOT-GREATERP")) return Nil.Instance;
            if (args.Length == 1) foldCI(args[0], "CHAR-NOT-GREATERP");
            return T.Instance;
        }));

        // Readtable functions
        Emitter.CilAssembler.RegisterFunction("COPY-READTABLE",
            new LispFunction(args => {
                if (args.Length > 2)
                    throw new LispErrorException(new LispProgramError($"COPY-READTABLE: too many arguments: {args.Length} (expected at most 2)"));
                LispReadtable from = args.Length == 0
                    ? (LispReadtable)DynamicBindings.Get(Startup.Sym("*READTABLE*"))
                    : ReadtableArg("COPY-READTABLE", args[0]);
                if (args.Length >= 2 && args[1] is not Nil)
                {
                    var toRt = ReadtableToModify("COPY-READTABLE", args[1]);
                    toRt.CopyFrom(from);
                    return toRt;
                }
                return from.Clone();
            }));
        Emitter.CilAssembler.RegisterFunction("READTABLEP",
            new LispFunction(args => {
                if (args.Length != 1)
                    throw new LispErrorException(new LispProgramError($"READTABLEP: expected 1 argument, got {args.Length}"));
                return args[0] is LispReadtable ? (LispObject)T.Instance : Nil.Instance;
            }));
        Emitter.CilAssembler.RegisterFunction("READTABLE-CASE", new LispFunction(args => {
            if (args.Length != 1)
                throw new LispErrorException(new LispProgramError($"READTABLE-CASE: wrong number of arguments: {args.Length} (expected 1)"));
            if (args[0] is not LispReadtable rt)
                throw new LispErrorException(new LispTypeError("READTABLE-CASE: not a readtable", args[0], Startup.Sym("READTABLE")));
            return Startup.Keyword(rt.Case.ToString().ToUpperInvariant());
        }));
        Emitter.CilAssembler.RegisterFunction("%SET-READTABLE-CASE", new LispFunction(args => {
            if (args.Length < 2) throw new System.Exception("%SET-READTABLE-CASE: requires readtable and case arguments");
            if (args[0] is not LispReadtable rt) throw new LispErrorException(new LispTypeError("%SET-READTABLE-CASE: not a readtable", args[0]));
            var caseSym = args[1] as Symbol ?? throw new LispErrorException(new LispTypeError("%SET-READTABLE-CASE: case must be a keyword symbol", args[1]));
            rt.Case = caseSym.Name switch {
                "UPCASE" => ReadtableCase.Upcase,
                "DOWNCASE" => ReadtableCase.Downcase,
                "PRESERVE" => ReadtableCase.Preserve,
                "INVERT" => ReadtableCase.Invert,
                _ => throw new LispErrorException(new LispTypeError($"%SET-READTABLE-CASE: invalid case {caseSym.Name}", args[1]))
            };
            return args[1];
        }));
        Emitter.CilAssembler.RegisterFunction("SET-SYNTAX-FROM-CHAR", new LispFunction(args => {
            if (args.Length < 2)
                throw new LispErrorException(new LispProgramError(
                    "SET-SYNTAX-FROM-CHAR: requires 2+ arguments"));
            // Both arguments are characters; a bare cast would raise
            // InvalidCastException, which reaches the user as PROGRAM-ERROR with
            // no datum. (setf (readtable-case ...) 'x) style slips land here.
            char toChar = RequireChar("SET-SYNTAX-FROM-CHAR", args[0]);
            char fromChar = RequireChar("SET-SYNTAX-FROM-CHAR", args[1]);
            var toRt = args.Length >= 3 ? ReadtableToModify("SET-SYNTAX-FROM-CHAR", args[2])
                : (LispReadtable)DynamicBindings.Get(Startup.Sym("*READTABLE*"));
            var fromRt = args.Length >= 4 ? ReadtableArg("SET-SYNTAX-FROM-CHAR", args[3])
                : Startup.StandardReadtable;
            toRt.CopySyntax(toChar, fromChar, fromRt);
            return T.Instance;
        }).WithArgCount(2, 4));
        Emitter.CilAssembler.RegisterFunction("GET-MACRO-CHARACTER", new LispFunction(args => {
            if (args.Length == 0) throw new LispErrorException(new LispProgramError("GET-MACRO-CHARACTER: too few arguments: 0 (expected at least 1)"));
            if (args.Length > 2) throw new LispErrorException(new LispProgramError($"GET-MACRO-CHARACTER: too many arguments: {args.Length} (expected at most 2)"));
            char ch = RequireChar("GET-MACRO-CHARACTER", args[0]);
            var rt = args.Length >= 2 ? ReadtableArg("GET-MACRO-CHARACTER", args[1])
                : (LispReadtable)DynamicBindings.Get(Startup.Sym("*READTABLE*"));
            var fn = rt.GetMacroFunction(ch);
            bool nonTerm = rt.IsNonTerminating(ch);
            if (fn == null) return MultipleValues.Values2(Nil.Instance, nonTerm ? T.Instance : Nil.Instance);
            var lispFn = rt.GetLispMacroFunction(ch);
            if (lispFn == null)
            {
                var csFn = fn;
                // One wrapper per macro function, not one per call: callers compare
                // what GET-MACRO-CHARACTER returns (see ReaderMacroWrappers).
                lispFn = ReaderMacroWrappers.ForDelegate(csFn, () => new LispFunction(fargs => {
                    // Reuse the stream's live CachedReader when present, same as the
                    // GET-DISPATCH-MACRO-CHARACTER wrapper below: a fresh Reader here
                    // both loses look-ahead push-back on return and, worse, can get
                    // installed as the stream's CachedReader by the dispatch adapter
                    // while carrying a ReadSuppress=true baseline (when created inside
                    // a #+/#- discard), permanently suppressing all subsequent reads
                    // on the stream (every later toplevel form reads as NIL).
                    Reader reader;
                    if (fargs[0] is LispStream lsCached0 && lsCached0.CachedReader != null)
                    {
                        reader = lsCached0.CachedReader;
                    }
                    else
                    {
                        var textReader = Runtime.GetReaderTextReader(fargs[0]);
                        reader = new Reader(textReader) { LispStreamRef = fargs[0] };
                        // Propagate *read-suppress* from Lisp dynamic variable into the new Reader.
                        // ReadList/ReadStep1 don't re-sync from the dynamic var, so a new Reader
                        // created here would otherwise start with ReadSuppress=false even inside #+/#-.
                        if (DynamicBindings.Get(Startup.Sym("*READ-SUPPRESS*")) is not Nil)
                            reader.ReadSuppress = true;
                        // Share #n=/#n# label tables with the stream so share references
                        // work across Reader instances (e.g. when SBCL's Lisp reader calls
                        // C# dispatch macros through GET-MACRO-CHARACTER)
                        if (fargs[0] is LispStream ls5)
                            reader.AdoptStreamShareTables(ls5);
                        // Transfer unread char from stream to reader pushback
                        if (fargs[0] is LispStream ls2 && ls2.UnreadCharValue != -1)
                        {
                            reader.UnreadChar(ls2.UnreadCharValue);
                            ls2.UnreadCharValue = -1;
                        }
                    }
                    char macroChar = ((LispChar)fargs[1]).Value;
                    var result = csFn(reader, macroChar);
                    if (result == null)
                    {
                        // C# macro returned no value: signal zero values to Lisp caller
                        MultipleValues.Set();
                        return Nil.Instance;
                    }
                    // One value, said so. Without this the zero-values state a
                    // PREVIOUS no-value macro left behind (a ; comment is the common
                    // one) is still current, and a caller that reads the count to
                    // decide whether a value was produced discards this one whenever
                    // it happens to be NIL -- which is exactly what ( returns for the
                    // empty list. Every () after a comment vanished from the form.
                    MultipleValues.Reset();
                    return result;
                }));
            }
            return MultipleValues.Values2(lispFn, nonTerm ? T.Instance : Nil.Instance);
        }));
        Emitter.CilAssembler.RegisterFunction("SET-MACRO-CHARACTER", new LispFunction(args => {
            if (args.Length < 2) throw new System.Exception("SET-MACRO-CHARACTER: requires char and function");
            if (args[0] is not LispChar macroLc)
                throw new LispErrorException(new LispTypeError("SET-MACRO-CHARACTER: not a character", args[0], Startup.Sym("CHARACTER")));
            char ch = macroLc.Value;
            var lispFn = args[1];
            // NIL is accepted as SBCL does (it is what GET-MACRO-CHARACTER answers for a
            // character that is not a macro character): the character becomes a constituent.
            if (lispFn is Nil)
            {
                var rtNil = args.Length >= 4 ? ReadtableToModify("SET-MACRO-CHARACTER", args[3])
                    : (LispReadtable)DynamicBindings.Get(Startup.Sym("*READTABLE*"));
                rtNil.ClearMacroCharacter(ch);
                return T.Instance;
            }
            if (!IsFunctionDesignatorForReader(lispFn))
                throw new LispErrorException(new LispTypeError("SET-MACRO-CHARACTER: not a function designator", lispFn, Startup.Sym("FUNCTION")));
            bool nonTerm = args.Length >= 3 && Runtime.IsTruthy(args[2]);
            var rt = args.Length >= 4 ? ReadtableToModify("SET-MACRO-CHARACTER", args[3])
                : (LispReadtable)DynamicBindings.Get(Startup.Sym("*READTABLE*"));
            rt.SetMacroCharacter(ch, (reader, c) => {
                LispObject stream = reader.LispStreamRef ?? new LispInputStream(reader.Input);
                var result = Runtime.Funcall(lispFn, new LispObject[] { stream, LispChar.Make(c) });
                reader.AbsorbStreamUnread(stream);
                // CLHS: reader macro returning zero values means "skip" (like a comment).
                // Returning NIL means the read object is NIL. Check MultipleValues.Count
                // to distinguish (values) from returning nil.
                // Unwrap MvReturn: per CLHS, only the primary value of a reader macro matters.
                if (result is MvReturn mv)
                    return mv.Count > 0 ? mv[0] : null;
                return (result is Nil && MultipleValues.Count == 0) ? null : result;
            }, nonTerm, lispFn);
            return T.Instance;
        }).WithArgCount(2, 4));
        Emitter.CilAssembler.RegisterFunction("MAKE-DISPATCH-MACRO-CHARACTER", new LispFunction(args => {
            if (args.Length == 0) throw new LispErrorException(new LispProgramError("MAKE-DISPATCH-MACRO-CHARACTER: too few arguments: 0 (expected at least 1)"));
            if (args.Length > 3) throw new LispErrorException(new LispProgramError($"MAKE-DISPATCH-MACRO-CHARACTER: too many arguments: {args.Length} (expected at most 3)"));
            char ch = ((LispChar)args[0]).Value;
            bool nonTerm = args.Length >= 2 && Runtime.IsTruthy(args[1]);
            var rt = args.Length >= 3 ? ReadtableToModify("MAKE-DISPATCH-MACRO-CHARACTER", args[2])
                : (LispReadtable)DynamicBindings.Get(Startup.Sym("*READTABLE*"));
            rt.MakeDispatchMacroCharacter(ch, nonTerm);
            return T.Instance;
        }));
        Emitter.CilAssembler.RegisterFunction("SET-DISPATCH-MACRO-CHARACTER", new LispFunction(args => {
            if (args.Length < 3) throw new System.Exception("SET-DISPATCH-MACRO-CHARACTER: requires 3+ arguments");
            if (args[0] is not LispChar dispLc)
                throw new LispErrorException(new LispTypeError("SET-DISPATCH-MACRO-CHARACTER: not a character", args[0], Startup.Sym("CHARACTER")));
            if (args[1] is not LispChar subLc)
                throw new LispErrorException(new LispTypeError("SET-DISPATCH-MACRO-CHARACTER: not a character", args[1], Startup.Sym("CHARACTER")));
            char dispChar = dispLc.Value;
            char subChar = subLc.Value;
            // A digit after the dispatch character is the numeric argument, never a sub-character.
            if (Compat.IsAsciiDigit(subChar))
                throw new LispErrorException(new LispError(
                    $"SET-DISPATCH-MACRO-CHARACTER: {subChar} is a digit, which cannot be a dispatch sub-character"));
            var lispFn = args[2];
            // NIL is accepted as SBCL does, as for SET-MACRO-CHARACTER: the sub-character has no
            // function afterwards.
            if (lispFn is Nil)
            {
                var rtNil = args.Length >= 4 ? ReadtableToModify("SET-DISPATCH-MACRO-CHARACTER", args[3])
                    : (LispReadtable)DynamicBindings.Get(Startup.Sym("*READTABLE*"));
                rtNil.ClearDispatchMacroCharacter(dispChar, subChar);
                return T.Instance;
            }
            if (!IsFunctionDesignatorForReader(lispFn))
                throw new LispErrorException(new LispTypeError("SET-DISPATCH-MACRO-CHARACTER: not a function designator", lispFn, Startup.Sym("FUNCTION")));
            var rt = args.Length >= 4 ? ReadtableToModify("SET-DISPATCH-MACRO-CHARACTER", args[3])
                : (LispReadtable)DynamicBindings.Get(Startup.Sym("*READTABLE*"));
            rt.SetDispatchMacroCharacter(dispChar, subChar, (reader, c, n) => {
                LispObject stream = reader.LispStreamRef ?? new LispInputStream(reader.Input);
                // Link this READ's live reader to the stream the handler receives, so that
                // if the handler delegates to a built-in reader (via get-dispatch-macro-
                // character) that reader reuses THIS reader and its look-ahead push-back
                // re-reads on the enclosing read rather than being lost in a throwaway one.
                if (stream is LispStream lsRef) lsRef.CachedReader = reader;
                var exactArg = n == int.MaxValue ? reader.DispatchArgExact : null;
                var result = Runtime.Funcall(lispFn, new LispObject[] {
                    stream, LispChar.Make(c),
                    exactArg ?? (n >= 0 ? (LispObject)Fixnum.Make(n) : Nil.Instance)
                });
                reader.AbsorbStreamUnread(stream);
                // Unwrap MvReturn: per CLHS, only the primary value of a reader macro matters.
                if (result is MvReturn mv)
                    return mv.Count > 0 ? mv[0] : null;
                return (result is Nil && MultipleValues.Count == 0) ? null : result;
            }, lispFn);
            return T.Instance;
        }).WithArgCount(3, 4));
        Emitter.CilAssembler.RegisterFunction("GET-DISPATCH-MACRO-CHARACTER", new LispFunction(args => {
            if (args.Length < 2) throw new System.Exception("GET-DISPATCH-MACRO-CHARACTER: requires 2 arguments");
            char dispChar = RequireChar("GET-DISPATCH-MACRO-CHARACTER", args[0]);
            char subChar = RequireChar("GET-DISPATCH-MACRO-CHARACTER", args[1]);
            var rt = args.Length >= 3 ? ReadtableArg("GET-DISPATCH-MACRO-CHARACTER", args[2])
                : (LispReadtable)DynamicBindings.Get(Startup.Sym("*READTABLE*"));
            if (rt.GetDispatchTable(dispChar) == null)
                throw new LispErrorException(new LispError($"{dispChar} is not a dispatching macro character in the current readtable"));
            // Digit sub-chars return nil per CLHS
            if (Compat.IsAsciiDigit(subChar)) return Nil.Instance;
            var lispFn2 = rt.GetLispDispatchMacroFunction(dispChar, subChar);
            if (lispFn2 != null) return lispFn2;
            // Built-in C# dispatch functions: wrap on-the-fly so named-readtables can copy them
            var csFn2 = rt.GetDispatchMacroCharacter(dispChar, subChar);
            if (csFn2 != null)
            {
                var capturedCsFn = csFn2;
                // One wrapper per sub-character function, for the same reason as
                // GET-MACRO-CHARACTER above (see ReaderMacroWrappers).
                return ReaderMacroWrappers.ForDelegate(capturedCsFn, () => new LispFunction(fargs => {
                    // When invoked during a READ (the common case: a custom dispatch
                    // handler delegating back to the built-in one), reuse the stream's
                    // live CachedReader, the one the enclosing read is running on, so
                    // any look-ahead the built-in handler pushes back (e.g. the
                    // longest-match scan in ReadCharacterLiteral) lands in the SAME
                    // reader and is re-read. A fresh Reader would buffer the pushed-back
                    // chars and discard them on return, over-consuming to end of list.
                    Reader reader2;
                    if (fargs[0] is LispStream lsCached && lsCached.CachedReader != null)
                    {
                        reader2 = lsCached.CachedReader;
                    }
                    else
                    {
                        var textReader2 = Runtime.GetReaderTextReader(fargs[0]);
                        reader2 = new Reader(textReader2) { LispStreamRef = fargs[0] };
                        // Propagate *read-suppress* into the fresh Reader, same as the
                        // GET-MACRO-CHARACTER path above. Without this a custom dispatch
                        // handler delegating to the built-in #\ reader over a wrapped
                        // stream loses suppress and signals on unknown char names, where
                        // a plain stream (running on the live reader) returns nil.
                        if (DynamicBindings.Get(Startup.Sym("*READ-SUPPRESS*")) is not Nil)
                            reader2.ReadSuppress = true;
                        if (fargs[0] is LispStream ls6)
                            reader2.AdoptStreamShareTables(ls6);
                        if (fargs[0] is LispStream ls7 && ls7.UnreadCharValue != -1)
                        {
                            reader2.UnreadChar(ls7.UnreadCharValue);
                            ls7.UnreadCharValue = -1;
                        }
                    }
                    char sc = ((LispChar)fargs[1]).Value;
                    int narg = fargs.Length > 2 && fargs[2] is Fixnum fi2 ? (int)fi2.Value : -1;
                    var res2 = capturedCsFn(reader2, sc, narg);
                    if (res2 == null) { MultipleValues.Set(); return Nil.Instance; }
                    return res2;
                }));
            }
            return Nil.Instance;
        }).WithArgCount(2, 3));
    }


}

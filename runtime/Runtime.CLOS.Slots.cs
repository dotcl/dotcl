using System.Collections.Concurrent;
using System.Runtime.CompilerServices;

namespace DotCL;

public static partial class Runtime
{
    // The built-in class of an array, by the things the array classes tell arrays apart by
    // (CLHS 4.2.2): rank other than 1 or a vector, simple or not, and the element type for
    // strings, bit vectors and simple-vector. An array of any other element type is a VECTOR
    // here (a rank-1 one) and a SIMPLE-ARRAY / ARRAY otherwise. ClassOf and the generic
    // function dispatch both use this, so the two agree.
    internal static readonly string[] VectorClassNames =
    {
        "ARRAY", "SIMPLE-ARRAY", "BIT-VECTOR", "SIMPLE-BIT-VECTOR", "BASE-STRING", "SIMPLE-BASE-STRING",
        "STRING", "SIMPLE-STRING", "VECTOR", "SIMPLE-VECTOR", "VECTOR",
    };


    // The common case, a vector of general (T) elements, is decided here and inlined into the
    // dispatch; the rest takes the longer way.
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    internal static int VectorClassKind(LispVector v)
        => v.Rank == 1 && v.IsGeneralElement ? (v.IsSimple ? 9 : 8) : VectorClassKindOther(v);

    private static int VectorClassKindOther(LispVector v)
    {
        if (v.Rank != 1) return v.IsSimple ? 1 : 0;
        if (v.IsCharVector)
        {
            var et = v.ElementTypeName;
            return et is "BASE-CHAR" or "STANDARD-CHAR" ? (v.IsSimple ? 5 : 4) : (v.IsSimple ? 7 : 6);
        }
        if (v.IsBitVector) return v.IsSimple ? 3 : 2;
        return 10;
    }

    // The standard metaclasses and STRUCTURE-OBJECT, found once per class registry epoch.
    private sealed class MetaclassMemo
    {
        internal readonly int Epoch;
        internal readonly Symbol StructureObject;
        internal readonly LispClass? Standard, BuiltIn, Structure;
        internal readonly LispClass? EffectiveSlotDefinition, DirectSlotDefinition, StandardMethod, StandardGenericFunction;
        internal MetaclassMemo(int epoch)
        {
            Epoch = epoch;
            StructureObject = Startup.Sym("STRUCTURE-OBJECT");
            _classRegistry.TryGetValue(Startup.Sym("STANDARD-CLASS"), out Standard);
            _classRegistry.TryGetValue(Startup.Sym("BUILT-IN-CLASS"), out BuiltIn);
            _classRegistry.TryGetValue(Startup.Sym("STRUCTURE-CLASS"), out Structure);
            _classRegistry.TryGetValue(Startup.Sym("STANDARD-EFFECTIVE-SLOT-DEFINITION"), out EffectiveSlotDefinition);
            _classRegistry.TryGetValue(Startup.Sym("STANDARD-DIRECT-SLOT-DEFINITION"), out DirectSlotDefinition);
            _classRegistry.TryGetValue(Startup.Sym("STANDARD-METHOD"), out StandardMethod);
            _classRegistry.TryGetValue(Startup.Sym("STANDARD-GENERIC-FUNCTION"), out StandardGenericFunction);
        }
    }
    private static MetaclassMemo? _metaclassMemo;

    internal static LispClass? SlotDefinitionDispatchClass(SlotDefinition sd)
    {
        if (sd.MetaClass != null) return sd.MetaClass;
        var m = CurrentMetaclassMemo();
        return sd.IsEffective ? m.EffectiveSlotDefinition : m.DirectSlotDefinition;
    }

    private static MetaclassMemo CurrentMetaclassMemo()
    {
        int epoch = System.Threading.Volatile.Read(ref ClassRegistry.Epoch);
        var m = _metaclassMemo;
        if (m == null || m.Epoch != epoch) _metaclassMemo = m = new MetaclassMemo(epoch);
        return m;
    }

    /// <summary>The class of a slot definition, method or generic function metaobject, or null for any other object.</summary>
    internal static LispClass? MetaobjectDispatchClass(LispObject obj)
    {
        switch (obj)
        {
            case SlotDefinition sd: return SlotDefinitionDispatchClass(sd);
            case GenericFunction gf: return gf.StoredClass ?? CurrentMetaclassMemo().StandardGenericFunction;
            case LispMethod lm: return lm.MetaClass ?? CurrentMetaclassMemo().StandardMethod;
        }
        return null;
    }

    internal static LispObject MetaclassOfClass(LispClass lc)
    {
        // A class named as a superclass before it was defined is a placeholder, and
        // AMOP gives placeholders their own class. Defining the class for real
        // clears the flag on this same object, which is the CHANGE-CLASS the
        // protocol describes: the identity a dependent class already holds does
        // not move.
        if (lc.IsForwardReferenced && lc.Metaclass == null
            && _classRegistry.TryGetValue(Startup.Sym("FORWARD-REFERENCED-CLASS"),
                                          out var fwdMeta))
            return fwdMeta;
        // Custom metaclass takes priority
        if (!lc.IsBuiltIn && !lc.IsStructureClass && lc.Metaclass != null)
            return lc.Metaclass;
        int epoch = System.Threading.Volatile.Read(ref ClassRegistry.Epoch);
        var m = _metaclassMemo;
        if (m == null || m.Epoch != epoch) _metaclassMemo = m = new MetaclassMemo(epoch);
        bool isStructureObject = ReferenceEquals(lc.Name, m.StructureObject);
        LispClass? meta = lc.IsBuiltIn && !isStructureObject ? m.BuiltIn
                        : isStructureObject || lc.IsStructureClass ? m.Structure
                        : m.Standard;
        return meta != null ? meta : Nil.Instance;
    }

    public static LispObject ClassOf(LispObject obj)
    {
        if (obj is LispInstance inst)
            return inst.Class;
        if (obj is LispClass lcEarly)
            return MetaclassOfClass(lcEarly);
        if (MetaobjectDispatchClass(obj) is { } metaobjectClass)
            return metaobjectClass;
        if (obj is LispInstanceCondition lic)
            return lic.Instance.Class;
        // Native (runtime-signaled) condition objects: e.g. the DIVISION-BY-ZERO
        // from (/ 1 0), the TYPE-ERROR from (car 3): carry their class name in
        // ConditionTypeName, which type-of/typep already use. Resolve the same
        // registered class here so class-of agrees, instead of falling through the
        // switch to T. LispInstanceCondition (CLOS-backed user conditions)
        // is handled above, so this only catches the native LispCondition family.
        if (obj is LispCondition cond)
        {
            if (_classRegistry.TryGetValue(Startup.Sym(cond.ConditionTypeName), out var cc))
                return cc;
            if (_classRegistry.TryGetValue(Startup.Sym("CONDITION"), out var cbase))
                return cbase;
            return Nil.Instance;
        }
        // Method combination metaobjects: one built-in class, no metaclass of
        // their own.
        if (obj is MethodCombinationObject)
        {
            if (_classRegistry.TryGetValue(Startup.Sym("METHOD-COMBINATION"), out var mc))
                return mc;
            return Nil.Instance;
        }
        if (obj is LispRestart)
        {
            if (_classRegistry.TryGetValue(Startup.Sym("RESTART"), out var restartClass))
                return restartClass;
            return Nil.Instance;
        }
        if (obj is LispDotNetObject dn)
            return EnsureDotNetTypeClass(dn.Type);
        // Slot-definition metaobject with a customized class (direct-/effective-
        // slot-definition-class). Falls through to the name-based default below
        // when MetaClass is null.
        if (obj is SlotDefinition sdmc && sdmc.MetaClass != null)
            return sdmc.MetaClass;
        // LispClass objects: return their metaclass
        if (obj is GenericFunction gf)
        {
            if (gf.StoredClass != null) return gf.StoredClass;
            if (_classRegistry.TryGetValue(Startup.Sym("STANDARD-GENERIC-FUNCTION"), out var sgfClass)) return sgfClass;
            return Nil.Instance;
        }
        if (obj is EqlSpecializer)
        {
            if (_classRegistry.TryGetValue(Startup.Sym("EQL-SPECIALIZER"), out var eqlCls))
                return eqlCls;
            return Nil.Instance;
        }
        if (obj is LispMethod lmmc && lmmc.MetaClass != null)
            return lmmc.MetaClass;
        if (obj is LispMethod)
        {
            if (_classRegistry.TryGetValue(Startup.Sym("STANDARD-METHOD"), out var methodClass)) return methodClass;
            return Nil.Instance;
        }
        // Struct instances: return the struct's registered class
        if (LispStruct.TryAs(obj, out var ls))
        {
            if (_classRegistry.TryGetValue(ls.TypeName, out var structClass))
                return structClass;
            // Fallback to STRUCTURE-OBJECT if type not registered
            if (_classRegistry.TryGetValue(Startup.Sym("STRUCTURE-OBJECT"), out var soClass))
                return soClass;
            return Nil.Instance;
        }
        // Built-in types return their class if registered
        string typeName;
        if (obj is LispVector vec)
        {
            int vk = VectorClassKind(vec);
            typeName = VectorClassNames[vk];
        }
        else typeName = obj switch
        {
            Fixnum => "FIXNUM",
            Bignum => "BIGNUM",
            Ratio => "RATIO",
            LispComplex => "COMPLEX",
            SingleFloat => "SINGLE-FLOAT",
            DoubleFloat => "DOUBLE-FLOAT",
            LispString => "SIMPLE-STRING", // a LispString is always simple
            LispChar => "CHARACTER",
            Nil => "NULL",
            Symbol or T => "SYMBOL",
            Cons => "CONS",
            GenericFunction => "STANDARD-GENERIC-FUNCTION",
            LispFunction => "FUNCTION",
            LispHashTable => "HASH-TABLE",
            LispLogicalPathname => "LOGICAL-PATHNAME",
            LispPathname => "PATHNAME",
            LispReadtable => "READTABLE",
            Package => "PACKAGE",
            LispRandomState => "RANDOM-STATE",
            SlotDefinition sd when sd.IsEffective => "STANDARD-EFFECTIVE-SLOT-DEFINITION",
            SlotDefinition => "STANDARD-DIRECT-SLOT-DEFINITION",
            LispStream s when s.StreamTypeName != null => s.StreamTypeName,
            LispStream => "STREAM",
            _ => "T"
        };
        if (_classRegistry.TryGetValue(Startup.Sym(typeName), out var cls))
            return cls;
        return Nil.Instance;
    }

    public static LispObject ClassName(LispObject cls)
    {
        if (cls is LispClass lc)
            return lc.NameCleared ? Nil.Instance : CanonicalizeSymbol(lc.Name);
        throw new LispErrorException(new LispTypeError("CLASS-NAME: not a class", cls));
    }

    internal static LispObject? ClassNameDefaultMethod;
    private static Symbol? _classNameSym;
    private static GenericFunction? _classNameGf;
    private static int _classNameEpoch = -1;
    private static bool _classNamePlain;

    /// <summary>(CLASS-NAME x) as the compiler calls it: while the generic function holds only its
    /// built-in method the answer is computed directly, and any method added since is seen through the
    /// method epoch.</summary>
    public static LispObject ClassNameFast(LispObject cls)
    {
        if (_classNameEpoch == GenericFunction.MethodEpoch && _classNamePlain
            && ReferenceEquals(_classNameSym!.Function, _classNameGf))
            return ClassName(cls);
        return ClassNameSlow(cls);
    }

    internal static long ClassNameSlowCount;

    private static LispObject ClassNameSlow(LispObject cls)
    {
        ClassNameSlowCount++;
        int epoch = GenericFunction.MethodEpoch;
        var sym = _classNameSym ??= Startup.Sym("CLASS-NAME");
        if (sym.Function is GenericFunction gf && gf.Methods.Count == 1 && ReferenceEquals(gf.Methods[0], ClassNameDefaultMethod))
        {
            _classNameGf = gf;
            _classNamePlain = true;
            _classNameEpoch = epoch;
        }
        else _classNamePlain = false;
        return ((LispFunction)sym.Function!).Invoke1(cls);
    }

    public static LispObject MakeInstanceRaw(LispObject cls)
    {
        if (cls is not LispClass lc)
            throw new LispErrorException(new LispTypeError("ALLOCATE-INSTANCE: not a class", cls));
        // A built-in class has no instances to make (SBCL signals here too).
        if (lc.IsBuiltIn && !lc.IsStructureClass && !ReferenceEquals(lc.Name, Startup.Sym("STRUCTURE-OBJECT")))
            throw new LispErrorException(new LispError("ALLOCATE-INSTANCE: cannot allocate an instance of the built-in class " + lc.Name.Name));
        // A structure-class instance must be a LispStruct, not a CLOS LispInstance:
        // equalp compares two LispStructs slot-by-slot and returns NIL if either side
        // is a LispInstance, and make-load-form-saving-slots emits allocate-instance as
        // a struct's creation form: so an allocate-instance'd struct that round-trips
        // through a fasl would otherwise never be equalp to a normally-built one (broke
        // Coalton's equalp-on-KIND type checking).
        //
        // Slots are left NIL (the dotcl stand-in for unbound): allocate-instance must
        // NOT run slot initforms (that is initialize-instance's job). Running them broke
        // the common required-slot idiom (id (required 'id) :read-only t), where the
        // initform signals: so allocate-instance, and thus the make-load-form-saving-slots
        // creation form, errored. The INIT form restores real slot values on the round-trip.
        if (lc.IsStructureClass)
        {
            var slots = new LispObject[lc.EffectiveSlots.Length];
            for (int i = 0; i < slots.Length; i++) slots[i] = Nil.Instance;
            return LispStruct.Create(lc.Name, slots);
        }
        // A metaobject class needs its C# representation here too, for the same reason
        // MAKE-INSTANCE has a branch for it: ALLOCATE-INSTANCE dispatches on
        // (class-of cls) = STANDARD-CLASS, so a method specialized on STANDARD-METHOD or
        // STANDARD-GENERIC-FUNCTION never becomes applicable. Without it, allocating a
        // user-defined method class produced an object that ADD-METHOD rejects and whose
        // slots INITIALIZE-INSTANCE leaves untouched. Checked after the structure-class
        // branch so struct allocation keeps its own path.
        if (HasSpecializedAllocator(lc) && AllocateSpecialized(lc) is { } metaobject)
            return metaobject;
        return new LispInstance(lc);
    }

    /// <summary>Allocate an instance through the ALLOCATE-INSTANCE GF so user overrides
    /// for a custom metaclass run (e.g. McCLIM seeds dynamic slots with their dvars).
    /// Falls back to a raw instance if the GF is missing or returns a non-instance.</summary>
    private static LispInstance AllocateViaGF(LispClass cls, LispObject[] initargs)
    {
        if (Startup.Sym("ALLOCATE-INSTANCE").Function is LispFunction aiFn)
        {
            var aArgs = new LispObject[1 + initargs.Length];
            aArgs[0] = cls;
            Array.Copy(initargs, 0, aArgs, 1, initargs.Length);
            if (MultipleValues.Primary(aiFn.Invoke(aArgs)) is LispInstance li)
                return li;
        }
        return new LispInstance(cls);
    }

    // Native (runtime-signaled) conditions: e.g. the DIVISION-BY-ZERO from (/ 1 0),
    // the TYPE-ERROR from (car 3), the SIMPLE-ERROR from (error "x"); are LispCondition
    // objects, not CLOS LispInstances. They still answer (typep c 'standard-object) => T
    // and class-of correctly , so MOP slot access must work too. The standard
    // condition slots are stored in C# fields rather than a Slots array; map them here so
    // slot-value/slot-boundp/slot-makunbound/slot-exists-p agree with the class's slots.
    // Returns true when NAME is a standard-condition slot applicable to COND; sets val to
    // the bound value, or null when the slot is currently unbound.
    internal static bool TryReadNativeConditionSlot(LispCondition cond, string name, out LispObject? val)
    {
        val = null;
        switch (name)
        {
            case "FORMAT-CONTROL":
                val = cond.FormatControl is Nil ? null : cond.FormatControl; return true;
            case "FORMAT-ARGUMENTS":
                val = cond.FormatArguments; return true;
            case "OPERATION":
                val = cond.OperationRef; return true;
            case "OPERANDS":
                val = cond.OperandsRef; return true;
            case "PACKAGE":
                val = cond.PackageRef; return true;
            case "PATHNAME":
                val = cond.FileErrorPathnameRef; return true;
            case "STREAM":
                val = cond.StreamErrorStreamRef; return true;
            case "DATUM":
                if (cond is LispTypeError te) { val = te.Datum; return true; }
                return false;
            case "EXPECTED-TYPE":
                if (cond is LispTypeError te2) { val = te2.ExpectedType; return true; }
                return false;
            case "NAME":
                if (cond is LispCellError ce) { val = ce.Name; return true; }
                return false;
        }
        return false;
    }

    // Write side of TryReadNativeConditionSlot: store val (null = make unbound) into the
    // native field backing standard-condition slot NAME. Returns true when handled.
    internal static bool TryWriteNativeConditionSlot(LispCondition cond, string name, LispObject? val)
    {
        switch (name)
        {
            case "FORMAT-CONTROL":   cond.FormatControl = val ?? Nil.Instance; return true;
            case "FORMAT-ARGUMENTS": cond.FormatArguments = val ?? Nil.Instance; return true;
            case "OPERATION":        cond.OperationRef = val; return true;
            case "OPERANDS":         cond.OperandsRef = val; return true;
            case "PACKAGE":          cond.PackageRef = val; return true;
            case "PATHNAME":         cond.FileErrorPathnameRef = val; return true;
            case "STREAM":           cond.StreamErrorStreamRef = val; return true;
            case "DATUM":
                if (cond is LispTypeError te) { te.Datum = val ?? Nil.Instance; return true; }
                return false;
            case "EXPECTED-TYPE":
                if (cond is LispTypeError te2) { te2.ExpectedType = val ?? Nil.Instance; return true; }
                return false;
            case "NAME":
                if (cond is LispCellError ce) { ce.Name = val ?? Nil.Instance; return true; }
                return false;
        }
        return false;
    }

    /// <summary>Set while dotcl's default SLOT-VALUE-USING-CLASS reads a class metaobject's
    /// metaclass slot directly, so that the read does not re-enter the generic function.</summary>
    [ThreadStatic] internal static bool InClassMetaSlotProtocol;

    /// <summary>The class whose slots HOLDER keeps by name in ExtraSlots: the metaclass of a
    /// class metaobject, the slot-definition class of a slot definition, the funcallable class of
    /// a generic function, the method class of a method; null for anything else.</summary>
    internal static LispClass? ExtraSlotMeta(LispObject holder) => holder switch
    {
        SlotDefinition sd => sd.MetaClass,
        LispClass k => k.Metaclass,
        GenericFunction g => g.StoredClass,
        LispMethod m => m.MetaClass,
        _ => null,
    };

    /// <summary>A class metaobject whose metaclass declares slot NAME with :ALLOCATION :CLASS shares
    /// that slot between all its instances (the class objects) and those of the subclasses of the
    /// metaclass: the value lives in the ClassSlotValues of the metaclass that declares it, not in the
    /// ExtraSlots of the one class object. Returns that metaclass, or null for an instance slot.</summary>
    internal static LispClass? MetaSharedSlotOwner(LispClass klass, string name)
    {
        var m = klass.Metaclass;
        if (m == null || !m.SlotIndex.TryGetValue(name, out int idx) || idx >= m.EffectiveSlots.Length
            || !m.EffectiveSlots[idx].IsClassAllocation)
            return null;
        return FindClassSlotOwner(m, name);
    }

    /// <summary>The value of the metaclass-added slot NAME of the class metaobject KLASS, null when unbound.</summary>
    internal static LispObject? GetMetaSlot(LispClass klass, string name)
    {
        LispObject? v = null;
        if (MetaSharedSlotOwner(klass, name) is { } o) o.ClassSlotValues.TryGetValue(name, out v);
        else klass.ExtraSlots?.TryGetValue(name, out v);
        return v;
    }

    internal static void SetMetaSlot(LispClass klass, string name, LispObject value)
    {
        if (MetaSharedSlotOwner(klass, name) is { } o) o.ClassSlotValues[name] = value;
        else klass.EnsureExtraSlots()[name] = value;
    }

    internal static void RemoveMetaSlot(LispClass klass, string name)
    {
        if (MetaSharedSlotOwner(klass, name) is { } o) o.ClassSlotValues.TryRemove(name, out _);
        else klass.ExtraSlots?.TryRemove(name, out _);
    }

    private static System.Collections.Concurrent.ConcurrentDictionary<string, LispObject?>? ExtraSlotsOf(LispObject holder) => holder switch
    {
        SlotDefinition sd => sd.ExtraSlots,
        LispClass k => k.ExtraSlots,
        GenericFunction g => g.ExtraSlots,
        LispMethod m => m.ExtraSlots,
        _ => null,
    };

    private static System.Collections.Concurrent.ConcurrentDictionary<string, LispObject?> EnsureExtraSlotsOf(LispObject holder) => holder switch
    {
        SlotDefinition sd => sd.EnsureExtraSlots(),
        LispClass k => k.EnsureExtraSlots(),
        GenericFunction g => g.EnsureExtraSlots(),
        LispMethod m => m.EnsureExtraSlots(),
        _ => throw new InvalidOperationException("no extra slots"),
    };

    /// <summary>AMOP 5.4 for a metaobject that keeps the slots its class adds in ExtraSlots: when
    /// the program has a *-USING-CLASS method that applies, the slot ES of META the access names.</summary>
    internal static bool ViaSlotProtocol(LispObject holder, LispObject slotName, string name,
        out LispClass meta, out SlotDefinition es)
    {
        meta = null!; es = null!;
        if (InClassMetaSlotProtocol || ExtraSlotMeta(holder) is not { } m || !UsesSlotProtocol(m)
            || !m.TryGetSlotIndex(slotName, name, out int idx))
            return false;
        meta = m; es = m.EffectiveSlots[idx];
        return true;
    }

    /// <summary>Store VALUE into the slot ES that META added to the metaobject HOLDER, through
    /// (SETF SLOT-VALUE-USING-CLASS) when the program has a method for it (AMOP 5.4: it is how
    /// shared-initialize stores initargs and initforms).</summary>
    internal static void StoreExtraMetaSlot(LispObject holder, LispClass meta, SlotDefinition es, LispObject value)
    {
        if (UsesSlotProtocol(meta) && Startup.Sym("SLOT-VALUE-USING-CLASS").SetfFunction is LispFunction setf)
            CallForPrimary(setf, value, meta, holder, es);
        else if (holder is LispClass hk)
            SetMetaSlot(hk, es.Name.Name, value);
        else
            EnsureExtraSlotsOf(holder)[es.Name.Name] = value;
    }

    /// <summary>SLOT-VALUE of a slot named by a symbol the caller computed: the symbol keeps one cache cell of its own,
    /// the cell a call site with a quoted name has, so a loop over the slot names of a class reads through it.</summary>
    public static LispObject SlotValue(LispObject obj, LispObject slotName)
    {
        if (obj is LispInstance && slotName is Symbol s)
            return SlotValueIC(obj, s.SlotCell ??= new ReaderCache(s));
        return SlotValueCore(obj, slotName);
    }

    public static LispObject SetSlotValue(LispObject obj, LispObject slotName, LispObject value)
    {
        if (obj is LispInstance && slotName is Symbol s)
            return SlotValueSetIC(obj, value, s.SlotCell ??= new ReaderCache(s));
        return SetSlotValueCore(obj, slotName, value);
    }

    public static LispObject SlotBoundp(LispObject obj, LispObject slotName)
    {
        if (obj is LispInstance && slotName is Symbol s)
            return SlotBoundpIC(obj, s.SlotCell ??= new ReaderCache(s));
        return SlotBoundpCore(obj, slotName);
    }

    internal static LispObject SlotValueCore(LispObject obj, LispObject slotName)
    {
        if (obj is LispInstanceCondition lic) obj = lic.Instance;
        string name = slotName switch { Symbol sym => sym.Name, _ => slotName.ToString() };
        if (obj is LispInstance fastInst) return SlotValueOfInstance(fastInst, slotName, name);
        if (LispStruct.TryAs(obj, out var st))
        {
            var stCls = FindClassOrNil(st.TypeName) as LispClass;
            if (stCls != null && stCls.SlotIndex.TryGetValue(name, out int stIdx) && stIdx < st.SlotCount)
                return st.GetSlot(stIdx) ?? Nil.Instance;
            throw new LispErrorException(new LispError($"SLOT-VALUE: no slot named {name} in struct {st.TypeName.Name}"));
        }
        // Slot-definition metaobjects with a custom slot-definition class carry their
        // extra Lisp slots in ExtraSlots (e.g. McCLIM's DYNAMIC slot).
        if (ViaSlotProtocol(obj, slotName, name, out var pMeta, out var pSlot)
            && Startup.Sym("SLOT-VALUE-USING-CLASS").Function is LispFunction pSvuc)
            return CallForPrimary(pSvuc, pMeta, obj, pSlot);
        if (obj is SlotDefinition slotd)
        {
            if (slotd.ExtraSlots != null && slotd.ExtraSlots.TryGetValue(name, out var sv) && sv != null)
                return sv;
            if (Startup.Sym("SLOT-UNBOUND").Function is LispFunction su)
                return MultipleValues.Primary(su.Invoke(new LispObject[] {
                    ClassOf(slotd), slotd, slotName is Symbol ? slotName : Startup.Sym(name) }));
            throw new LispErrorException(new LispError(
                $"SLOT-VALUE: slot {name} is unbound in slot-definition"));
        }
        // A class metaobject under a custom metaclass holds the metaclass-added slots
        // in ExtraSlots, mirroring the SlotDefinition case above.
        if (obj is LispClass klass && klass.Metaclass != null)
        {
            if (GetMetaSlot(klass, name) is { } cv)
                return cv;
            if (klass.Metaclass.SlotIndex.ContainsKey(name)
                && Startup.Sym("SLOT-UNBOUND").Function is LispFunction csu)
                return MultipleValues.Primary(csu.Invoke(new LispObject[] {
                    klass.Metaclass, klass, slotName is Symbol ? slotName : Startup.Sym(name) }));
        }
        // A generic function under a user-defined generic function class holds that
        // class's slots the same way. The object is callable, so it cannot also be a
        // LispInstance; without this the class reports slots its instances cannot
        // hold, which is what closer-mop's own generic function class ran into.
        if (obj is GenericFunction gfObj && gfObj.StoredClass != null)
        {
            if (gfObj.ExtraSlots != null && gfObj.ExtraSlots.TryGetValue(name, out var gv))
                return gv ?? Nil.Instance;
            if (gfObj.StoredClass.SlotIndex.ContainsKey(name)
                && Startup.Sym("SLOT-UNBOUND").Function is LispFunction gsu)
                return MultipleValues.Primary(gsu.Invoke(new LispObject[] {
                    gfObj.StoredClass, gfObj, slotName is Symbol ? slotName : Startup.Sym(name) }));
        }
        // A method under a user-defined method class, the same way. Reached when
        // GENERIC-FUNCTION-METHOD-CLASS named a class that adds slots, which is how
        // metaobject code hangs its own information on a method.
        if (obj is LispMethod meth && meth.MetaClass != null)
        {
            if (meth.ExtraSlots != null && meth.ExtraSlots.TryGetValue(name, out var mv))
                return mv ?? Nil.Instance;
            if (meth.MetaClass.SlotIndex.ContainsKey(name)
                && Startup.Sym("SLOT-UNBOUND").Function is LispFunction msu)
                return MultipleValues.Primary(msu.Invoke(new LispObject[] {
                    meth.MetaClass, meth, slotName is Symbol ? slotName : Startup.Sym(name) }));
        }
        if (obj is LispCondition cond)
        {
            var ccls = ClassOf(cond) as LispClass;
            if (ccls != null && ccls.SlotIndex.ContainsKey(name))
            {
                TryReadNativeConditionSlot(cond, name, out var cval);
                if (cval != null) return cval;
                if (Startup.Sym("SLOT-UNBOUND").Function is LispFunction su)
                    return MultipleValues.Primary(su.Invoke(new LispObject[] {
                        ccls, cond, slotName is Symbol ? slotName : Startup.Sym(name) }));
                throw new LispErrorException(new LispError(
                    $"SLOT-UNBOUND: slot {name} is unbound in instance of {ccls.Name.Name}"));
            }
            if (Startup.Sym("SLOT-MISSING").Function is LispFunction csm)
                return CallForPrimary(csm, ccls ?? (LispObject)Nil.Instance, cond,
                    slotName is Symbol ? slotName : Startup.Sym(name), Startup.Sym("SLOT-VALUE"));
            throw new LispErrorException(new LispError(
                $"SLOT-VALUE: no slot named {name} in condition {cond.ConditionTypeName}"));
        }
        if (obj is not LispInstance inst)
            throw new LispErrorException(new LispTypeError("SLOT-VALUE: not a CLOS instance", obj));
        return SlotValueOfInstance(inst, slotName, name);
    }

    /// <summary>The methods dotcl itself defines on SLOT-VALUE-USING-CLASS,
    /// (SETF SLOT-VALUE-USING-CLASS), SLOT-BOUNDP-USING-CLASS and
    /// SLOT-MAKUNBOUND-USING-CLASS: the direct slot access. Any other method on
    /// those generic functions is the program's.</summary>
    internal static readonly HashSet<LispMethod> SlotProtocolDefaults = new HashSet<LispMethod>();

    /// <summary>The four *-USING-CLASS generic functions above.</summary>
    internal static readonly List<GenericFunction> SlotProtocolGFs = new List<GenericFunction>();

    /// <summary>Set once a method other than dotcl's own default is added to
    /// one of <see cref="SlotProtocolGFs"/>; never cleared (after a
    /// REMOVE-METHOD the per-class answer is recomputed instead).</summary>
    private static bool _programSlotProtocolMethods;

    internal static void NoteSlotProtocolMethod(GenericFunction gf, LispMethod method)
    {
        if (!_programSlotProtocolMethods && !SlotProtocolDefaults.Contains(method)
            && SlotProtocolGFs.Contains(gf))
            System.Threading.Volatile.Write(ref _programSlotProtocolMethods, true);
    }

    /// <summary>
    /// True when slot access on an instance of CLS has to go through the
    /// *-USING-CLASS generic functions rather than reading the slot vector: the
    /// program has defined a method on one of those functions that applies to
    /// its instances, under its metaclass, for one of its slot definitions.
    /// On a STANDARD-CLASS class that is ordinary AMOP use -- an :AFTER method
    /// on (SETF SLOT-VALUE-USING-CLASS) specialized on the instance, to observe
    /// slot writes -- and skipping the protocol for it made such a method never
    /// run. A custom metaclass is asked the same question: one that defines no
    /// such method (it adds slots or options to its classes, say) would only
    /// reach dotcl's own defaults, which read and write the slot vector exactly
    /// as the direct path does. The answer is cached on the class against the
    /// method epoch, which every method added or removed anywhere, and every
    /// class finalization, advances, so the common case costs one compare.
    /// </summary>
    // Until the program defines a method on one of these functions, which most
    // never do, the answer is no for every class: a static read, inlined into
    // the slot access, and nothing else.
    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    internal static bool UsesSlotProtocol(LispClass cls)
        => _programSlotProtocolMethods && UsesSlotProtocolSlow(cls);

    private static bool UsesSlotProtocolSlow(LispClass cls)
    {
        int epoch = GenericFunction.MethodEpoch;
        long cached = cls.SlotProtocolCache;
        if ((cached & 2) != 0 && (int)(cached >> 2) == epoch) return (cached & 1) != 0;
        bool r = HasSlotProtocolMethodFor(cls);
        cls.SlotProtocolCache = ((long)epoch << 2) | 2L | (r ? 1L : 0L);
        return r;
    }

    private static bool HasSlotProtocolMethodFor(LispClass cls)
    {
        var svuc = Startup.Sym("SLOT-VALUE-USING-CLASS");
        return AnyApplicableSlotProtocolMethod(svuc.Function as GenericFunction, 1, cls)
            || AnyApplicableSlotProtocolMethod(svuc.SetfFunction as GenericFunction, 2, cls)
            || AnyApplicableSlotProtocolMethod(Startup.Sym("SLOT-BOUNDP-USING-CLASS").Function as GenericFunction, 1, cls)
            || AnyApplicableSlotProtocolMethod(Startup.Sym("SLOT-MAKUNBOUND-USING-CLASS").Function as GenericFunction, 1, cls);
    }

    /// <summary>Does GF hold a method of the program's that applies to a slot
    /// access on an instance of CLS: its class specializer (argument
    /// OBJECT-INDEX - 1) admits CLS's metaclass, its instance specializer admits
    /// CLS, and its slot specializer admits the class of one of CLS's effective
    /// slot definitions? An EQL specializer is counted as admitting: it can name
    /// one of them, and taking the protocol for a class that did not need it
    /// costs only speed.</summary>
    private static bool AnyApplicableSlotProtocolMethod(GenericFunction? gf, int objectIndex, LispClass cls)
    {
        if (gf == null) return false;
        foreach (var m in gf.Methods)
        {
            if (SlotProtocolDefaults.Contains(m)) continue;
            if (m.Specializers.Length <= objectIndex + 1) continue;
            // A method specialized on some other metaclass or slot class (the
            // usual reason to define one) does not apply, and counting it would
            // send every class's slot access through the protocol.
            if (!SpecializerAdmits(m.Specializers[objectIndex - 1], cls.Metaclass ?? StandardClassClass())) continue;
            if (!SlotSpecializerAdmits(m.Specializers[objectIndex + 1], cls)) continue;
            if (SpecializerAdmits(m.Specializers[objectIndex], cls)) return true;
        }
        return false;
    }

    /// <summary>Could SPEC match one of CLS's effective slot definitions? Each is
    /// of its own slot-definition class when the metaclass chose one
    /// (EFFECTIVE-SLOT-DEFINITION-CLASS), STANDARD-EFFECTIVE-SLOT-DEFINITION
    /// otherwise.</summary>
    private static bool SlotSpecializerAdmits(LispObject spec, LispClass cls)
    {
        bool standard = false;
        foreach (var slot in cls.EffectiveSlots)
        {
            if (slot.MetaClass is { } mc) { if (SpecializerAdmits(spec, mc)) return true; }
            else standard = true;
        }
        return standard && SpecializerAdmits(spec, StandardEffectiveSlotClass());
    }

    /// <summary>Could SPEC match an argument whose class is CLS? An EQL
    /// specializer (or a class not known here) is answered yes.</summary>
    private static bool SpecializerAdmits(LispObject spec, LispClass? cls)
    {
        if (spec is not LispClass sc || cls == null) return true;
        return ReferenceEquals(sc, cls) || Array.IndexOf(cls.ClassPrecedenceList, sc) >= 0;
    }

    private static LispClass? _standardClassClass, _standardEffectiveSlotClass;
    private static LispClass? StandardClassClass()
        => _standardClassClass ??= FindClassOrNil(Startup.Sym("STANDARD-CLASS")) as LispClass;
    private static LispClass? StandardEffectiveSlotClass()
        => _standardEffectiveSlotClass ??= FindClassOrNil(Startup.Sym("STANDARD-EFFECTIVE-SLOT-DEFINITION")) as LispClass;

    // The LispInstance part of SLOT-VALUE, split out so the entry can test for a
    // standard instance (a sealed class, one compare) before the other kinds.
    /// <summary>TryGetSlotIndex, but a miss while the class is being redefined (its slot table is
    /// rebuilt in steps) is looked up again once that is done.</summary>
    private static bool TryGetSlotIndexStable(LispClass cls, LispObject slotName, string name, out int idx)
    {
        if (cls.TryGetSlotIndex(slotName, name, out idx)) return true;
        // A miss: only now is it worth asking whether the class was mid-redefinition.
        for (int spin = 0; ; spin++)
        {
            int seq = cls.FinalizeSeq;
            if ((seq & 1) == 0)
            {
                if (cls.TryGetSlotIndex(slotName, name, out idx)) return true;
                if (cls.FinalizeSeqFence == seq) return false;
            }
            else if (System.Threading.Monitor.IsEntered(cls.DefLock)) return false;
            if (spin > 20000) return false;
            System.Threading.Thread.Yield();
        }
    }

    private static LispObject SlotValueOfInstance(LispInstance inst, LispObject slotName, string name)
    {
        // A class redefined meanwhile (see LispClass.FinalizeSeq) can leave the slot index looked up
        // below beyond the slot vector it is applied to: look it up again.
        for (int attempt = 0; ; attempt++)
        {
            try { return SlotValueOfInstanceCore(inst, slotName, name); }
            catch (IndexOutOfRangeException) when (attempt < 16 && !System.Threading.Monitor.IsEntered(inst.Class.DefLock))
            {
                System.Threading.Thread.Yield();
            }
        }
    }

    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    private static LispObject SlotValueOfInstanceCore(LispInstance inst, LispObject slotName, string name)
    {
        int idx;
        if (!inst.Class.TryGetSlotIndex(slotName, name, out idx) && !TryGetSlotIndexStable(inst.Class, slotName, name, out idx))
        {
            if (Startup.Sym("SLOT-MISSING").Function is LispFunction slotMissing)
                return CallForPrimary(slotMissing, inst.Class, inst, slotName is Symbol ? slotName : Startup.Sym(name), Startup.Sym("SLOT-VALUE"));
            throw new LispErrorException(new LispError(
                $"SLOT-VALUE: no slot named {name} in class {inst.Class.Name.Name}"));
        }
        // AMOP 5.4: dispatch through slot-value-using-class for custom metaclasses
        if (UsesSlotProtocol(inst.Class) && Startup.Sym("SLOT-VALUE-USING-CLASS").Function is LispFunction svucFn)
            return CallForPrimary(svucFn, inst.Class, inst, inst.Class.EffectiveSlots[idx]);
        return SlotValueDirect(inst, idx, slotName, name);
    }

    /// <summary>Update an obsolete instance to its class's current layout (CLHS 4.3.6.1),
    /// then call UPDATE-INSTANCE-FOR-REDEFINED-CLASS with the added local slots, the
    /// discarded slots, and a property list of the discarded slots' values. Local slots
    /// in both layouts keep their values; a slot shared before and local now takes the
    /// old shared value; a local slot that is gone or became shared is discarded. Slots
    /// are paired by symbol (A::X is not B::X).</summary>
    public static void UpdateObsoleteInstance(LispInstance inst)
    {
        LispObject added = Nil.Instance, discarded = Nil.Instance, plist = Nil.Instance;
        var newShared = new List<SlotDefinition>();
        lock (inst)
        {
            var cls = inst.Class;
            // The class's current layout and its slot list from one finalization: during a
            // redefinition the slot list changes before the layout does.
            ClassLayout current;
            SlotDefinition[] newSlots;
            for (int spin = 0; ; spin++)
            {
                int seq = cls.FinalizeSeq;
                current = cls.Layout;
                newSlots = cls.EffectiveSlots;
                if (((seq & 1) == 0 && seq == cls.FinalizeSeqFence) || spin > 20000
                    || System.Threading.Monitor.IsEntered(cls.DefLock)) break;
                System.Threading.Thread.Yield();
            }
            var old = inst.Layout;
            if (ReferenceEquals(old, current)) return;   // another thread got here first
            var shape = old.Superseded;
            var oldSlots = shape?.Slots ?? Array.Empty<SlotDefinition>();
            var oldShared = shape?.Shared ?? Array.Empty<(Symbol Name, LispObject? Value)>();
            var values = new LispObject?[newSlots.Length];
            var oldValues = inst.Slots;

            static bool IsLocal(SlotDefinition s) => !s.IsClassAllocation && s.Allocation == null;
            int FindNewLocal(Symbol name)
            {
                for (int j = 0; j < newSlots.Length; j++)
                    if (IsLocal(newSlots[j]) && LispClass.SameSlotName(newSlots[j].Name, name)) return j;
                return -1;
            }

            var discardedList = new List<Symbol>();
            var plistItems = new List<LispObject>();
            // Old local slots: carried over or discarded.
            for (int i = 0; i < oldSlots.Length; i++)
            {
                if (!IsLocal(oldSlots[i])) continue;
                var v = i < oldValues.Length ? oldValues[i] : null;
                int j = FindNewLocal(oldSlots[i].Name);
                if (j >= 0) values[j] = v;
                else
                {
                    discardedList.Add(oldSlots[i].Name);
                    if (v != null) { plistItems.Add(oldSlots[i].Name); plistItems.Add(v); }
                }
            }
            // Old shared slots that are local now take the shared value.
            foreach (var (name, v) in oldShared)
            {
                int j = FindNewLocal(name);
                if (j >= 0) values[j] = v;
            }
            // Added: new local slots that were neither local nor shared before.
            var addedList = new List<Symbol>();
            foreach (var ns in newSlots)
            {
                if (!IsLocal(ns)) continue;
                bool before = false;
                foreach (var os in oldSlots)
                    if (LispClass.SameSlotName(os.Name, ns.Name)
                        && (IsLocal(os) || os.IsClassAllocation)) { before = true; break; }
                if (!before) addedList.Add(ns.Name);
            }
            foreach (var ns in newSlots)
            {
                if (!ns.IsClassAllocation || ns.InitformThunk == null) continue;
                bool wasShared = false;
                foreach (var os in oldSlots)
                    if (os.IsClassAllocation && LispClass.SameSlotName(os.Name, ns.Name)) { wasShared = true; break; }
                if (!wasShared) newShared.Add(ns);
            }
            // Release stores, in this order: a reader that sees the new vector then also sees the layout parked (or the
            // new one), and so never applies an index of the old layout to the new vector.
            System.Threading.Volatile.Write(ref inst.Layout, ClassLayout.Updating);
            System.Threading.Volatile.Write(ref inst._slots, values);
            System.Threading.Volatile.Write(ref inst.Layout, current);

            for (int k = addedList.Count - 1; k >= 0; k--) added = new Cons(addedList[k], added);
            for (int k = discardedList.Count - 1; k >= 0; k--) discarded = new Cons(discardedList[k], discarded);
            for (int k = plistItems.Count - 1; k >= 0; k--) plist = new Cons(plistItems[k], plist);
        }
        // A shared slot the class gained has had no MAKE-INSTANCE yet to run its
        // initform (dotcl fills shared slots lazily there); do it now, so the
        // updated instance does not read it as unbound.
        var cl = inst.Class;
        foreach (var s in newShared)
        {
            var owner = FindClassSlotOwner(cl, s.Name.Name);
            if (!owner.ClassSlotValues.TryGetValue(s.Name.Name, out var cv) || cv == null)
                owner.ClassSlotValues[s.Name.Name] = s.InitformThunk!.Invoke();
        }
        if (Startup.Sym("UPDATE-INSTANCE-FOR-REDEFINED-CLASS").Function is LispFunction uirFn)
            uirFn.Invoke(new LispObject[] { inst, added, discarded, plist });
    }

    /// <summary>An unbound reading made through an index looked up before a class redefinition can
    /// be the new layout's other slot. Looks the slot up and reads it again once the class is not
    /// being redefined; true when that gave a bound value.</summary>
    private static bool ReReadStable(LispInstance inst, LispObject slotName, string name, out LispObject? val)
    {
        var cls = inst.Class;
        val = null;
        for (int spin = 0; spin < 20000; spin++)
        {
            int seq = cls.FinalizeSeq;
            if ((seq & 1) != 0)
            {
                if (System.Threading.Monitor.IsEntered(cls.DefLock)) return false;
                System.Threading.Thread.Yield();
                continue;
            }
            if (!ReferenceEquals(inst.Layout, cls.Layout)) UpdateObsoleteInstance(inst);
            if (!cls.TryGetSlotIndex(slotName, name, out int i2)) return false;
            var eff = cls.EffectiveSlots;
            if ((uint)i2 >= (uint)eff.Length || eff[i2].IsClassAllocation) return false;
            var s = inst.Slots;
            var v = (uint)i2 < (uint)s.Length ? s[i2] : null;
            if (cls.FinalizeSeqFence != seq || !ReferenceEquals(inst.Layout, cls.Layout)) continue;
            val = v;
            return v != null;
        }
        return false;
    }

    /// <summary>Bring INST up to date and settle which slot IDX is, for a class that may be redefined while this runs.
    /// IDX came from a lookup made before (under whatever layout the class had then), so it is only used when the slot at
    /// that position of the class's current slot list is this one; else the slot is looked up again. Returns 1 for an
    /// instance-allocated slot (IDX is its position in the vector SLOTS, read after the layout), 2 for a class-allocated
    /// one, 0 to try again (the class is being redefined). SEQ and LAYOUT are what StableSlotEnd compares after the
    /// access.</summary>
    private static int StableSlotBegin(LispInstance inst, ref int idx, LispObject? slotName, string name, int spin,
                                       out int seq, out ClassLayout layout, out LispObject?[] slots)
    {
        var cls = inst.Class;
        seq = cls.FinalizeSeq;
        layout = null!;
        slots = null!;
        if ((seq & 1) != 0 && spin < 20000 && !System.Threading.Monitor.IsEntered(cls.DefLock))
        {
            System.Threading.Thread.Yield();
            return 0;
        }
        if (!ReferenceEquals(System.Threading.Volatile.Read(ref inst.Layout), cls.Layout)) UpdateObsoleteInstance(inst);
        layout = System.Threading.Volatile.Read(ref inst.Layout);
        var eff = cls.EffectiveSlots;
        int i = idx;
        if ((uint)i >= (uint)eff.Length || !(slotName is Symbol sn ? ReferenceEquals(eff[i].Name, sn) : eff[i].Name.Name == name))
        {
            bool found = slotName != null ? cls.TryGetSlotIndex(slotName, name, out i) : cls.SlotIndex.TryGetValue(name, out i);
            if (!found || (uint)i >= (uint)eff.Length)
            {
                if (spin < 20000 && cls.FinalizeSeqFence != seq) return 0;
                i = idx;   // not found: the access below fails the way it always did
            }
            idx = i;
        }
        if ((uint)idx < (uint)eff.Length && eff[idx].IsClassAllocation) return 2;
        slots = System.Threading.Volatile.Read(ref inst._slots);
        return 1;
    }

    /// <summary>Whether the access StableSlotBegin prepared saw one layout throughout: the class was not redefined, and
    /// the instance was neither being nor was brought up to date, between the two looks.</summary>
    private static bool StableSlotEnd(LispInstance inst, int seq, ClassLayout layout, LispObject?[] slots, int spin, bool afterStore = false)
    {
        if (spin >= 20000) return true;
        var cls = inst.Class;
        // The access's loads are done before the re-check below (a load fence; nothing on x64). After a store the
        // re-check must also see the store done first, which x64 does not order by itself: a full fence.
        if (afterStore) System.Threading.Thread.MemoryBarrier(); else MemOrder.LoadFence();
        return cls.FinalizeSeq == seq
               && ReferenceEquals(System.Threading.Volatile.Read(ref inst.Layout), layout)
               && ReferenceEquals(layout, cls.Layout)
               && ReferenceEquals(System.Threading.Volatile.Read(ref inst._slots), slots);
    }

    internal static LispObject SlotValueDirect(LispInstance inst, int idx, LispObject slotName, string name)
    {
        var cls = inst.Class;
        LispObject? val;
        for (int spin = 0; ; spin++)
        {
            int kind = StableSlotBegin(inst, ref idx, slotName, name, spin, out int seq, out var layout, out var slots);
            if (kind == 0) continue;
            if (kind == 2)
            {
                // Class-allocated slot: stored on the class that defines it
                var ownerClass = FindClassSlotOwner(cls, name);
                ownerClass.ClassSlotValues.TryGetValue(name, out val);
                break;
            }
            val = (uint)idx < (uint)slots.Length ? slots[idx] : null;
            if (StableSlotEnd(inst, seq, layout, slots, spin)) break;
        }
        if (val == null && ReReadStable(inst, slotName, name, out var again))
            val = again;
        if (val == null)
        {
            // The class may have been redefined, without this slot, between the caller's look for the slot and this read:
            // the slot is then missing, not unbound.
            if (!inst.Class.TryGetSlotIndex(slotName, name, out _) && !TryGetSlotIndexStable(inst.Class, slotName, name, out _)
                && Startup.Sym("SLOT-MISSING").Function is LispFunction slotMissingNow)
                return CallForPrimary(slotMissingNow, inst.Class, inst, slotName is Symbol ? slotName : Startup.Sym(name), Startup.Sym("SLOT-VALUE"));
            if (Startup.Sym("SLOT-UNBOUND").Function is LispFunction slotUnbound)
                return MultipleValues.Primary(slotUnbound.Invoke(new LispObject[] { inst.Class, inst, slotName is Symbol ? slotName : Startup.Sym(name) }));
            throw new LispErrorException(new LispError(
                $"SLOT-UNBOUND: slot {name} is unbound in instance of {inst.Class.Name.Name}"));
        }
        return val;
    }

    /// <summary>Find the most specific class in CPL that defines a class-allocated slot with the given name.</summary>
    public static LispClass FindClassSlotOwnerPublic(LispClass cls, string slotName) => FindClassSlotOwner(cls, slotName);
    private static LispClass FindClassSlotOwner(LispClass cls, string slotName)
    {
        foreach (var c in cls.ClassPrecedenceList)
        {
            foreach (var ds in c.DirectSlots)
            {
                if (ds.Name.Name == slotName && ds.IsClassAllocation)
                    return c;
            }
        }
        return cls; // fallback
    }

    internal static LispObject SetSlotValueCore(LispObject obj, LispObject slotName, LispObject value)
    {
        if (obj is LispInstanceCondition lic) obj = lic.Instance;
        string name = slotName switch { Symbol sym => sym.Name, _ => slotName.ToString() };
        if (obj is LispInstance fastInst) return SetSlotValueOfInstance(fastInst, slotName, name, value);
        if (LispStruct.TryAs(obj, out var st))
        {
            var stCls = FindClassOrNil(st.TypeName) as LispClass;
            if (stCls != null && stCls.SlotIndex.TryGetValue(name, out int stIdx) && stIdx < st.SlotCount)
            {
                st.SetSlot(stIdx, value);
                return value;
            }
            throw new LispErrorException(new LispError($"SET-SLOT-VALUE: no slot named {name} in struct {st.TypeName.Name}"));
        }
        if (ViaSlotProtocol(obj, slotName, name, out var pMeta, out var pSlot)
            && Startup.Sym("SLOT-VALUE-USING-CLASS").SetfFunction is LispFunction pSetf)
        {
            CallForPrimary(pSetf, value, pMeta, obj, pSlot);
            return value;
        }
        if (obj is SlotDefinition slotd)
        {
            (slotd.EnsureExtraSlots())[name] = value;
            return value;
        }
        // Metaclass-added slot on a class metaobject.
        if (obj is LispClass klass && klass.Metaclass != null && klass.Metaclass.SlotIndex.ContainsKey(name))
        {
            SetMetaSlot(klass, name, value);
            return value;
        }
        // The same for a generic function under a user-defined generic function class.
        if (obj is GenericFunction gfObj && gfObj.StoredClass != null
            && gfObj.StoredClass.SlotIndex.ContainsKey(name))
        {
            (gfObj.EnsureExtraSlots())[name] = value;
            return value;
        }
        // And for a method under a user-defined method class.
        if (obj is LispMethod meth && meth.MetaClass != null
            && meth.MetaClass.SlotIndex.ContainsKey(name))
        {
            (meth.EnsureExtraSlots())[name] = value;
            return value;
        }
        if (obj is LispCondition cond)
        {
            var ccls = ClassOf(cond) as LispClass;
            if (ccls != null && ccls.SlotIndex.ContainsKey(name) && TryWriteNativeConditionSlot(cond, name, value))
                return value;
            if (Startup.Sym("SLOT-MISSING").Function is LispFunction csm)
            {
                CallForPrimary(csm, ccls ?? (LispObject)Nil.Instance, cond,
                    slotName is Symbol ? slotName : Startup.Sym(name), Startup.Sym("SETF"), value);
                return value;
            }
            throw new LispErrorException(new LispError(
                $"SET-SLOT-VALUE: no slot named {name} in condition {cond.ConditionTypeName}"));
        }
        if (obj is not LispInstance inst)
            throw new LispErrorException(new LispTypeError("SET-SLOT-VALUE: not a CLOS instance", obj));
        return SetSlotValueOfInstance(inst, slotName, name, value);
    }

    // The LispInstance part of SET-SLOT-VALUE, split out so the entry can test for a
    // standard instance (a sealed class, one compare) before the other kinds.
    private static LispObject SetSlotValueOfInstance(LispInstance inst, LispObject slotName, string name, LispObject value)
    {
        // A class redefined meanwhile (see LispClass.FinalizeSeq) can leave the slot index looked up
        // below beyond the slot vector it is applied to: look it up again.
        for (int attempt = 0; ; attempt++)
        {
            try { return SetSlotValueOfInstanceCore(inst, slotName, name, value); }
            catch (IndexOutOfRangeException) when (attempt < 16 && !System.Threading.Monitor.IsEntered(inst.Class.DefLock))
            {
                System.Threading.Thread.Yield();
            }
        }
    }

    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    private static LispObject SetSlotValueOfInstanceCore(LispInstance inst, LispObject slotName, string name, LispObject value)
    {
        int idx;
        if (!inst.Class.TryGetSlotIndex(slotName, name, out idx) && !TryGetSlotIndexStable(inst.Class, slotName, name, out idx))
        {
            if (Startup.Sym("SLOT-MISSING").Function is LispFunction slotMissing)
            {
                CallForPrimary(slotMissing, inst.Class, inst, slotName is Symbol ? slotName : Startup.Sym(name), Startup.Sym("SETF"), value);
                return value;
            }
            throw new LispErrorException(new LispError(
                $"SET-SLOT-VALUE: no slot named {name} in class {inst.Class.Name.Name}"));
        }
        // AMOP 5.4: dispatch through (setf slot-value-using-class) for custom metaclasses
        if (UsesSlotProtocol(inst.Class) && Startup.Sym("SLOT-VALUE-USING-CLASS").SetfFunction is LispFunction setfSvucFn)
            return CallForPrimary(setfSvucFn, value, inst.Class, inst, inst.Class.EffectiveSlots[idx]);
        return SetSlotValueDirect(inst, idx, name, value);
    }

    /// <summary>Store VALUE into the instance-allocated slot SLOT of INST, whose index IDX was taken from the class's slot
    /// list some time ago: the slot is looked up again against the class as it is now, and the store is made only through a
    /// snapshot (class count, layout, slot vector) that is whole before and after it, so that a redefinition that moved the
    /// indices meanwhile never sends the value to another slot. False when the slot is gone from the class.</summary>
    internal static bool TryStoreSlotStable(LispInstance inst, SlotDefinition slot, int idx, LispObject value)
    {
        for (int spin = 0; ; spin++)
        {
            int kind = StableSlotBegin(inst, ref idx, slot.Name, slot.Name.Name, spin, out int seq, out var layout, out var slots);
            if (kind == 0) continue;
            if (kind == 2) return true;   // class-allocated: not kept in the vector
            var eff = inst.Class.EffectiveSlots;
            bool present = (uint)idx < (uint)eff.Length && ReferenceEquals(eff[idx].Name, slot.Name);
            if (!StableSlotEnd(inst, seq, layout, slots, spin)) continue;
            if (!present || (uint)idx >= (uint)slots.Length) return false;
            slots[idx] = value;
            if (StableSlotEnd(inst, seq, layout, slots, spin, afterStore: true)) return true;
        }
    }

    /// <summary>1 when the instance-allocated slot SLOT of INST is bound, 0 when it is unbound, -1 when the class no longer
    /// has it (see TryStoreSlotStable).</summary>
    internal static int SlotBoundStable(LispInstance inst, SlotDefinition slot, int idx)
    {
        for (int spin = 0; ; spin++)
        {
            int kind = StableSlotBegin(inst, ref idx, slot.Name, slot.Name.Name, spin, out int seq, out var layout, out var slots);
            if (kind == 0) continue;
            if (kind == 2) return 1;
            var eff = inst.Class.EffectiveSlots;
            bool present = (uint)idx < (uint)eff.Length && ReferenceEquals(eff[idx].Name, slot.Name);
            bool bound = (uint)idx < (uint)slots.Length && slots[idx] != null;
            if (!StableSlotEnd(inst, seq, layout, slots, spin)) continue;
            return !present ? -1 : bound ? 1 : 0;
        }
    }

    internal static LispObject SetSlotValueDirect(LispInstance inst, int idx, string name, LispObject value)
    {
        var cls = inst.Class;
        for (int spin = 0; ; spin++)
        {
            int kind = StableSlotBegin(inst, ref idx, null, name, spin, out int seq, out var layout, out var slots);
            if (kind == 0) continue;
            if (kind == 2)
            {
                var ownerClass = FindClassSlotOwner(cls, name);
                ownerClass.ClassSlotValues[name] = value;
                return value;
            }
            // The index was settled against the class's slot list at this moment of its redefinition: a redefinition under
            // way replaces that list before the layout, so a store through it into a vector of the old layout would
            // land in another slot and stay there. Only a snapshot that is still whole is stored through.
            if (!StableSlotEnd(inst, seq, layout, slots, spin)) continue;
            slots[idx] = value;   // out of range: the exception it always was
            // The store went into the vector read above: if the instance was brought up to date (or the class
            // redefined) meanwhile, it may have missed the new vector, so it is made again through the new layout.
            if (StableSlotEnd(inst, seq, layout, slots, spin, afterStore: true)) return value;
        }
    }

    /// <summary>Read slot IDX of INST on the strength of its layout being LAYOUT. An instance
    /// being brought up to date has Slots and Layout rewritten in two steps (see
    /// UpdateObsoleteInstance, which parks Layout on a token no cache holds in between), so the
    /// layout is checked again after the read; false when the read may be torn.</summary>
    /// <summary>The inline-cache entry for slot SLOT of INST's class under INST's (current) layout, or
    /// null when it is not an instance-allocated slot or the class was being redefined meanwhile:
    /// the index and the layout must come from one finalization, or the entry would send every
    /// later access of that layout to the wrong slot. EPOCH was read before the lookup.</summary>
    private static ReaderCache.Entry? MakeSlotEntry(LispInstance inst, Symbol slot, int epoch)
    {
        var cls = inst.Class;
        int seq = cls.FinalizeSeq;
        if ((seq & 1) != 0) return null;
        inst.EnsureCurrent();
        var layout = inst.Layout;
        if (!cls.TryGetSlotIndex(slot, out int idx)) return null;
        var eff = cls.EffectiveSlots;
        if ((uint)idx >= (uint)eff.Length || eff[idx].IsClassAllocation) return null;
        if (cls.FinalizeSeqFence != seq || !ReferenceEquals(layout, cls.Layout)) return null;
        return layout.SlotEntry(idx, epoch);
    }

    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    private static bool TryReadSlot(LispInstance inst, ClassLayout layout, int idx, out LispObject? v)
    {
        var s = System.Threading.Volatile.Read(ref inst._slots);
        if ((uint)idx < (uint)s.Length)
        {
            v = s[idx];
            return ReferenceEquals(System.Threading.Volatile.Read(ref inst.Layout), layout);
        }
        v = null;
        return false;
    }

    /// <summary>Item3b: compile-time-inlined fast path for a call to a simple
    /// slot-reader accessor GF, backed by a per-call-site monomorphic inline cache
    /// (<paramref name="cell"/>, baked once by the assembler). On a hit, same class as
    /// last time and the method-system epoch unchanged, the slot is read straight from
    /// the instance vector, with no GF resolution, no dispatch, and no name->index lookup.
    /// A miss re-resolves the accessor and refills the cell; anything that isn't a plain
    /// instance-allocated simple reader (redefined/extended accessor, a class whose slot
    /// access takes the *-USING-CLASS protocol,
    /// class-allocated or unbound slot) falls through to a normal 1-arg invocation, so
    /// semantics are identical to calling the GF directly.</summary>
    public static LispObject ReaderIC(LispObject obj, ReaderCache cell)
    {
        if (obj is LispInstance hit)
        {
            var he = cell.E;
            if (he != null && he.Epoch == GenericFunction.MethodEpoch && ReferenceEquals(System.Threading.Volatile.Read(ref hit.Layout), he.Layout)
                && TryReadSlot(hit, he.Layout, he.Idx, out var hv) && hv != null)
                return hv;
        }
        return ReaderICSlow(obj, cell);
    }

    private static LispObject ReaderICSlow(LispObject obj, ReaderCache cell)
    {
        for (int attempt = 0; ; attempt++)
        {
        try
        {
        if (obj is LispInstance inst)
        {
            var e = cell.E;
            if (e != null && e.Epoch == GenericFunction.MethodEpoch
                && ReferenceEquals(System.Threading.Volatile.Read(ref inst.Layout), e.Layout))
            {
                if (TryReadSlot(inst, e.Layout, e.Idx, out var v) && v != null) return v;   // bound slot (bound NIL is non-null); hot path
                // unbound slot: fall to full path for the SLOT-UNBOUND protocol
            }
            else if (cell.FindOlder(System.Threading.Volatile.Read(ref inst.Layout), GenericFunction.MethodEpoch) is { } oe)
            {
                if (TryReadSlot(inst, oe.Layout, oe.Idx, out var ov) && ov != null) return ov;
            }
            else if (Emitter.CilAssembler.GetFunctionBySymbol(cell.Sym) is GenericFunction gf
                     && gf.SimpleReaderSlot is { } s && !UsesSlotProtocol(inst.Class)
                     && inst.Class.TryGetSlotIndex(s, out int idx))
            {
                // Only instance-allocated slots are cacheable as a direct Slots[idx] read;
                // :class-allocation lives on the owner class, so serve it without caching.
                // The entry keys on the layout token, so the instance must be current
                // first: an obsolete one would otherwise hand out the stale token.
                if (MakeSlotEntry(inst, s, GenericFunction.MethodEpoch) is { } ne) cell.Push(ne);
                return SlotValueOfInstance(inst, s, s.Name);
            }
            else if (Emitter.CilAssembler.GetFunctionBySymbol(cell.Sym) is GenericFunction gfx
                     && gfx.SimpleReaderSlot == null && !UsesSlotProtocol(inst.Class)
                     && LooseEntry(gfx, obj, null, null, null, 1) is { ReaderSlotIndex: >= 0, ReaderSlotName: { } rsn, EffectiveMethodFunction: null, FallbackOnly: false }
                     && MakeSlotEntry(inst, rsn, GenericFunction.MethodEpoch) is { } xe)
            {
                // The generic function holds a method of the program's (on another class, say) next to the accessor,
                // so it is no pure reader, but for THIS class the cached dispatch entry is one accessor method alone:
                // the slot is read as the dispatch would read it. Any method added or removed bumps the epoch the
                // entry is keyed on.
                cell.Push(xe);
                return SlotValueOfInstance(inst, rsn, rsn.Name);
            }
        }
        // INVOKE1, not INVOKE with a one-element array: this is the path every call
        // of an accessor takes once its generic function holds anything but reader
        // methods -- one hand-written DEFMETHOD on the same name is enough, and that
        // is ordinary CLOS, not a corner. The array was 32 bytes on each of those
        // calls; the one-argument entry dispatches without one.
        return Emitter.CilAssembler.GetFunctionBySymbol(cell.Sym).Invoke1(obj);
        }
        catch (IndexOutOfRangeException) when (attempt < 16 && obj is LispInstance ri && !System.Threading.Monitor.IsEntered(ri.Class.DefLock)) { System.Threading.Thread.Yield(); }
        }
    }

    /// <summary>(setf (slot-value obj 'name) newval) with the per-call-site cache of SLOT-VALUE-IC, keyed and
    /// invalidated the same way: on a hit (same layout, same method epoch, an instance-allocated slot) the value is
    /// stored straight into the slot vector; anything else, and the first call, is SET-SLOT-VALUE as before, which
    /// also fills the cell when the slot is a plain instance-allocated one.</summary>
    public static LispObject SlotValueSetIC(LispObject obj, LispObject newval, ReaderCache cell)
    {
        if (obj is LispInstance hit)
        {
            var he = cell.E;
            if (he != null && he.Epoch == GenericFunction.MethodEpoch
                && ReferenceEquals(System.Threading.Volatile.Read(ref hit.Layout), he.Layout))
            {
                var sv = System.Threading.Volatile.Read(ref hit._slots);
                // An instance being brought up to date parks its layout on a token before its slot vector is
                // replaced, so a vector read after that shows in this second look at the layout: the index is
                // only applied to a vector whose layout was still the cached one after the vector was read.
                if ((uint)he.Idx < (uint)sv.Length
                    && ReferenceEquals(System.Threading.Volatile.Read(ref hit.Layout), he.Layout))
                {
                    sv[he.Idx] = newval;
                    // The instance may have been brought up to date to a redefined class while this store
                    // was under way: it then went into the old slot vector. Check the layout again and, if it
                    // moved, store through the full path, which finds the slot again.
                    if (ReferenceEquals(System.Threading.Volatile.Read(ref hit.Layout), he.Layout)
                        && ReferenceEquals(System.Threading.Volatile.Read(ref hit._slots), sv)) return newval;
                }
            }
        }
        return SlotValueSetICSlow(obj, newval, cell);
    }

    private static LispObject SlotValueSetICSlow(LispObject obj, LispObject newval, ReaderCache cell)
    {
        if (obj is LispInstance inst)
        {
            if (cell.FindOlder(System.Threading.Volatile.Read(ref inst.Layout), GenericFunction.MethodEpoch) is { } oe
                && TryStoreSlot(inst, oe, newval)) return newval;
            if (!UsesSlotProtocol(inst.Class) && inst.Class.TryGetSlotIndex(cell.Sym, out _)
                && MakeSlotEntry(inst, cell.Sym, GenericFunction.MethodEpoch) is { } ne)
                cell.Push(ne);
        }
        return SetSlotValueCore(obj, cell.Sym, newval);
    }

    private static bool TryStoreSlot(LispInstance inst, ReaderCache.Entry e, LispObject newval)
    {
        var sv = System.Threading.Volatile.Read(ref inst._slots);
        if ((uint)e.Idx < (uint)sv.Length
            && ReferenceEquals(System.Threading.Volatile.Read(ref inst.Layout), e.Layout))
        {
            sv[e.Idx] = newval;
            return ReferenceEquals(System.Threading.Volatile.Read(ref inst.Layout), e.Layout)
                && ReferenceEquals(System.Threading.Volatile.Read(ref inst._slots), sv);
        }
        return false;
    }

    /// <summary>(slot-value obj 'name) with a per-call-site cache of the slot's
    /// index, keyed and invalidated like <see cref="ReaderIC"/>.</summary>
    public static LispObject SlotValueIC(LispObject obj, ReaderCache cell)
    {
        if (obj is LispInstance hit)
        {
            var he = cell.E;
            if (he != null && he.Epoch == GenericFunction.MethodEpoch && ReferenceEquals(System.Threading.Volatile.Read(ref hit.Layout), he.Layout)
                && TryReadSlot(hit, he.Layout, he.Idx, out var hv) && hv != null)
                return hv;
        }
        return SlotValueICSlow(obj, cell);
    }

    private static LispObject SlotValueICSlow(LispObject obj, ReaderCache cell)
    {
        for (int attempt = 0; ; attempt++)
        {
        try
        {
        if (obj is LispInstance inst)
        {
            int epoch = GenericFunction.MethodEpoch;
            var e = cell.E;
            if (e != null && e.Epoch == epoch && ReferenceEquals(System.Threading.Volatile.Read(ref inst.Layout), e.Layout))
            {
                if (TryReadSlot(inst, e.Layout, e.Idx, out var v) && v != null) return v;
                return SlotValueCore(obj, cell.Sym);
            }
            var e2 = cell.FindOlder(System.Threading.Volatile.Read(ref inst.Layout), epoch);
            if (e2 != null)
            {
                if (TryReadSlot(inst, e2.Layout, e2.Idx, out var v) && v != null) return v;
                return SlotValueCore(obj, cell.Sym);
            }
            if (!UsesSlotProtocol(inst.Class) && inst.Class.TryGetSlotIndex(cell.Sym, out int idx))
            {
                if (MakeSlotEntry(inst, cell.Sym, epoch) is { } ne)
                    cell.Push(ne);
                return SlotValueOfInstance(inst, cell.Sym, cell.Sym.Name);
            }
        }
        return SlotValueCore(obj, cell.Sym);
        }
        catch (IndexOutOfRangeException) when (attempt < 16 && obj is LispInstance si && !System.Threading.Monitor.IsEntered(si.Class.DefLock)) { System.Threading.Thread.Yield(); }
        }
    }

    /// <summary>Item3c: the writer twin of <see cref="ReaderIC"/>: the compile-time-inlined
    /// fast path for <c>(setf (accessor obj) newval)</c>, backed by a per-call-site
    /// monomorphic inline cache. Arguments keep the (SETF name) generic function's own
    /// order (new value first, object second) so the call site evaluates its argument forms
    /// in exactly the order the normal call would. On a hit the slot is written straight
    /// into the instance vector; a miss re-resolves the writer, and anything that is not a
    /// plain instance-allocated simple writer (extended accessor, a class whose slot
    /// access takes the *-USING-CLASS protocol,
    /// class-allocated slot, newval-specialized method) falls through to a normal 2-arg
    /// invocation, so semantics are identical to calling the GF.</summary>
    public static LispObject WriterIC(LispObject newval, LispObject obj, WriterCache cell)
    {
        if (obj is LispInstance hit)
        {
            var he = cell.E;
            if (he != null && he.Epoch == GenericFunction.MethodEpoch
                && ReferenceEquals(System.Threading.Volatile.Read(ref hit.Layout), he.Layout))
            {
                var sv = System.Threading.Volatile.Read(ref hit._slots);
                // The vector is read after the layout and the layout looked at again after the store: an instance
                // brought up to date meanwhile took the old vector (the store may be lost, or the index belong to the old
                // layout), and the store is made again through the slow path.
                if ((uint)he.Idx < (uint)sv.Length
                    && ReferenceEquals(System.Threading.Volatile.Read(ref hit.Layout), he.Layout))
                {
                    sv[he.Idx] = newval;
                    if (ReferenceEquals(System.Threading.Volatile.Read(ref hit.Layout), he.Layout)
                        && ReferenceEquals(System.Threading.Volatile.Read(ref hit._slots), sv)) return newval;
                }
            }
        }
        return WriterICSlow(newval, obj, cell);
    }

    private static LispObject WriterICSlow(LispObject newval, LispObject obj, WriterCache cell)
    {
        for (int attempt = 0; ; attempt++)
        {
        try
        {
        if (obj is LispInstance inst)
        {
            var e = cell.E;
            if (e != null && e.Epoch == GenericFunction.MethodEpoch
                && ReferenceEquals(System.Threading.Volatile.Read(ref inst.Layout), e.Layout))
            {
                var sv = System.Threading.Volatile.Read(ref inst._slots);
                if ((uint)e.Idx < (uint)sv.Length
                    && ReferenceEquals(System.Threading.Volatile.Read(ref inst.Layout), e.Layout))
                {
                    sv[e.Idx] = newval;   // instance-allocated by construction of the entry
                    if (ReferenceEquals(System.Threading.Volatile.Read(ref inst.Layout), e.Layout)
                        && ReferenceEquals(System.Threading.Volatile.Read(ref inst._slots), sv)) return newval;
                }
            }
            if (cell.FindOlder(System.Threading.Volatile.Read(ref inst.Layout), GenericFunction.MethodEpoch) is { } oe
                && TryStoreSlot(inst, oe, newval)) return newval;
            if (Emitter.CilAssembler.GetSetfFunctionBySymbol(cell.Sym) is GenericFunction gf
                && gf.SimpleWriterSlot is { } s && !UsesSlotProtocol(inst.Class)
                && inst.Class.TryGetSlotIndex(s, out int idx))
            {
                // Only instance-allocated slots are cacheable as a direct Slots[idx] write;
                // :class-allocation lives on the owner class, so serve it without caching.
                if (MakeSlotEntry(inst, s, GenericFunction.MethodEpoch) is { } ne) cell.Push(ne);
                return SetSlotValueOfInstance(inst, s, s.Name, newval);
            }
        }
        // INVOKE2 for the same reason as the reader's INVOKE1 above.
        return Emitter.CilAssembler.GetSetfFunctionBySymbol(cell.Sym)
                                   .Invoke2(newval, obj);
        }
        catch (IndexOutOfRangeException) when (attempt < 16 && obj is LispInstance wi && !System.Threading.Monitor.IsEntered(wi.Class.DefLock)) { System.Threading.Thread.Yield(); }
        }
    }

    /// <summary>(slot-boundp obj 'name) with the per-call-site cache of <see cref="SlotValueIC"/>: an unbound slot
    /// reads as null in the slot vector.</summary>
    public static LispObject SlotBoundpIC(LispObject obj, ReaderCache cell)
    {
        if (obj is LispInstance hit)
        {
            var he = cell.E;
            if (he != null && he.Epoch == GenericFunction.MethodEpoch && ReferenceEquals(System.Threading.Volatile.Read(ref hit.Layout), he.Layout)
                && TryReadSlot(hit, he.Layout, he.Idx, out var hv))
                return hv != null ? T.Instance : Nil.Instance;
        }
        return SlotBoundpICSlow(obj, cell);
    }

    private static LispObject SlotBoundpICSlow(LispObject obj, ReaderCache cell)
    {
        if (obj is LispInstance inst)
        {
            int epoch = GenericFunction.MethodEpoch;
            if (cell.FindOlder(System.Threading.Volatile.Read(ref inst.Layout), epoch) is { } oe)
            {
                if (TryReadSlot(inst, oe.Layout, oe.Idx, out var ov)) return ov != null ? T.Instance : Nil.Instance;
            }
            else if (!UsesSlotProtocol(inst.Class) && inst.Class.TryGetSlotIndex(cell.Sym, out _)
                     && MakeSlotEntry(inst, cell.Sym, epoch) is { } ne)
                cell.Push(ne);
        }
        return SlotBoundpCore(obj, cell.Sym);
    }

    internal static LispObject SlotBoundpCore(LispObject obj, LispObject slotName)
    {
        if (obj is LispInstanceCondition lic) obj = lic.Instance;
        string name = slotName switch { Symbol sym => sym.Name, _ => slotName.ToString() };
        if (obj is LispInstance fastInst) return SlotBoundpOfInstance(fastInst, slotName, name);
        if (LispStruct.TryAs(obj, out var st))
        {
            var stCls = FindClassOrNil(st.TypeName) as LispClass;
            if (stCls != null && stCls.SlotIndex.TryGetValue(name, out int stIdx) && stIdx < st.SlotCount)
                return st.GetSlot(stIdx) != null ? T.Instance : Nil.Instance;
            return Nil.Instance;
        }
        if (ViaSlotProtocol(obj, slotName, name, out var pMeta, out var pSlot)
            && Startup.Sym("SLOT-BOUNDP-USING-CLASS").Function is LispFunction pSbuc)
            return IsTruthy(CallForPrimary(pSbuc, pMeta, obj, pSlot)) ? T.Instance : Nil.Instance;
        if (obj is SlotDefinition slotd)
            return slotd.ExtraSlots != null && slotd.ExtraSlots.TryGetValue(name, out var bv) && bv != null
                ? T.Instance : Nil.Instance;
        if (obj is LispClass klass && klass.Metaclass != null)
            return GetMetaSlot(klass, name) != null ? T.Instance : Nil.Instance;
        // A funcallable instance (a generic function under a user-defined
        // funcallable class) keeps its slots in ExtraSlots, as SLOT-VALUE and
        // (SETF SLOT-VALUE) already read and write them.
        if (obj is GenericFunction gfb && gfb.StoredClass != null
            && gfb.StoredClass.SlotIndex.ContainsKey(name))
            return gfb.ExtraSlots != null && gfb.ExtraSlots.TryGetValue(name, out var gbv) && gbv != null
                ? T.Instance : Nil.Instance;
        if (obj is LispMethod meth && meth.MetaClass != null)
            return meth.ExtraSlots != null && meth.ExtraSlots.TryGetValue(name, out var mbv) && mbv != null
                ? T.Instance : Nil.Instance;
        if (obj is LispCondition cond)
        {
            var ccls = ClassOf(cond) as LispClass;
            if (ccls != null && ccls.SlotIndex.ContainsKey(name))
            {
                TryReadNativeConditionSlot(cond, name, out var cval);
                LispObject cb = cval != null ? T.Instance : (LispObject)Nil.Instance;
                MultipleValues.SetOne(cb);
                return cb;
            }
            if (Startup.Sym("SLOT-MISSING").Function is LispFunction csm)
            {
                var r = CallForPrimary(csm, ccls ?? (LispObject)Nil.Instance, cond,
                    slotName is Symbol ? slotName : Startup.Sym(name), Startup.Sym("SLOT-BOUNDP"));
                LispObject cb = IsTruthy(r) ? T.Instance : (LispObject)Nil.Instance;
                MultipleValues.SetOne(cb);
                return cb;
            }
            throw new LispErrorException(new LispError(
                $"SLOT-BOUNDP: no slot named {name} in condition {cond.ConditionTypeName}"));
        }
        if (obj is not LispInstance inst)
            throw new LispErrorException(new LispTypeError("SLOT-BOUNDP: not a CLOS instance", obj));
        return SlotBoundpOfInstance(inst, slotName, name);
    }

    // The LispInstance part of SLOT-BOUNDP, split out so the entry can test for a
    // standard instance (a sealed class, one compare) before the other kinds.
    private static LispObject SlotBoundpOfInstance(LispInstance inst, LispObject slotName, string name)
    {
        // A class redefined meanwhile (see LispClass.FinalizeSeq) can leave the slot index looked up
        // below beyond the slot vector it is applied to: look it up again.
        for (int attempt = 0; ; attempt++)
        {
            try { return SlotBoundpOfInstanceCore(inst, slotName, name); }
            catch (IndexOutOfRangeException) when (attempt < 16 && !System.Threading.Monitor.IsEntered(inst.Class.DefLock))
            {
                System.Threading.Thread.Yield();
            }
        }
    }

    [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.AggressiveInlining)]
    private static LispObject SlotBoundpOfInstanceCore(LispInstance inst, LispObject slotName, string name)
    {
        int idx;
        if (!inst.Class.TryGetSlotIndex(slotName, name, out idx) && !TryGetSlotIndexStable(inst.Class, slotName, name, out idx))
        {
            if (Startup.Sym("SLOT-MISSING").Function is LispFunction slotMissing)
            {
                var result = CallForPrimary(slotMissing, inst.Class, inst, slotName is Symbol ? slotName : Startup.Sym(name), Startup.Sym("SLOT-BOUNDP"));
                // slot-boundp returns a SINGLE generalized boolean: explicitly install
                // exactly one value so any secondary values slot-missing returned (it may
                // legally return (values nil x)) do not leak to the caller. ANSI SLOT-MISSING.8.
                LispObject b = IsTruthy(result) ? T.Instance : (LispObject)Nil.Instance;
                MultipleValues.SetOne(b);
                return b;
            }
            throw new LispErrorException(new LispError(
                $"SLOT-BOUNDP: no slot named {name} in class {inst.Class.Name.Name}"));
        }
        // AMOP 5.4: dispatch through slot-boundp-using-class for custom metaclasses.
        if (UsesSlotProtocol(inst.Class) && Startup.Sym("SLOT-BOUNDP-USING-CLASS").Function is LispFunction sbucFn)
            return IsTruthy(CallForPrimary(sbucFn, inst.Class, inst, inst.Class.EffectiveSlots[idx]))
                ? T.Instance : Nil.Instance;
        return SlotBoundpDirect(inst, idx, name) ? T.Instance : Nil.Instance;
    }

    /// <summary>Raw slot-boundness check against the instance layout / class-allocation
    /// store, without slot-value-using-class dispatch. Shared by SLOT-BOUNDP and the
    /// default SLOT-BOUNDP-USING-CLASS method.</summary>
    internal static bool SlotBoundpDirect(LispInstance inst, int idx, string name)
    {
        var cls = inst.Class;
        for (int spin = 0; ; spin++)
        {
            int kind = StableSlotBegin(inst, ref idx, null, name, spin, out int seq, out var layout, out var slots);
            if (kind == 0) continue;
            if (kind == 2)
            {
                var ownerClass = FindClassSlotOwner(cls, name);
                return ownerClass.ClassSlotValues.TryGetValue(name, out var cv) && cv != null;
            }
            bool bound = slots[idx] != null;
            if (StableSlotEnd(inst, seq, layout, slots, spin)) return bound;
        }
    }

    /// <summary>Raw slot-makunbound against the instance layout / class-allocation store,
    /// without slot-value-using-class dispatch. Shared by SLOT-MAKUNBOUND and the default
    /// SLOT-MAKUNBOUND-USING-CLASS method.</summary>
    internal static void SlotMakunboundDirect(LispInstance inst, int idx, string name)
    {
        for (int spin = 0; ; spin++)
        {
            int kind = StableSlotBegin(inst, ref idx, null, name, spin, out int seq, out var layout, out var slots);
            if (kind == 0) continue;
            if (kind == 2)
            {
                FindClassSlotOwnerPublic(inst.Class, name).ClassSlotValues[name] = null;
                return;
            }
            if (!StableSlotEnd(inst, seq, layout, slots, spin)) continue;
            slots[idx] = null!;
            if (StableSlotEnd(inst, seq, layout, slots, spin, afterStore: true)) return;
        }
    }

    public static LispObject SlotMissingDefault(LispObject[] args)
    {
        // args: class, object, slot-name, operation, [new-value]
        var slotName = args.Length > 2 ? args[2] : Nil.Instance;
        var operation = args.Length > 3 ? args[3] : Nil.Instance;
        throw new LispErrorException(new LispError(
            $"SLOT-MISSING: no slot named {slotName} for operation {operation}"));
    }

    public static LispObject SlotUnboundDefault(LispObject[] args)
    {
        // args: class, object, slot-name
        var obj = args.Length > 1 ? args[1] : Nil.Instance;
        var slotName = args.Length > 2 ? args[2] : Nil.Instance;
        // Signal UNBOUND-SLOT condition per CLHS
        var condition = Runtime.MakeConditionFromType(
            Startup.Sym("UNBOUND-SLOT"),
            new LispObject[] { Startup.Sym("NAME"), slotName, Startup.Sym("INSTANCE"), obj });
        throw new LispErrorException(condition);
    }

    /// <summary>True when SHARED-INITIALIZE has no method of its own applicable to CLS,
    /// so the default method is what a dispatch would land on. Cached per class and
    /// dropped wherever SIMPLEINITCHECKED is (adding or removing a method on either
    /// initialization generic function, and class redefinition).</summary>
    private static bool SharedInitializeIsDefault(LispClass cls)
    {
        if (cls.SharedInitSimpleChecked) return cls.SharedInitSimpleValid;
        cls.SharedInitSimpleChecked = true;
        bool simple = true;
        _sharedInitializeSym ??= Startup.Sym("SHARED-INITIALIZE");
        if (_sharedInitializeSym.Function is GenericFunction siGf)
        {
            foreach (var m in siGf.Methods)
            {
                if (AllTSpecializers(m) && m.Qualifiers.Length == 0) continue;
                if (IsMethodApplicableToClass(m, cls)) { simple = false; break; }
            }
        }
        cls.SharedInitSimpleValid = simple;
        return simple;
    }

    /// <summary>(SLOT-EXISTS-P obj name) as the compiler calls it.</summary>
    public static LispObject SlotExistsForm(LispObject obj, LispObject slotName)
        => SlotExists(obj is LispInstanceCondition lic ? lic.Instance : obj, slotName);

    public static LispObject SlotExists(LispObject obj, LispObject slotName)
    {
        if (obj is LispInstance ei && slotName is Symbol es)
        {
            var cell = es.SlotCell ??= new ReaderCache(es);
            var layout = System.Threading.Volatile.Read(ref ei.Layout);
            int epoch = GenericFunction.MethodEpoch;
            var e = cell.E;
            if ((e != null && e.Epoch == epoch && ReferenceEquals(layout, e.Layout)) || cell.FindOlder(layout, epoch) != null)
                return T.Instance;
            if (!UsesSlotProtocol(ei.Class) && ei.Class.TryGetSlotIndex(es, out _)
                && MakeSlotEntry(ei, es, epoch) is { } ne)
                cell.Push(ne);
        }
        return SlotExistsCore(obj, slotName);
    }

    internal static LispObject SlotExistsCore(LispObject obj, LispObject slotName)
    {
        string name = slotName switch
        {
            Symbol sym => sym.Name,
            _ => slotName.ToString()
        };

        if (obj is LispInstance inst)
        {
            if (inst.Class.TryGetSlotIndex(slotName, name, out _))
                return T.Instance;
            if (inst.Class.StructSlotNames != null)
            {
                foreach (var sn in inst.Class.StructSlotNames)
                    if (sn.Name == name) return T.Instance;
            }
            return Nil.Instance;
        }

        // A funcallable instance: its class's slots, as SLOT-VALUE sees them.
        if (obj is GenericFunction gfe && gfe.StoredClass != null)
            return gfe.StoredClass.SlotIndex.ContainsKey(name) ? T.Instance : Nil.Instance;

        if (LispStruct.TryAs(obj, out var ls))
        {
            var cls = FindClassOrNil(ls.TypeName) as LispClass;
            if (cls?.StructSlotNames != null)
            {
                foreach (var sn in cls.StructSlotNames)
                    if (sn.Name == name) return T.Instance;
            }
            // Also check SlotIndex (from FinalizeClass)
            if (cls?.SlotIndex?.ContainsKey(name) == true)
                return T.Instance;
            return Nil.Instance;
        }

        // Native (runtime-signaled) condition: consult its registered class's slots.
        if (obj is LispCondition cond)
            return ClassOf(cond) is LispClass ccls && ccls.SlotIndex.ContainsKey(name)
                ? T.Instance : Nil.Instance;

        // Metaobjects that are not LispInstances: a slot definition, a class and a
        // method. Under a custom slot-definition class, metaclass or method class
        // they hold that class's slots (SLOT-VALUE reads them from ExtraSlots), so
        // SLOT-EXISTS-P has to answer from the same class.
        if (obj is SlotDefinition || obj is LispClass || obj is LispMethod)
            return ClassOf(obj) is LispClass mcls && mcls.SlotIndex.ContainsKey(name)
                ? T.Instance : Nil.Instance;

        return Nil.Instance;
    }
}

public static partial class Runtime
{
    /// <summary>An AMOP accessor generic function (SLOT-DEFINITION-NAME, CLASS-SLOTS, ...) that holds only the default
    /// method it was made with: a call of it from compiled code runs that method's function directly.</summary>
    internal sealed class ProtocolFastEntry
    {
        internal readonly Symbol Sym;
        internal readonly GenericFunction Gf;
        internal readonly LispMethod Default;
        internal readonly Func<LispObject, LispObject> Fn;
        internal volatile bool Plain;
        internal volatile int Epoch = -1;
        internal ProtocolFastEntry(Symbol sym, GenericFunction gf, LispMethod def, Func<LispObject, LispObject> fn)
        { Sym = sym; Gf = gf; Default = def; Fn = fn; }
    }

    private static readonly List<ProtocolFastEntry> _protocolFast = new();
    internal static long ProtocolSlowCount;

    internal static void RegisterProtocolFast(Symbol sym, GenericFunction gf, LispMethod def, Func<LispObject, LispObject> fn)
    {
        lock (_protocolFast) _protocolFast.Add(new ProtocolFastEntry(sym, gf, def, fn));
    }

    /// <summary>The list of (symbol . id) the compiler turns into ProtocolCall1 calls.</summary>
    internal static LispObject ProtocolFastNames()
    {
        var items = new List<LispObject>();
        lock (_protocolFast)
            for (int i = 0; i < _protocolFast.Count; i++)
                items.Add(new Cons(_protocolFast[i].Sym, Fixnum.Make(i)));
        return List(items.ToArray());
    }

    public static LispObject ProtocolCall1(LispObject id, LispObject a)
    {
        var e = _protocolFast[(int)((Fixnum)id).Value];
        if (e.Epoch == GenericFunction.MethodEpoch && e.Plain && ReferenceEquals(e.Sym.Function, e.Gf))
            return e.Fn(a);
        return ProtocolCall1Slow(e, a);
    }

    private static LispObject ProtocolCall1Slow(ProtocolFastEntry e, LispObject a)
    {
        ProtocolSlowCount++;
        int epoch = GenericFunction.MethodEpoch;
        var fn = e.Sym.Function as LispFunction;
        e.Plain = ReferenceEquals(fn, e.Gf) && e.Gf.Methods.Count == 1 && ReferenceEquals(e.Gf.Methods[0], e.Default);
        e.Epoch = epoch;
        return fn!.Invoke1(a);
    }
}

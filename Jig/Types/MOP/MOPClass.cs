namespace Jig.Types.MOP;

public class MOPClass : Object, IClass {
    // An instance of this class would be a class, not an instance. 
    
    public MOPClass() {}

    public MOPClass(Symbol name, IEnumerable<IClass> supers, IEnumerable<ISlotDefinition> slots) {
        Class = Bootstrap.StandardClass;
        SlotValues =
        [
            name,
            List.ListFromEnumerable(supers.Cast<SchemeValue>()),
            List.ListFromEnumerable(slots.Cast<SchemeValue>()),
        ];
    }

    public override string Print() {
        return $"#<<class> {Name.Print()}>";
    }
    public IClass Class {get; set;}
    public Symbol Name {
        get => (Symbol)SlotValues[0];
        set => SlotValues[0] = value;
    }
    public IEnumerable<IClass> DirectSuperClasses {
        get => (IEnumerable<IClass>)SlotValues[1];
        set => SlotValues[1] = List.ListFromEnumerable(value.Cast<SchemeValue>());
    }
    public IEnumerable<ISlotDefinition> DirectSlots {get;}
    public IEnumerable<IClass> ClassPrecedenceList {get;}
    public IEnumerable<ISlotDefinition> EffectiveSlots {get;}
    public IEnumerable<IClass> DirectSubClasses {get;}
    public IEnumerable<IMethod> DirectMethods {get;}
    public static IClass EnsureClass(Type type) {
        throw new NotImplementedException();
    }
}
namespace Jig.Types.MOP;

public class MOPClass : Object, IClass {
    // An instance of this class would be a class, not an instance. 
    
    public MOPClass() {}

    public MOPClass(Symbol name, IEnumerable<MOPClass> supers, IEnumerable<SlotDefinition> slots) {
        Class = Bootstrap.StandardClass;
        SlotValues =
        [
            name,
            Jig.List.ListFromEnumerable(supers),
            Jig.List.ListFromEnumerable(slots)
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
        // TODO: UGGHGHH!! I guess when we make SchemeValue an IObject we can fix all this
        set => SlotValues[1] = List.ListFromEnumerable(value.Select(i => i is MOPClass @class ? @class : throw new Exception()));
    }
    public IEnumerable<ISlotDefinition> DirectSlots {get;}
    public IEnumerable<IClass> ClassPrecedenceList {get;}
    public IEnumerable<ISlotDefinition> EffectiveSlots {get;}
    public IEnumerable<IClass> DirectSubClasses {get;}
    public IEnumerable<IMethod> DirectMethods {get;}
}
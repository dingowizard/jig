namespace Jig.Types.MOP;

public interface IClass :  IObject {
    
    Symbol Name {get;}
    IEnumerable<IClass> DirectSuperClasses {get;}
    IEnumerable<ISlotDefinition> DirectSlots {get;} // TODO: we likely need to subclass (sub-interface?) with Effective- and Direct-
    IEnumerable<IClass> ClassPrecedenceList {get;}
    IEnumerable<ISlotDefinition> EffectiveSlots {get;}
    IEnumerable<IClass> DirectSubClasses {get;}
    IEnumerable<IMethod> DirectMethods {get;}
    
}
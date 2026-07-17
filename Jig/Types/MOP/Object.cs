namespace Jig.Types.MOP;

public class Object : SchemeValue, IObject {

    public IClass Class {get; set;}
    
    public SchemeValue[] SlotValues {get; set;}
    
    public override string Print() {
        throw new NotImplementedException();
    }
    
}
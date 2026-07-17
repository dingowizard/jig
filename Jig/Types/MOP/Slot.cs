namespace Jig.Types.MOP;

public class Slot : SchemeValue, IObject {
    public override string Print() {
        throw new NotImplementedException();
    }
    public IClass Class {get; set;}
}
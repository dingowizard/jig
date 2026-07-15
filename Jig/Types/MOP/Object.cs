namespace Jig.Types.MOP;

public class Object : SchemeValue {

    // These fields should potentially be internal rather than public
    public Class Class {get;}
    
    public object? Data {get; protected set;}
    
    public override string Print() {
        throw new NotImplementedException();
    }
    
}
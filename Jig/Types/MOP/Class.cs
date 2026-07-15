namespace Jig.Types.MOP;

public class Class : Object {
    // An instance of this class would be a class, not an instance. 

    public override string Print() {
        return $"#<<class>>";
    }
}
namespace Jig.Types.MOP;

public interface IObject {
    
    // NOTE: MOP allows changing the class of an instance!
    IClass Class {get; set;}
    
}

public interface IObjects : IEnumerable<IObject>, IObject {}
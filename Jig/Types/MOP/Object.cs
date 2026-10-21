using System.Collections;
namespace Jig.Types.MOP;

public class Object :  IObject {

    public IClass Class {get; set;}
    
    public IObject[] SlotValues {get; set;}
    
    
}

public class Objects : IObjects {
    private readonly IEnumerable<IObject> _objects;

    public Objects(IEnumerable<IObject> obs) {
        _objects = obs;
    }

    public IEnumerator<IObject> GetEnumerator() {
        foreach (var o in  _objects) {
            yield return o;
            
        }
    }
    IEnumerator IEnumerable.GetEnumerator() {
        return GetEnumerator();
    }
    public IClass Class {get; set;}
}
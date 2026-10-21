using System.Collections;
namespace Jig.Types.MOP;

public class Object :  SchemeValue {

    
    public SchemeValue[] SlotValues {get; set;}


    public override string Print() {
        throw new NotImplementedException();
    }
}

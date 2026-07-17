namespace Jig.Types.MOP;

public class SlotDefinition : Object, ISlotDefinition {
    public IClass Class {get; set;} = Bootstrap.SlotDefinition;

    public SlotDefinition(Symbol name) {
        // TODO: more fields
        SlotValues = [name];
    }
    public override string Print() {
        throw new NotImplementedException();
    }
}
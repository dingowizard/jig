namespace Jig.Types.MOP;

public interface ISlotDefinition : IObject {
    
    // things that are in a Slot Definition:
    // Name, Allocation (instance or class. class is like static fields)  and Type (the slot's type. not necessarily enforced) as forms that could appear in a defclass form
    // the initialization form. this together with its lexical env is available as a thunk called the initfunction
    // slot initialization args are available as a list of symbols
    // a documentation string (or #f)
    // DirectSlot Definition MetaObjects additionally have:
    // names of the generic functions that are generated to serve as readers and writers
    // accessors are broken down into readers and writers.
    // You can't have this for effective slots because of multiple inheritance and potential name clashes (I think ...)
}
namespace Jig.Types.MOP;

public static class Bootstrap {
    public static MOPClass StandardClass {get;} // this is <class>
    public static MOPClass StandardObject {get;} // this is <object>
    
    public static MOPClass Top {get;}
    
    public static MOPClass SlotDefinition {get;}

    static Bootstrap() {
        // initialize <class> and <object>
        StandardClass = new MOPClass();
        StandardObject = new MOPClass();
        Top = new MOPClass();
        // both have standard-class/<class> for class
        StandardClass.Class = StandardClass;
        StandardObject.Class = StandardClass;
        Top.Class = StandardClass;
        // In fact, the class of every metaobject class is standard-class <class>
        // In order for standard class to do anything, it needs some data
        // But first we need SlotDefinitions
        SlotDefinition = new MOPClass();
        SlotDefinition.Class = StandardClass;
        SlotDefinition.SlotValues = [
            new Symbol("<slot-definition>"), // name
            List.ListFromEnumerable( new MOPClass[] {StandardObject}), // direct supers. TODO: we should consistently follow either AMOP or GOOPS
            List.ListFromEnumerable(new SlotDefinition[]
            {
                // I think it's alright to use the SlotDefinition cstor since we've already allocated BootStrap.StandardClass
                new (new Symbol("name")),
                
            }), // slot-definitions
        ];
        StandardClass.SlotValues = [
            new Symbol("<class>"), // name
            List.ListFromEnumerable( new MOPClass[] {StandardObject}), // direct supers
            List.ListFromEnumerable(new SlotDefinition[]
            {
                new (new Symbol("name")),
                new (new Symbol("direct-supers")),
                new (new Symbol("slots")),
                
            }), // slot-definitions
        ];

        StandardObject.SlotValues = [
            new Symbol("<object>"), // name
            List.ListFromEnumerable( new MOPClass[] {Top}), // direct supers
            List.ListFromEnumerable(new SlotDefinition[]
            { }), // slot-definitions
        ];
        
        // <class> / standard-class. 
        // ---------------------------
        // class : <class>
        // --------------------------
        // slots : ['<class>, (<class> <object> <top>), ((slot-def 'name ...) (slot-def 'supers ...) (slot-def 'slots ...)]
        // -------------------------


        // <object> / standard-object is a class object
        // it will have data like this:
        /// -----------------------------------------|
        // class: standard-class, aka <class>
        // -----------------------------------------|
        // slots: ['<object>, (<top>), (), ... ]
        // ------------------------------------------|

    }
}
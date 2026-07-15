namespace Jig.Types.MOP;

public static class Bootstrap {
    public static Class ClassClass {get;} // this is <class>
    public static Class ObjectClass {get;} // this is <object>

    static Bootstrap() {
        // initialize <class> and <object>
        // <class> is its own immediate class
        // <class> is also the immediate class of <object>
        // 
        
    }
}
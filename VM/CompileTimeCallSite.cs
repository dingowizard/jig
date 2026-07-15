using Jig;
namespace VM;

public class CompileTimeCallSite {
    
    // TODO: if the right compiler option were set, we might want to store the operator here as a constant too
    // but maybe that should be a subclass
    
    public CompileTimeCallSite(int argc) {
        ArgCount = argc;
        ConstantArgs = new SchemeValue[argc];
    }

    public void AddConstantArg(int index, LiteralExpr arg) {
        ConstantArgs[index] = arg;
    }
    
    public readonly int ArgCount;
    
    public SchemeValue?[] ConstantArgs {get; protected set;}

}
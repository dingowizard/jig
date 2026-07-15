using Jig;
namespace VM;

public class RunTimeCallSite {
    
    public ICallable Operator {get; protected set;}

    public RunTimeCallSite(CompileTimeCallSite ctSite) {
        Operands = ctSite.ConstantArgs;

    }
    
    public SchemeValue?[] Operands {get; protected set;}
}
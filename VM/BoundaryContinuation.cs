using Jig;
namespace VM;

public class BoundaryContinuation : TopLevelTemplateContinuation {
    
    public SchemeValue Result {get; set;}

    public int RunDepth;

    public uint BaseSP;

    public bool IsLive {get; set;} = true;

    public BoundaryContinuation(int depth, uint baseSP) : base((xs) => { ;}) {
        RunDepth = depth;
        BaseSP = baseSP;
        
    }

    private BoundaryContinuation(ContinuationAny cont) : base(cont) {}
}
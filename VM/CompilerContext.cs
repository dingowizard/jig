using Jig;
using Jig.Expansion;
using Sys = System.Collections.Generic;

namespace VM;

public abstract class CompilerContext {
   
   public abstract int ScopeLevel {get;}
   
   public bool Tail {get;}
   
   public bool Operator {get;} // TODO: Not sure whether it makes sense to have two bools here (for operator ad operand), but let's see
   
   public bool Operand {get;}

   public int StartLine {get; set;}
   

   public class TopLevel : CompilerContext {
      public override int ScopeLevel {get;} = 0;
   }

   public class Scoped : CompilerContext {

      private Scoped(int scopeLevel) {
         ScopeLevel = scopeLevel;
      }
      
      public override int ScopeLevel {get;}
      
   }
   
    
   // In the original Compiler, the Environment is only used to find keys and add keys in the toplevel dict 
   // probably we could not hold the Environment since all we really need are the top level parameters
   
   public Environment Environment {get; set;}
   
   
   Sys.List<SchemeValue> Literals {get; set;}
   Sys.List<Parameter> Bindings {get; set;}
    
}
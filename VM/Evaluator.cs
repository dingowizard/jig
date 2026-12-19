using Jig;
using Jig.Expansion;
using Jig.IO;
using Jig.Types;

namespace VM;

public class Evaluator : IEvaluator<Machine> {

    public Evaluator(uint phase = 0) {
        TypeResolver tr = new TypeResolver();
        var interop = new InterOp(tr, this);
        VM.InterOp.GlobalInterOp = interop; // TODO: ARGH!!!
        InterOp = interop;
        Phase =  phase;
        Expander = new Expander(this, new VMFactory(Phase + 1));
        Variables = Environment = Environment.Minimal();
        Runtime = new Machine(this, (Environment)Variables);
        Keywords = Runtime.FreshCoreSyntax();

    }
    public IInterOp InterOp {get;}

    public uint Phase { get;  }

    public IExpansionRule EvaluateTransformerExpression(ParsedLambda transformerLambdaExpr, ExpansionContext context)
    {
        
        // TODO: needs a compiler, a compile-time environment
        if (Environment is null) throw new Exception($"unable to evaluate transformer expression: Environment was null.");
        if (Environment.TopLevels.Keys.Count == 0) {
            Console.WriteLine($"EvaluatoTransformExpression: empty env. phase is {this.Phase}");
            Console.WriteLine($"{transformerLambdaExpr.SrcLoc?.ToString() ?? "null"}");
            throw new Exception($"unable to evaluate transformer expression {transformerLambdaExpr.Print()}: Environment {Environment.GetHashCode()} is empty. owner phase = {context.Expander.Owner.Phase}");
        }
        var compiler = new Compiler(); // should class be static?
        var code = compiler.CompileExprForREPL(transformerLambdaExpr, Environment);
        object result = List.Null;
        Runtime.Load(code, Environment, Cont);
        Runtime.Run();
        Procedure proc = result as Procedure ?? throw new Exception("a transformer should evaluate to a procedure");
        return new Transformer(proc, Runtime);
        
        void Cont(object[] forms) => result = forms[0];
    }
    
    
    // public Syntax ApplyTransformer(Jig.Expansion.Transformer transformer, Syntax syntax) {}
    IRuntime IEvaluator.Runtime => Runtime;

    public Expander Expander { get; }
    public IEvaluatorFactory Factory { get; } = new VMFactory();

    public SyntaxEnvironment Keywords { get; }

    public void REPLEval(ContinuationAny continuation, Syntax syntax)
    {
        var context = new ExpansionContext(this, Environment.TopLevels.Keys, ExpansionContextType.REPL);
        var program = Expander.ExpandREPLForm(syntax, context);
        
        // TODO: put compiler in runtime and hide loading and running?
        var compiler = new Compiler();
        var code = compiler.CompileExprForREPL(program, Environment);
        // TODO: if we load a different environment here, doesn't that clobber the old one. And then what?
        // NOTE: also a problem in ExecuteFile
        LoadAndRun(code, Environment, continuation);
        // Runtime.Load(code, Environment, continuation);
        // // TODO: move continuation argument to Run?
        // try {
        //     Runtime.Run();
        // } catch (SchemeRuntimeException ex) {
        //     
        // }
        
    }

    public void LoadAndRun(Template template, Environment env, ContinuationAny continuation) {
        Runtime.Load(template, env, continuation);
        // TODO: move continuation argument to Run?
        try {
            Runtime.Run();
        } catch (SchemeRuntimeException ex) {
            LoadAndRun(ex.Template, ex.Environment, ex.Continuation);
        }
        
    }

    public void LoadAndRun(Template template, Environment env, Continuation continuation) {
        Runtime.Load(template, env, continuation);
        // TODO: move continuation argument to Run?
        try {
            Runtime.Run();
        } catch (SchemeRuntimeException ex) {
            LoadAndRun(ex.Template, ex.Environment, ex.Continuation);
        }
    }

    public void Eval(ContinuationAny continuation, Syntax syntax, IRuntimeEnvironment env)
    {
        throw new NotImplementedException();
    }

    public void EvalSequence(IEnumerable<Syntax> syntax, ExpansionContextType type = ExpansionContextType.LibraryBody, ContinuationAny? continuation = null)
    {
        if (continuation is null) {
            continuation = Evaluator.DefaultContinuation;

        }
        var context = new ExpansionContext(this, Environment.TopLevels.Keys, type);
        var parsedProgram =
            Expander.ExpandSequence(syntax, context);
        var compiler = new Compiler();
        ParsedForm[] program = parsedProgram.ToArray();
        var compiled = compiler.CompileFile(program, Environment);
        Runtime.Load(compiled, Environment, continuation);
        Runtime.Run();
    }

    public static void DefaultContinuation(object[] results)
    {
        // TODO: this should use the default output port
        // TODO: Evaluator should have a field and an option for passing a continuation to its constructor
        // EValuator factory will also need an optional cstr parameter
        foreach (var val in results) {
            if (val is not SchemeValue.VoidType) {
                // File.AppendAllLines("/home/dave/lan/projects/Jig/log.txt", [form.Print()]);
                Console.WriteLine(SchemeValue.PrintValue(val));
            }
        }
    }

    public void Import(ParsedImportForm importForm) {
        foreach (var importSpec in importForm.Specs) {
            if (LibraryLibrary.Instance.TryFindLibrary(importSpec, out ILibrary? library)) {
                ImportKeywords(library, importSpec.Level);
                ImportVariables(library, importSpec.Level);
            } else if (importSpec.Name[0].Name.Equals("clr")) {
                ILibrary clrLib = InterOp.ImportClrNameSpace(string.Join(".", importSpec.Name.Skip(1).Select(s => s.Name)));
                // Console.WriteLine($"it has the following vars: {string.Join(", ", clrLib.VariableExports.Select(b => b.Parameter.Symbol.Name))}");
                ImportKeywords(clrLib, importSpec.Level);
                ImportVariables(clrLib, importSpec.Level);
                LibraryLibrary.Instance.RegisterLibrary(importSpec.Name, clrLib);
            } else {
                throw new  Exception($"failed to find library: {importSpec}");
            }
        }
    }

    public void ImportKeywords(ParsedImportForm importForm) {
        foreach (var importSpec in importForm.Specs) {
            if (LibraryLibrary.Instance.TryFindLibrary(importSpec, out ILibrary? library)) {
                ImportKeywords(library, importSpec.Level);
            } else {
                throw new  Exception($"failed to find library: {importSpec}");
            }
        }
    }

    public void ImportKeywords(ILibrary library, int phase = 0) {
        
        IEvaluator evaluator = this;
        while (phase != 0) {
            evaluator = evaluator.Expander.Evaluator;
            phase--;
        }
        foreach (var tup in library.KeywordExports) {
            // TODO: it's so wrong that we are passing around symbols here :(
            if (evaluator.Keywords.HasEntry(tup.Item1)) {
                // TODO: here we should have the identifer, but we don't so we can't check to see
                // if the same name was imported from the same library. Boo.
                
                // no need to add same rule again
                continue;
            }
            evaluator.Keywords.Add(new Identifier(tup.Item1), tup.Item2);
        }
    }

    public void ImportVariables(ParsedImportForm importForm) {
        foreach (var importSpec in importForm.Specs) {
            if (LibraryLibrary.Instance.TryFindLibrary(importSpec, out ILibrary? library)) {
                ImportVariables(library, importSpec.Level);
            } else {
                throw new Exception($"unable to import library: {importSpec}");
            }
        }
    }
    
    public void ImportVariables(ILibrary library, int phase = 0) {
        IEvaluator evaluator = this;
        while (phase != 0) {
            evaluator = evaluator.Expander.Evaluator;
            phase--;
        }
        
        foreach (var binding in library.VariableExports) {
            evaluator.Variables.DefineTopLevel(binding.Parameter, binding);
        }
        
    }

    public void Import(ILibrary library, int phase = 0) {
        IEvaluator evaluator = this;
        while (phase != 0) {
            evaluator = evaluator.Expander.Evaluator;
            phase--;

        }
        
        foreach (var tup in library.KeywordExports) {
            // TODO: it's so wrong that we are passing around symbols here :(
            evaluator.Keywords.Add(new Identifier(tup.Item1), tup.Item2);
        }
        
        foreach (var binding in library.VariableExports) {
            evaluator.Variables.DefineTopLevel(binding.Parameter, binding);
        }

    }

    public Machine Runtime { get; }
    public IRuntimeEnvironment Variables { get; }
    
    public Environment Environment { get; }
}

public class SchemeRuntimeException : Exception {
    
    public SchemeRuntimeException(Template template, Continuation continuation, Environment env, string message, Exception innerException) : base(message, innerException) {
        Template = template;
        Continuation = continuation;
        Environment = env;
    }
    public Template Template {get;}
    public Continuation Continuation {get;}
    public Environment Environment {get; set;}
}

public class VMFactory : IEvaluatorFactory {

    public VMFactory(uint phase = 0) {
        Phase = phase;
    }

    public uint Phase { get;  }

    public IEvaluator Build() {
        return new Evaluator(Phase);

    }
}

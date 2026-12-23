using System.Runtime.InteropServices.Marshalling;
namespace Jig.Expansion;

public class Expander
{

    public Expander(IEvaluator owner, IEvaluatorFactory evaluatorFactory) {
        Owner = owner;
        _evaluator = new Lazy<IEvaluator>(evaluatorFactory.Build);
    }
    
    public IEvaluator Owner { get; }
    
    private Lazy<IEvaluator> _evaluator;
    
    public IEvaluator Evaluator => _evaluator.Value;


    public ParsedForm Expand(Syntax syntax, ExpansionContext context) {
        var semiParsed = FirstPass(syntax, context);
        var result = SecondPass(semiParsed, context);
        return result;

    }

    internal ParsedForm SecondPass(SemiParsedForm firstPass, ExpansionContext context) {
        return firstPass.SecondPass(context);
    }

    internal SemiParsedForm FirstPass(Syntax syntax, ExpansionContext context) {
        
        // In order for it to know what is a definition and what is an expression, the expander has
        // to expand macro uses by applying transformers, because we could have a transformer that does
        // something like take "(oof 2 b)" and expand it to "(define b 2)" for example.
        // It should refrain however from fully expanding some keyword forms like if, set!, lambda, etc
        // The expander needs to process all define forms and define syntax forms before doing certain
        // expansion tasks (such as the right hand side of a definition, as one example).
        // This is important for example when there are mutually-recursive function definitions.
        // The variable use of the procedure defined later inside the definition of the procedure defined
        // first will not be parsed correctly otherwise. Also any transformers defined in the block need
        // to be defined before their first use by the expander. These are the reasons for the first-pass.
        // During the first pass, the expander proceeds as follows:
        // For each form in the body: if the form is a list, if the first element of the list is an
        // identifier, if the identifier is bound to a transformer in the syntax environment,
        // then apply the transformer. Then apply the first-pass expander to the result of that application.
        // If the form is a define, then try to find the binding for the variable, if there is no binding,
        // make one, and record the new binding. If the form is a define-syntax, then find or make the binding
        // for the variable and evaluate the RHS in the phase n+1 environment (where n is the current phase)
        // and bind the value to the variable in the current syntax environment.
        // Begin forms are "spliced in" -- the first level of subforms become forms at the level where
        // the begin occurs. In other words, if the begin is body-level in a library then its first
        // level of subforms become body-level.
        // These subforms have to be processed in the manner described above
        // -- expand macro uses, register define form variables, evaluate and bind define syntaxes.
        // In certain bodies (libraries and lambdas) definitions are not allowed after the first
        // expression in the sequence. This will be caught as a syntax error in the first of the expander.
        // I think I'd rather do this in the second pass after splicing in the begin -- the second pass
        // would be dealing with a different list, one that doesn't include begin forms at the body level
        while (true) {
            if (syntax is Syntax.Literal lit) {
                return new SemiParsedLiteral(lit);
            }
            if (syntax is Identifier id) {
                // This is a variable reference -- an expression. It is occuring either as body level expression
                // ins a sequence or in an argument context
                // It doesn't need to get processed until
                // second pass. When all the defines have been registered
                return new SemiParsedVar(id);

            }
            if (Syntax.E(syntax) is SyntaxList.NonEmpty stxList) {
                if (stxList.First is Identifier kw) {
                    if (Owner.Keywords.TryFind(kw, out IExpansionRule? rule)) {
                        // we found a keyword, so apply rule
                        var expanded = rule.Expand(syntax, context);
                        // TODO: expand for transformers should return Syntax, not ParsedForm
                        if (expanded is SemiParsedForm semi) {
                            return semi;
                        } else {
                            syntax = expanded;
                            continue;
                        }
                    }
                }
                return new SemiParsedApplication(stxList, syntax.SrcLoc );
            }

            throw new NotImplementedException($"couldn't expand {syntax.Print()}, a {syntax.GetType()}. syntax-e(syntax) is {Syntax.E(syntax)} a {Syntax.E(syntax).GetType()}");

        }
    }

    // TODO: can't these Expand functions be static?
    // I think they can be, but First pass accesses the expander's owner property
    // it could instead get it through context.Expander.Owner. Is that better though?
    public ParsedForm[] ExpandSequence(IEnumerable<Syntax> syntaxes, ExpansionContext context) {
        SemiParsedForm[] firstPass = ExpandSequenceFirstPass(syntaxes, context);
            
        return firstPass.Select(s => SecondPass(s, context)).ToArray();
    }

    private static bool OnlyExpressionsAllowedAfterLastDefinition(ExpansionContext context) {
        return context.Type is ExpansionContextType.LibraryBody or ExpansionContextType.LambdaBody;
    }

    private static bool HasOrIsAnExpression(SemiParsedForm semiParsedForm) {
        if (semiParsedForm is not SemiParsedDefine &&
            semiParsedForm is not SemiParsedDefineSyntax &&
            semiParsedForm is not SemiParsedBegin) {
            // defines, define-syntaxes and possibly begins are the only defns. So if it's not one of those things, it's an expression
            return true;
        }
        // so at this point, the form might be an expression or it might be a begin that has an expression
        return semiParsedForm is SemiParsedBegin {HasExpression: true};
    }

    public SemiParsedForm[] ExpandSequenceFirstPass(IEnumerable<Syntax> syntaxes, ExpansionContext context) {
        
        System.Collections.Generic.List<SemiParsedForm> semiParsedForms = [];
        foreach (var stx in syntaxes) {
            var semiParsedForm = FirstPass(stx, context);
            
            if ( OnlyExpressionsAllowedAfterLastDefinition(context) && HasOrIsAnExpression(semiParsedForm) ) {
                // the semi parsed form is in a lambda body or a library body
                // AND it is the first expression after the definitions
                
                context = context.ExtendWithExpressionContext();
            }
            if (semiParsedForm is SemiParsedBegin begin) {
                // splice in the begins
                
                // TODO: when and where do we catch that we are no longer in a definition context?
                // context needs to carry what kind of sequence we are in
                // or there need to be different ExpandSequence methods
                semiParsedForms.AddRange(begin.SemiParsed);
            } else {
                semiParsedForms.Add(semiParsedForm);
            }
        }
        return semiParsedForms.ToArray();
    }

    
    public ParsedForm ExpandREPLForm(Syntax syntax, ExpansionContext context) {
        SemiParsedForm semiParsed = FirstPass(syntax, context);
        // TODO: maybe this should be tucked away inside SemiParsedImportForm
        if (semiParsed is SemiParsedImportForm importForm) {
            foreach (var library in importForm.Libraries) {
                foreach (var kw in library.KeywordExports) {
                    context.Expander.Owner.Keywords.REPLAdd(kw);
                }
            }
        }
        return SecondPass(semiParsed, context);
    }
}

internal class SemiParsedApplication : SemiParsedExpression
{
    public SemiParsedApplication(SyntaxList.NonEmpty stxList, SrcLoc? syntaxSrcLoc) : base(stxList, syntaxSrcLoc) {
        SubForms = stxList.ToArray<Syntax>();
    }
    public Syntax[] SubForms {get; set;}

    public override ParsedForm SecondPass(ExpansionContext context) {
        var newContext = context.ExtendWithExpressionContext();
        var expanded = SubForms.Select(s => newContext.Expand(s)).ToArray();
        return new ParsedApplication(expanded, SrcLoc);
    }
}

internal class SemiParsedVar : SemiParsedExpression {
    public SemiParsedVar(Identifier id) : base(id.Expression, id.SrcLoc)
    {
        // TODO: you probably have to save other fields of id
        Identifier = id;
    }
    public Identifier Identifier {get;}

    public override ParsedForm SecondPass(ExpansionContext context)
    {
            if(context.TryResolve(Identifier, out var binding)) {
                if (binding.ScopeLevel == 0) {
                    return new ParsedVariable.TopLevel(Identifier, binding, Identifier.SrcLoc);
                }
                return new ParsedVariable.Lexical(Identifier, binding, Identifier.SrcLoc);
            }
            // If we couldn't resolve the identifier to a binding, then possibly we are in the REPL
            // and this is part of a mutually recursive definition
            // TODO: the context should be able to tell us whether we are in fact in a REPL
            // the problem is that the binding we need doesn't exist yet, so whenever we define the variable
            // we shouldn't make a new one
            binding = new Parameter.Maybe(
                Identifier.Symbol,
                Identifier.ScopeSet,
                0, // this is a top level var that will need to be defined later
                0, // TODO: mmmmm. not sure if the var index is used for toplevels, but if it is, that's going to be a problem
                Identifier.SrcLoc);
            context.AddBinding(binding);
            // now we need the var
            return new ParsedVariable.MaybeTopLevel(Identifier, binding, Identifier.SrcLoc);
            throw new Exception($"could not resolve Identifier {Identifier.Symbol.Print()} @ {Identifier.SrcLoc}");
    }
}

internal class SemiParsedLiteral : SemiParsedExpression
{
    public SemiParsedLiteral(Literal lit)  : base(lit.Expression, lit.SrcLoc) {
        Literal = lit;
    }
    public new Literal Literal {get;}

    public override ParsedForm SecondPass(ExpansionContext context) {
        return new ParsedLiteral(new Identifier(new Symbol("quote")), Literal, Literal.SrcLoc);
    }
}

public abstract class SemiParsedForm : Syntax // note: has to be a syntax because this is what is returned by IExpansionRule
{
    public SemiParsedForm(object expr, SrcLoc? srcLoc = null) : base(expr, srcLoc)
    {
    }
    
    public abstract ParsedForm SecondPass(ExpansionContext context);
}
public abstract class SemiParsedDefinition : SemiParsedForm {
    public SemiParsedDefinition(SchemeValue expr, SrcLoc? srcLoc = null) : base(expr, srcLoc) { }
    
}
public abstract class SemiParsedExpression : SemiParsedForm {
    public SemiParsedExpression(object expr, SrcLoc? srcLoc = null) : base(expr, srcLoc) { }
    
}

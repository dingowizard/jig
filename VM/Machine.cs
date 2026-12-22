using System.Diagnostics;
using System.Runtime.InteropServices;
using Jig;
using Jig.Expansion;
namespace VM;


public class Machine : IRuntime {

    private bool Loud = false;

    private int RunDepth = 0;

    public Machine(IEvaluator evaluator, Environment env, uint stackSize = 512) {
        _stackSize = stackSize;
        Evaluator = evaluator;
        ENVT = env;
        VARS = [];
        // TODO: why do both Load and this constructor set the CONT?
        CONT = new TopLevelTemplateContinuation(TopLevelContinuation);
        RuntimeEnvironment = ENVT;
        // TODO: no need for dictionary
        CoreSyntax = FreshCoreSyntax().Rules.Select(kvp => (kvp.Key, kvp.Value) ).ToArray();
        Stack = new object[stackSize];
        // TODO: replace Template with ulong[] Instructions and Literals
        // NOTE: this will affect the Disassembler and debugging.
        // maybe hold off until we figure out debug table and stack tracing
        Template = Template.Empty;
        DynamicEnvironment = new DynamicEnvironment.TopLevel();
        // ApplyProcedure = new Procedure(ENVT, ApplyTemplate);
    }
    
    // internal Procedure ApplyProcedure {get;}
    internal static Template ApplyTemplate => new (
        // TODO: the compiler could probably just attach this to the bottom of every compiled application
        // but it is currently not sophisticated enough to easily compute the addresses of the labels correctly
        // this will be something to look into when the new CompilerContext is up and running
        
        2, // This is code that pops and pushes from the stack and doesn't use environment
                          // so this value and parameter values below shouldn't do matter
                          // TODO: Maybe don't use this type of class for this
        code: [
            (ulong)OpCode.IsCallable << 56,
            ((ulong)OpCode.JumpIfFalse << 56) + 16ul,
            (ulong)OpCode.Swap << 56,
            (ulong)OpCode.CheckArity << 56,
            ((ulong)OpCode.JumpIfFalse << 56) + 17ul,
            (ulong)OpCode.IsSavedContinuation << 56,
            ((ulong)OpCode.JumpIfFalse << 56) + 8ul,
            (ulong)OpCode.ApplySavedContinuation << 56,
            (ulong)OpCode.IsPrimitive << 56,
            ((ulong)OpCode.JumpIfFalse << 56) + 11ul,
            (ulong)OpCode.CallPrimitive << 56,
            (ulong)OpCode.IsClrCall << 56,
            ((ulong)OpCode.JumpIfFalse << 56) + 14ul,
            (ulong)OpCode.ClrCall << 56,
            (ulong)OpCode.ExtendEnvironment << 56,
            (ulong)OpCode.Transfer << 56,
            ((ulong)OpCode.BadCall << 56) + 0ul,
            ((ulong)OpCode.BadArgs << 56) + 3ul,
        ],
        vars: [],
        lits: [],
        2,
        false
        );
    internal Winders Winders = new Winders();
    

    private ulong IR;
    
    internal ulong PC;


    public object VAL = SchemeValue.Void;

    public Location[] VARS = [];

    internal Template Template;

    internal readonly object[] Stack;
    
    private readonly uint _stackSize;

    internal uint SP = 0;
    internal uint FP = 0;

    internal Continuation CONT;

    internal Environment ENVT;

    public IEvaluator Evaluator;

    internal object Pop() {
        if (SP == 0) throw new Exception("stack is empty");
        SP--;
        var result = Stack[SP];
        // Console.WriteLine($"popped {result.Print()}. stack = {StackToList().Print()}");
        return result;
    }

    internal void Push(object val) {
        if (SP == _stackSize) {
            throw new Exception("stack is full");
        }
        try {

            Stack[SP] = val;
        }
        catch {
            Console.WriteLine($"val = {val}, a {val.GetType()}");
            throw;
        }
        SP++;
        // Console.WriteLine($"pushed {val.Print()}. stack = {StackToList().Print()}");
    }

    private void ClearStack() {
        SP = 0;
        FP = 0;
    }
    
    internal ActivationStack ActivationStack = new();

    internal void Call(bool debug = false) {
        
        
        // Console.WriteLine($"call: (stack is {StackToList().Print()}");
        if (VAL is Procedure proc) {
            // NOTE: the reason why the procedure code has the job of binding the args
            // is because of how primitives work. If the runtime bound the args for the procedures,
            // then there would be nothing on the stack for the primitive functions to use.
            // probably Primitives could be redesigned though.
            // For example, primitives could get the arg values from the environment rather than the stack.
            System.Collections.Generic.List<object> args = [];
            while (SP > FP) {
                args.Add(Pop());
            }
            try {
                ENVT = proc.Environment.ExtendForProcCall(proc, args);
            }
            catch {
                Array.ForEach(Disassembler.Disassemble(proc.Template), Console.WriteLine);
                throw;
            }

            if (debug) {
                ActivationStack.Push(proc, CONT);
            }

            VARS = proc.Locations;
            Template = proc.Template;
            PC = 0ul;
            return;
        }


        if (VAL is SavedContinuation sc) {
            sc.Apply(this);
            return;

        }
        throw new Exception($"VM: in Call @ {PC - 1}: expected procedure or saved continuation, got {VAL.GetType()}");
    }

    internal SchemeValue[] SaveStackFrameToArray() {
        var results = new SchemeValue[SP - FP];
        Array.Copy(Stack, FP, results, 0, results.Length);
        return results;
    }

    internal Jig.List StackToList() {
        Jig.List result = List.Null;
        for (int i = 0; i < SP; i++) {
            result = Jig.List.Cons(Stack[i], result);
        }
        return result;
    }

    private Jig.List ConsumeStackFrameToList() {
        Jig.List result = List.Null;
        for (uint i = FP; i < SP; i++) {
            result = Jig.List.Cons(Stack[i], result);
        }

        SP = FP;
        // Console.WriteLine($"popped {result.Print()}. stack = {StackToList().Print()}");
        return result;
    }

    public void Run() {
        RunDepth++;
        try {
            RunLoop();
        }
        finally {
            RunDepth--;
            
        }
    }
    

    public void RunLoop()
    {
        // Array.ForEach(Disassembler.Disassemble(Template), Console.WriteLine);
        // Console.WriteLine("VARS:");
        // int locNo = 0;
        // foreach (var loc in VARS)
        // {
        //     Console.WriteLine($"\t{locNo++}\t{loc.GetHashCode()}");
        //
        // }
        Loud = false;
        while (true) {
            // Fetch
            // Debug.Assert(PC < (ulong)Template.Code.Length,
            //     $"PC was {PC} and Template length was {Template.Code.Length}");
            if (PC >= (ulong)Template.Code.Length)
            {
                
                Console.WriteLine($"*** PC ({PC}) ran past template ***");
                Array.ForEach(Disassembler.Disassemble(Template), Console.WriteLine);
                throw new Exception($"");
            }
            IR = Template.Code[PC];
            PC++;
            // Execute
            OpCode opCode = (OpCode)(IR >> 56);
            if (Loud) Console.WriteLine(Disassembler.Decode((int)PC - 1, IR, Template.Literals, Template.Vars));
            switch (opCode) { 
                case OpCode.Push:
                    Push(VAL!);
                    continue;
                case OpCode.Pop:
                    VAL = Pop();
                    continue;
                case OpCode.PushFP:
                    Push(FP); // TODO: FP can be too big?
                    continue;
                case OpCode.PopFP:
                    FP = (uint)Pop();
                    continue;
                case OpCode.SPToFP:
                    FP = SP;
                    continue;
                case OpCode.Lit:
                    VAL = Template.Literals[IR & 0x00FFFFFFFFFFFFFF];
                    continue;
                case OpCode.PushContinuationForArg:
                    /* When a procedure performs a non-tail procedure call,
                     it packages its important state information up into a partial continuation;
                     this record saves the values of
                     1) the environment,
                     2) template,
                     3) PC,and
                     4) continuation registers, and
                     5) any temporary values on the eval stack. */
                    CONT = new ContinuationForArg(
                        Template,
                        IR & 0x00FFFFFFFFFFFFFF,
                        ENVT,
                        VARS,
                        FP,
                        CONT);
                    FP = SP;
                    continue;
                case OpCode.PushContinuationForNonTailBody:
                    CONT = new ContinuationForNonTailBody(
                        Template,
                        IR & 0x00FFFFFFFFFFFFFF,
                        ENVT,
                        VARS,
                        FP,
                        CONT);
                    FP = SP;
                    continue;
                case OpCode.PushContinuationForBodyThunk:
                    // NOTE: unlike other PushContinuations,
                    // we're not doing anything with the FP,
                    // the surrounding code is responsible
                    CONT = new PartialContinuation(
                        Template,
                        IR & 0x00FFFFFFFFFFFFFF,
                        ENVT,
                        VARS,
                        FP,
                        CONT,
                        0,
                        true);
                    continue;
                case OpCode.PopContinuation:
                    CONT.Pop(this);
                    continue;
                case OpCode.PopContinuationDB:
                    CONT.Pop(this);
                    ActivationStack.PopTo(this);
                    continue;
                case OpCode.Call:
                    // TODO: VAL already has the procedure
                    // seems silly to pop it into VAL again
                    // but then we have to NOT push it onto stack
                    
                    // maybe by having another CompilationContext for operator
                    VAL = Pop();
                    // *************
                    // TODO: all of this logic needs to be done by OpCode.Call too
                    // we need to check the arg count of any kind of callable thing
                    // TODO: and remove that logic other places it currently appears
                    var callableThing = VAL as ICallable;
                    if (callableThing is null) {
                        // TODO: we need to raise a different condition from wrong num.
                        // we'll get to this later.
                        throw new Exception($"trying to call a non-callable: {SchemeValue.PrintValue(VAL)}");
                    }
                    if (ArgsAreBad(callableThing, out (bool atleast, int expected, int actual) argsInfo)) {
                        SetUpRaiseBadArgs(argsInfo);
                        Call();
                        continue;
                    }
                    if (VAL is Primitive primProc) {
                        // Primitives are handled differently from user-defined procedures
                        // args are not bound in the environment
                        // it should not be possible to have errors
                        // so type checking needs to have already been done.
                        primProc.Apply(this);
                        // TODO: does CONT.Pop belong in the Primitive procedure?
                        CONT.Pop(this);
                        continue;
                    }
                    
                    if (VAL is SavedContinuation cnt) {
                        // When you apply a saved continuation, you need to do the winders first.
                        // We'll make a continuation that does all the winders. It's continuation will be this one.
                        // That will get applied below. After the winders are done
                        // We'll apply the saved continuation
                        // TODO: could all this logic be inside SavedContinuation.Apply?
                        // maybe not. It's making my brain hurt. 
                        if (!cnt.SavedWinders.Equals(Winders)) { // TODO: ReferenceEquals?
                            CONT = cnt.SavedWinders.DoWinders(this, cnt);
                            if (CONT is not WinderThunkCont.ThunkCont wThunk)
                                throw new Exception( "if winders aren't equal, we SHOULD have a WinderThunk (or BaseCont?)");
                            // winders need to be called with no arguments, but if we're applying a saved
                            // continuation, there may be arguments
                            // so we should save the frame pointer on the stack
                            // set the fp to sp
                            // then call the first thunk
                            // when we get to the saved continuation itself, after doing the winders, 
                            // we need to pop the fp off the stack
                            Push(FP);
                            FP = SP;
                            CONT = wThunk.Continuation;
                            VAL = wThunk.Thunk;
                            Call(); // When we Call, the procedure is wThunk.Thunk, stored in VAL ... so NOT a SavedContinuation
                            continue;

                        }
                        cnt.Apply(this);
                        // if (cont.Saved is TopLevelContinuation) {
                        //     return;
                        // }
                        continue;
                    }
                    // Primitive2 and user-defined procedures are here. Builtins are here
                    Call();
                    continue;
                case OpCode.CallDB:
                    VAL = Pop();
                    // *************
                    // TODO: all of this logic needs to be done by OpCode.Call too
                    // we need to check the arg count of any kind of callable thing
                    // TODO: and remove that logic other places it currently appears
                    var callable = VAL as ICallable;
                    if (callable is null) {
                        // TODO: we need to raise a different condition from wrong num.
                        // we'll get to this later.
                        throw new Exception($"trying to call a non-callable: {SchemeValue.PrintValue(VAL)}");
                    }
                    if (ArgsAreBad(callable, out (bool atleast, int expected, int actual) badArgsInfo)) {
                        Console.WriteLine($"in CallDB for {callable.ToString()}, ArgsAreBad");
                        SetUpRaiseBadArgs(badArgsInfo);
                        Call(true);
                        continue;
                    }
                    if (VAL is Primitive primitiveProc) {
                        ActivationStack.Push(primitiveProc, CONT);
                        primitiveProc.Apply(this);
                        CONT.Pop(this);
                        ActivationStack.PopTo(this);
                        continue;
                    }
                    
                    if (VAL is SavedContinuation cont) {
                        if (!cont.SavedWinders.Equals(Winders)) { // TODO: ReferenceEquals?
                            CONT = cont.SavedWinders.DoWinders(this, cont);
                            if (CONT is not WinderThunkCont.ThunkCont wThunk)
                                throw new Exception( "if winders aren't equal, we SHOULD have a WinderThunk (or BaseCont?)");
                            Push(FP);
                            FP = SP;
                            CONT = wThunk.Continuation;
                            VAL = wThunk.Thunk;
                            Call(true); // NOTE: we're calling the first winder
                            continue;

                        }
                        cont.Apply(this);
                        continue;
                    }
                    Call(debug: true);
                    continue;
                case OpCode.CallWValues:
                    var producer = (Procedure)ENVT.GetArg(0);
                    var continuationProc = (Procedure)ENVT.GetArg(1);
                    // Console.WriteLine($"in call-with-values: continuationProc:");
                    // Array.ForEach(Dissassembler.Disassemble(continuationProc.Template), Console.WriteLine);
                    // Console.WriteLine($"required params: {continuationProc.Required}. hasRest? {continuationProc.HasRest}");
                    CONT = new PartialContinuationForCallWithValues(
                        continuationProc.Template,
                        0,
                        continuationProc.Environment,
                        continuationProc.Locations, // TODO: consistent naming
                        FP,
                        CONT,
                        continuationProc.Required,
                        continuationProc.HasRest);
                    VAL = producer;
                    Call();
                    continue;
                case OpCode.CallCC:
                    VAL = (Procedure)ENVT.GetArg(0); // put the lambda expr or procedure in VAL
                    Push(new SavedContinuation(CONT, Stack.Take((int)SP).ToArray(), Winders.Copy(), DynamicEnvironment.Copy()));
                    // the following line is wrong because even though
                    // the call instruction expects procedure to be on the stack, the 
                    // Call function does not. Ew.
                    // Push(VAL);
                    Call();
                    continue;
                case OpCode.PushWinder:
                    Procedure beforeThunk = (Procedure)Pop();
                    Procedure afterThunk = (Procedure)Pop();
                    this.Winders.Push(beforeThunk, afterThunk);
                    continue;
                case OpCode.PopWinder:
                    this.Winders.Pop();
                    continue;
                case OpCode.Arg:
                    VAL = ENVT.GetArg(IR & 0x00FFFFFFFFFFFFFF);
                    continue;
                case OpCode.SetArg:
                    try {
                        ENVT.SetArg(IR & 0x00FFFFFFFFFFFFFF, Pop());
                    }
                    catch (Exception) {
                        Console.WriteLine($"PC = {PC - 1}");
                        // Console.WriteLine($"ARGS count = {ENVT.ArgsLength}. index was {IR & 0x00FFFFFFFFFFFFFF}");
                        Array.ForEach(Disassembler.Disassemble(Template), Console.WriteLine);
                        throw;
                    }
                    continue;
                case OpCode.Var:
                    ulong n = IR & 0x00FFFFFFFFFFFFFF;
                    if (n > (ulong)VARS.Length  - 1) {
                        throw new Exception($"index {n} out of bounds of VARS array (length = {VARS.Length}");
                    }
                    try {
                        VAL = VARS[n].Value!;
                    }
                    catch (Exception) {
                        var assVio = new AssertionViolation();
                        var mStr = $"tried to reference an undefined variable: {Template.Vars[n].Symbol.Print()}.";
                        var m = new Message(mStr);
                        var contCond = new ContinuationCondition(CONT, ActivationStack.Copy());
                        var compCondition = CompoundCondition.Make(assVio, m, contCond);
                        SP = FP; // Why are we destroying this stack frame? would FP = SP be better?
                        Push(compCondition);
                        Console.WriteLine($"about to goto Condition. {mStr} ");
                        goto Condition;
                    }
                    continue;
                case OpCode.SetVar:
                    VARS[IR & 0x00FFFFFFFFFFFFFF].Value = Pop();
                    continue;
                case OpCode.Jump:
                    PC = IR & 0x00FFFFFFFFFFFFFF;
                    continue;
                case OpCode.JumpIfFalse:
                    // TODO: is it necessary to test first that Pop() is bool?
                    if (Pop().Equals(false)) {
                        PC = IR & 0x00FFFFFFFFFFFFFF;
                    }
                    continue;
                case OpCode.Lambda:
                    var t = (Template)Pop();
                    var e = (VM.Environment)Pop();
                    VAL = new Procedure(e, t);
                    continue;
                case OpCode.Env:
                    VAL = ENVT;
                    continue;
                case OpCode.ArgToArgs:
                    var tmp = ENVT.GetArg(IR & 0x00FFFFFFFFFFFFFF);
                    if (tmp is not IEnumerable<SchemeValue> ys) {
                        throw new Exception($"expected list argument but got {tmp}");
                    }
                    foreach (var form in ys.Reverse<SchemeValue>()) {
                        // TODO: barf
                        Push((SchemeValue)form);
                    }
                    continue;
                case OpCode.Halt:
                    // if we're here then we've popped the top level continuation
                    // Console.WriteLine($"Toplevel! sp = {SP}");
                    if (CONT is BoundaryContinuation bc) {
                        if (!bc.IsLive || bc.RunDepth != RunDepth) throw new Exception("barrier condition");
                        if (SP < bc.BaseSP) throw new Exception("stack underflow below call-in boundary");
                        if (SP - bc.BaseSP > 1) throw new NotImplementedException("Unhandled multiple results to boundary continuation");
                        if (SP == bc.BaseSP) {
                            bc.Result = SchemeValue.Void;
                        } else {
                            bc.Result = Pop();
                        }
                        return;
                    }
                    var results = new System.Collections.Generic.List<object>();
                    while (SP > 0) {
                        results.Add(Pop());
                    }
                    // TODO: this procedure could be a property of the VM rather than the continuation ...
                    if (CONT is TopLevelContinuation top) {
                        top.Procedure(results.ToArray());
                    } else {
                        // Console.WriteLine($"CONT is {CONT.GetType()}");
                        // TODO: how did we get here without changing CONT to the TopLevelContinuation?
                        // it's concerning that we need to use this continuation procedure
                        // we're getting here when error applies the continuation from and argument position
                        // so the bug is probably somewhere in the code for applying continuations
                        Machine.TopLevelContinuation(results.ToArray());
                    }
                    // TODO: make this the only return statement in the loop
                    return;
                case OpCode.Abort:
                    var cond = (Condition)VAL;
                    // TODO: get message from cond and write it
                    Console.Error.WriteLine($"unhandled exception: {cond.Print()}");
                    if (!ActivationStack.Empty) {
                        if (cond.TryGet<ContinuationCondition>(out ContinuationCondition? cCond)) {
                            if (cCond.ActivationStack is not null) {
                                cCond.ActivationStack.StackTrace(Console.Error);
                            } else {
                                ActivationStack.StackTrace(Console.Error); // TODO: this should be some Port
                            }
                        } else {
                            ActivationStack.StackTrace(Console.Error); // TODO: this should be some Port
                        }
                    }
                    if (!TopLevelSavedContinuation.SavedWinders.Equals(Winders)) { // TODO: ReferenceEquals?
                            CONT = TopLevelSavedContinuation.SavedWinders.DoWinders(this, TopLevelSavedContinuation);
                            if (CONT is not WinderThunkCont.ThunkCont wThunk)
                                throw new Exception( "if winders aren't equal, we SHOULD have a WinderThunk (or BaseCont?)");
                            Push(FP);
                            FP = SP;
                            CONT = wThunk.Continuation;
                            VAL = wThunk.Thunk;
                            Call(); // NOTE: we're calling the first winder
                            continue;

                    }
                    TopLevelSavedContinuation.Apply(this);
                    return;
                case OpCode.IsCallable:
                    // This is used inside the template for apply
                    // we're expected not to remove anything from the stack. Just add one bool
                    Debug.Assert(Stack.Length >= 1);
                    Push(Stack[SP - 1] is ICallable);
                    continue;
                case OpCode.Swap:
                    Debug.Assert(Stack.Length >= 2);
                    (Stack[SP - 2], Stack[SP - 1]) = (Stack[SP - 1], Stack[SP - 2]);
                    continue;
                case OpCode.CheckArity:
                    // at this point we should have swapped args to apply so stack should be:
                    //
                    // ---STACK---
                    // 0 rator
                    // 1 rands
                    // -------<-- SP
                    // the point of this is that if the rands are bad, we're going to make a continuation
                    // where they have been popped off and a new value can be pushed on
                    ICallable op = (ICallable)Stack[SP - 2];
                    List xs = (List)Stack[SP - 1];
                    Push(!ArgsAreBad(op, xs));
                    continue;
                case OpCode.IsSavedContinuation:
                    Debug.Assert(Stack.Length >= 2);
                    Push(Stack[SP - 2] is SavedContinuation);
                    continue;
                case OpCode.IsPrimitive:
                    // stack:
                    // rator
                    // rands
                    // <------- SP
                    Debug.Assert(Stack.Length >= 2);
                    // Console.WriteLine($"In OpCode.IsPrimitive: Stack[SP - 2] = {Stack[SP - 2].Print()}, a {Stack[SP - 2].GetType()}");
                    Push(Stack[SP - 2] is Primitive);
                    continue;
                case OpCode.IsClrCall:
                    // stack:
                    // rator
                    // rands
                    // <------- SP
                    Debug.Assert(Stack.Length >= 2);
                    // Console.WriteLine($"In OpCode.IsPrimitive: Stack[SP - 2] = {Stack[SP - 2].Print()}, a {Stack[SP - 2].GetType()}");
                    Push(Stack[SP - 2] is ClrPrimitive);
                    continue;
                    
                case OpCode.ApplySavedContinuation: {
                    // args are on top because they've been popped
                    List gs = (List)Pop();
                    SavedContinuation kont = (SavedContinuation)Pop();
                    // I think saved continuation expects args to be separately on stack
                    // TODO: rethink having args as list. this is only convenient for procedures
                    foreach (var x in gs.Reverse()) {
                        Push(x);
                    }
                    if (!kont.SavedWinders.Equals(Winders)) { // TODO: ReferenceEquals?
                        CONT = kont.SavedWinders.DoWinders(this, kont);
                        if (CONT is not WinderThunkCont.ThunkCont wThunk)
                            throw new Exception( "if winders aren't equal, we SHOULD have a WinderThunk (or BaseCont?)");
                        Push(FP);
                        FP = SP;
                        CONT = wThunk.Continuation;
                        VAL = wThunk.Thunk;
                        // TODO: hm ... This will be circular?
                        Call(true); // NOTE: we're calling the first winder
                        continue;

                    }
                    kont.Apply(this);
                    continue;
                }
                case OpCode.CallPrimitive:
                    List ss = (List)Pop();
                    Primitive pv = (Primitive)Pop();
                    // I think saved continuation expects args to be separately on stack
                    // TODO: rethink having args as list. this is only convenient for procedures
                    // UGH: after collecting all the args on the stack into a list we are not pushing them back
                    // onto the stack!?!
                    foreach (var x in ss.Reverse()) {
                        Push(x);
                    }
                    ActivationStack.Push(pv, CONT);
                    pv.Apply(this);
                    // if (pv.Name == "integer?") {
                    //     Console.WriteLine($"about to pop continuation of call to integer?. {CONT.Required} {((PartialContinuation)CONT).ReturnAddress}");
                    // }
                    CONT.Pop(this);
                    ActivationStack.PopTo(this);
                    continue;
                case OpCode.ClrCall:
                    List argumnts =  (List)Pop();
                    ClrPrimitive clrPrimitive = (ClrPrimitive)Pop();
                    ActivationStack.Push(clrPrimitive, CONT);
                    try {
                        var r = clrPrimitive.Delegate(argumnts);
                        Push(VAL = r);

                    } catch (Exception x) {
                        throw;
                    }
                    CONT.Pop(this);
                    ActivationStack.PopTo(this);
                    continue;
                case OpCode.ExtendEnvironment:
                    // ---STACK---
                    // 0 rator
                    // 1 rands
                    // -------<-- SP
                    Debug.Assert(Stack.Length >= 2);
                    List arguments = (List)Pop();
                    // now we've consumed the args, but we're going to leave the procedure on the stack
                    Procedure procedure = (Procedure)Stack[SP - 1];
                    if (procedure is null) throw new Exception();
                    if (procedure.Environment is null) throw new Exception($"procedure {procedure.Template.Name} has no environment!?");
                    ENVT = procedure.Environment.ExtendForProcCall(procedure, arguments);
                    continue;
                case OpCode.Transfer:
                    // ---STACK---
                    // 0 rator
                    // -------<-- SP
                    Procedure fn = (Procedure)Pop();
                    ActivationStack.Push(fn, CONT);
                    VARS = fn.Locations;
                    Template = fn.Template;
                    PC = 0ul;
                    continue;
                case OpCode.ArgsToList:
                    System.Collections.Generic.List<object> list = [];
                    while (SP != FP) {
                        list.Add(Pop());
                    }
                    list.Reverse();
                    Push(list.ToJigList());
                    continue;
                case OpCode.BadArgs:
                    // ---STACK---
                    // 0 rator
                    // 1 rands
                    // -------<-- SP
                    
                    // addr represents the return address for the continuation
                    // that we'll make to resume apply with a given value for args
                    var addr = IR & 0x00FFFFFFFFFFFFFF;
                    List argus =  (List)Pop();
                    ICallable calla = (ICallable)Stack[SP - 1]; // we want this still on the stack
                    (bool atleast, int expected, int actual) = BadArgsInfo(calla, argus);
                    var ass = new AssertionViolation();
                    var sm = $"wrong number of arguments in call. expected {(atleast ? "at least " : "")}{expected} but got {actual}";
                    var msg = new Message(sm);
                    var continuationCondition = new ContinuationCondition(CONT, ActivationStack.Copy());
                    var compoundCondition = CompoundCondition.Make(ass, msg, continuationCondition);
                    SP = FP;
                    Push(compoundCondition);
                    var p = ENVT.TopLevels.Keys.FirstOrDefault(p => p.Symbol.Name.Equals("raise-continuable"));
                    Debug.Assert(p is  not null, $"for wrong num args: no raise-continuable found in top levels. for condition : {sm}");
                    var binding = ENVT.TopLevels[p];
                    var v = binding.Location.Value;
                    var raiseProc = v as Procedure;
                    Debug.Assert(raiseProc is not null, "for wrong num args: raise-continuable was not a procedure");
                    Debug.Assert(raiseProc.Required == 1, "for wrong num args: raise-continuable should be a procedure that takes one and only one argument");
                    Debug.Assert(!raiseProc.HasRest, "for wrong num args: raise-continuable should be a procedure that takes one and only one argument");
                    VAL = raiseProc;
                    // ActivationStack.Push(raiseProc.Template.Name.Symbol.Name, CONT);
                    Call(true);
                    continue;
                case OpCode.BadCall:
                    
                    // ---STACK---
                    // 0 rands
                    // 1 rator
                    // -------<-- SP
                    
                    // address represents the return address for the continuation
                    // that we'll make to resume apply with a given value for args
                    var address = IR & 0x00FFFFFFFFFFFFFF;
                    object notCallableThing = Pop();
                    var asst = new AssertionViolation();
                    var mssg = new Message(new String($"tried to call non-callable value {notCallableThing}"));
                    var contCondition = new ContinuationCondition(CONT, ActivationStack.Copy());
                    var compoundC = CompoundCondition.Make(asst, mssg, contCondition);
                    SP = FP;
                    Push(compoundC);
                    var pt = ENVT.TopLevels.Keys.FirstOrDefault(p => p.Symbol.Name.Equals("raise-continuable"));
                    Debug.Assert(pt is  not null, "for operator not callable: no raise-continuable found in top levels");
                    var bindg = ENVT.TopLevels[pt];
                    var vl = bindg.Location.Value;
                    var rProc = vl as Procedure;
                    Debug.Assert(rProc is not null, "for operator not callable: raise-continuable was not a procedure");
                    Debug.Assert(rProc.Required == 1, "for operator not callable: raise-continuable should be a procedure that takes one and only one argument");
                    Debug.Assert(!rProc.HasRest, "for operator not callable: raise-continuable should be a procedure that takes one and only one argument");
                    VAL = rProc;
                    // ActivationStack.Push(raiseProc.Template.Name.Symbol.Name, CONT);
                    Call(true);
                    continue;
                case OpCode.NewCall:
                // this transfers control to the apply template, which will 
                // check the operator and make sure it's callable,
                // check the argument count against the procedure's expectations
                // make a call to raise with the appropriate conditions if these checks fail,
                // will figure out what kind of callable the operator is
                // and transfer control to the right place
                
                // TODO: we should think about when exactly the args on the stack should be turned into a list
                // The apply logic expects to start with stack like:
                // STACK
                // rands -----<- FP
                // rator -----
                // ---------<- SP
                
                // but we have:
                // STACK
                // randn -----<- FP
                // ...
                // rand2
                // rand1
                // rand0
                // rator -----
                // ---------<- SP
                
                // SO:
                var rtor = Pop();
                System.Collections.Generic.List<object> argsList = [];
                while (SP != FP) {
                    argsList.Add(Pop());
                }
                // the last added to the list is randn, which is correct
                Push(argsList.ToJigList());
                Push(rtor);
                
                
                // Something to think about here: we've messed up the stack, so a continuation that was saved with the 
                // stack with all the args separate will be wrong. So shouldn't we create a new frame for the apply logic?
                // Maybe not. The saved-continuation has a copy of the stack that it restores. And when we return from apply, we should
                // have cleared down to the FP
                
                
                // The args only really needs to be turned into a list once we know that we have a procedure though.
                // continuations and primitives expect their args to be separate on the stack.
                // Maybe extend env should turn args into list?
                // But I think the restart for bad args needs to be able to take a list and push it onto the stack of apply's arguments

                // could we branch on type of operator just after
                // maybe there could be different restarts for primitive v saved continuation v procedure
                // and the ones for primitive and saved continuation could push the replacement args onto the stack
                // or maybe we should make primitive and saved-continuation have the same calling convention as procedure
                // This would require re-writing all the primitives.
                
                
                // Scheme itself doesn't know about the difference between primitives and procedures. That's an implementation
                // detail that should be hidden. Likewise saved-continuations work just like procedures. (_are_ procedures?)

                Template = ApplyTemplate;
                
                PC = 0ul;
                continue;
                    
                default: throw new Exception($"unhandled case {opCode} in Execute");
            }
            Condition:
                var prtr = ENVT.TopLevels.Keys.FirstOrDefault(p => p.Symbol.Name.Equals("raise-continuable"));
                Debug.Assert(prtr is  not null, "for operator not callable: no raise-continuable found in top levels");
                var bdg = ENVT.TopLevels[prtr];
                var vlu = bdg.Location.Value;
                var rPrc = vlu as Procedure;
                Debug.Assert(rPrc is not null, "raise-continuable was not a procedure");
                Debug.Assert(rPrc.Required == 1, "raise-continuable should be a procedure that takes one and only one argument");
                Debug.Assert(!rPrc.HasRest, "raise-continuable should be a procedure that takes one and only one argument");
                VAL = rPrc;
                // ActivationStack.Push(raiseProc.Template.Name.Symbol.Name, CONT);
                Call(true);
                continue;

        }

    }
    private static (bool atleast, int expected, int actual) BadArgsInfo(ICallable calla, List argus) {
        int len = argus.Length;
            if (calla.HasRest) {
                return (true, calla.Required, len);
            }
    
            return (false, calla.Required, len);
    }
    
    private void SetUpRaiseBadArgs((bool atleast, int expected, int actual) badArgsInfo) {
            // If the arg count is wrong, we create a compound condition
            // that contains a
            // &assertion
            var ass = new AssertionViolation();
            // &who
            // &message
            var msg = new Message(new String($"wrong number of arguments in call. expected {(badArgsInfo.atleast ? "at least " : "")}{badArgsInfo.expected} but got {badArgsInfo.actual}"));
            // &irritants
            // probably also a &continuation condition, but we'll come to this later.
            var continuationCondition = new ContinuationCondition(CONT, ActivationStack.Copy());
            var compoundCondition = CompoundCondition.Make(ass, msg, continuationCondition);
            // we need to push that onto the stack (but what do we do about the current stack frame
            // and are we making a new continuation?)
            // Let's just clear these bad args.
            SP = FP;
            Push(compoundCondition);
            // the current continuation I think is the continuation for the call, which is maybe fine
            // it would be nice if we could have the continuation for what needs to be done with _good_ arguments
            // but there's not an easy way to get that from here I don't think
            // and we need to get the top exception handler out of the dynamic env slot
            // that has current exception handlers
            
            // var handlerList = DynamicEnvironment.LookUp(0) as List.NonEmpty;
            // Debug.Assert(handlerList is not null, "for wrong num args: *current-exception-handlers* was not a list");
            // var handler = handlerList.Car;
            // var handlerProc = handler as Procedure;
            // Debug.Assert(handlerProc is not null, "for wrong num args: exception handler was not a procedure");
            // Debug.Assert(handlerProc.Required == 1, "for wrong num args: handler should be a procedure that takes one and only one argument");
            // Debug.Assert(!handlerProc.HasRest, "for wrong num args: handler should be a procedure that takes one and only one argument");
            // VAL = handlerProc;

            // TODO: notice that this does not DIRECTLY use the dynamic environment.
            // originally we got *current-exception-handlers* directly
            // the problem with this is that we then need to set *curren-etc* to its cdr
            // but then restore it later
            // in other words we need to parameterize it.
            // it is still not clear to me that we _want_ a DynEnv 
            var p = ENVT.TopLevels.Keys.FirstOrDefault(p => p.Symbol.Name.Equals("raise-continuable"));
            Debug.Assert(p is  not null, "for wrong num args: no raise-continuable found in top levels");
            var binding = ENVT.TopLevels[p];
            var v = binding.Location.Value;
            var raiseProc = v as Procedure;
            Debug.Assert(raiseProc is not null, "for wrong num args: raise-continuable was not a procedure");
            Debug.Assert(raiseProc.Required == 1, "for wrong num args: raise-continuable should be a procedure that takes one and only one argument");
            Debug.Assert(!raiseProc.HasRest, "for wrong num args: raise-continuable should be a procedure that takes one and only one argument");
            VAL = raiseProc;
            // ActivationStack.Push(raiseProc.Template.Name.Symbol.Name, CONT);


            // then we need to transfer call the exception handler
            // by doing everything we normally do for a call

    }
    private static bool ArgsAreBad(ICallable op, List xs) {
        if (op.HasRest) {
            return (xs.Length < op.Required);
        }
        return (xs.Length != op.Required);
    }
    
    private bool ArgsAreBad(ICallable callable, out (bool atleast, int expected, int actual) valueTuple) {
            if (callable.HasRest) {
                if (SP - FP < callable.Required) {
                    valueTuple = (true, callable.Required, (int)(SP - FP));
                    return true;
                }
            } else {
                if (SP - FP != callable.Required) {
                    // Array.ForEach(Disassembler.Disassemble(callable.Template), Console.WriteLine);
                    valueTuple = (false, callable.Required, (int)(SP - FP));
                    return true;
                }  
            }
            valueTuple = (false, 0, 0);
            return false;
    }

    public void Load(Template program, Environment env, ContinuationAny cont) {
        PC = 0;
        var proc = new Procedure(env, program);
        Template = proc.Template;
        VARS = proc.Locations;
        ClearStack();
        ActivationStack.Reset(); // TODO: this has to be done on errror. 
        ENVT = env;
        CONT = new TopLevelTemplateContinuation(cont);
        // TODO: we could probably just make this once _after_ we load all the libraries
        TopLevelSavedContinuation = new SavedContinuation(CONT, Stack.Take((int)SP).ToArray(), Winders.Copy(), DynamicEnvironment.Copy());
    }

    public void Load(Template program, Environment env, Continuation cont) {
        PC = 0;
        var proc = new Procedure(env, program);
        Template = proc.Template;
        VARS = proc.Locations;
        ClearStack();
        ActivationStack.Reset();
        ENVT = env;
        CONT = cont;
        TopLevelSavedContinuation = new SavedContinuation(CONT, Stack.Take((int)SP).ToArray(), Winders.Copy(), DynamicEnvironment.Copy());
    }

    public object CallIn(Procedure proc, List args) {
        var savedRegisters = SaveRegisters();
        BoundaryContinuation boundaryContinuation = null;
        try {
            FP = SP;
            boundaryContinuation = new BoundaryContinuation(depth: RunDepth + 1, baseSP: SP);
            CONT = boundaryContinuation;
            Template = proc.Template; VARS = proc.Locations; PC = 0;
            ENVT = proc.Environment.ExtendForProcCall(proc, args);
            // ActivationStack.PushBoundary();     // not Reset()
            Run();                              // returns when `boundary` is invoked
            return boundaryContinuation.Result;
        }
        finally {
            if (boundaryContinuation != null) boundaryContinuation.IsLive = false;
            RestoreRegisters(savedRegisters);
        }
        

    }

    private Registers SaveRegisters() {
        return new Registers
        {
            PC = this.PC,
            Template =  this.Template,
            VARS = this.VARS,
            ENVT = this.ENVT,
            CONT = this.CONT,
            VAL = this.VAL,
            FP = this.FP,
            SP = this.SP,
        };
    }

    private void RestoreRegisters(Registers regs) {
        this.PC = regs.PC;
        this.Template = regs.Template;
        this.VARS = regs.VARS;
        this.ENVT = regs.ENVT;
        this.CONT = regs.CONT;
        this.VAL = regs.VAL;
        this.FP = regs.FP;
        this.SP = regs.SP;
        
    }

    struct Registers {
        public ulong PC;
        public Template Template;
        public Location[] VARS;
        public Environment ENVT;
        public Continuation CONT;
        public object VAL;
        public uint FP;
        public uint SP;
    }
    
    // public SchemeValue Apply(Procedure proc, List args) {
    //     var saved = SaveRegisters();            // PC, Template, VARS, ENVT, CONT, VAL, FP, SP
    //     try {
    //         FP = SP;                            // inner frames start above the outer ones
    //         var boundary = new BoundaryContinuation(depth: ++Depth);
    //         CONT = boundary;
    //         Template = proc.Template; VARS = proc.Locations; PC = 0;
    //         ENVT = proc.Environment.ExtendForProcCall(proc, args);
    //         ActivationStack.PushBoundary();     // not Reset()
    //         Run();                              // returns when `boundary` is invoked
    //         return boundary.Result;
    //     } finally {
    //         Depth--;
    //         RestoreRegisters(saved);
    //     }
    // }
    
    private SavedContinuation TopLevelSavedContinuation {get; set;} = null!;

    public IRuntimeEnvironment RuntimeEnvironment {
        get => ENVT;
        private init => ENVT = (Environment)value;
    }
    
    public DynamicEnvironment DynamicEnvironment {get; set; }

    public IEnumerable<(Symbol, IExpansionRule)> CoreSyntax { get; }

    private static void TopLevelContinuation(params object[] forms) {
        foreach (var form in forms) {
            if (form is not SchemeValue.VoidType) {
                File.AppendAllLines("/home/dave/lan/projects/Jig/log.txt", [SchemeValue.PrintValue(form)]);
                Console.WriteLine(SchemeValue.PrintValue(form));
            }
        }
    }

    public SyntaxEnvironment FreshCoreSyntax()
    {
        var coreForms = new Dictionary<Symbol, IExpansionRule>();
        // TODO: these should be identifiers, not symbols, but they need to be resolved correctly
        // TODO: probably we don't want to create new identifiers and symbols ...
        // TODO: the ids should have source locations -- names not rows and columns
        coreForms.Add(new Symbol("library"), new CoreSyntaxRule(CoreParseRules.ParseLibraryForm));
        return new TopLevelSyntaxEnvironment(coreForms);
    }
}

internal class ActivationStack {


    public ActivationStack() {}
    private ActivationStack(Stack<ActivationRecord> stack) {
        _stack = stack;
        
    }
    public void Push(ICallable callable, Continuation cont) {
        var ar = new ActivationRecord(callable, cont);
        _stack.Push(ar);
        // Console.WriteLine($"push {ar.Name}: |{Print()}");
    }

    public void Reset() {
        _stack.Clear();
    }
    
    private Stack<ActivationRecord> _stack = new();
    public void PopTo(Machine vm) {
        // this is the vm after we returned from some function
        // possible skipping several calls (tail calls)
        // we want to remove every call until we're down to the current one
        // if (cc is TopLevelContinuation) {
        //     _stack.Clear();
        //     return;
        // }

        // TODO: we should be using something better than name to test whether we've popped enough
        if (_stack.Count == 0) return;
        while (_stack.Peek().Name != vm.Template.Name.Symbol.Name) {
            _stack.Pop();
            if (_stack.Count == 0) return;
        }

    }

    private string Print() {
        var arr = _stack.ToArray();
        return string.Join(" -> ", arr.Reverse().Select(ar => ar.Name));
    }
    public bool Empty => _stack.Count == 0;
    public void StackTrace(TextWriter @out) {
        var arr = _stack.ToArray();
        foreach (var ar in arr) {
            @out.WriteLine(ar.Name);
        }
    }
    public ActivationStack Copy() {
        return new ActivationStack(new  Stack<ActivationRecord>(_stack.Reverse()));
    }
}

internal class ActivationRecord(ICallable callable, Continuation cont) {
    
    public ICallable Callable => callable;
    public string Name {
        get {
            if (callable is Procedure p) {
                return p.Template.Name.Symbol.Name;
            }
            if (callable is Primitive prim) {
                return prim.Name;
            }
            if (callable is SavedContinuation sc) {
                // TODO: we shouldn't really be here.
                return "#<continuation>";
            }
            if (callable is ClrPrimitive clrPrimitive) {
                return clrPrimitive.Delegate.Method.Name; // TODO : fully qualified name?
            }
            throw new Exception("Unknown callable type");
            
        }
    }
    public Continuation Cont {get;} = cont; // this is the continuation to the procedure call
                                            // TODO: it's not used for anything but it might be useful to make sure we popto the right place
                                            // in situations where there are multiple calls to same procedure in the activationStack
}
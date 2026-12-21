using Jig;
using Sys = System.Collections.Generic;
using Jig.Expansion;
namespace VM;

public static class Disassembler {

    public static string[] Disassemble(Template template) {
        Sys.List<string> literals = ["***LITERALS***"];
        literals.AddRange(template.Literals.Select((t, i) => $"{i:D5}\t{SchemeValue.PrintValue(t)}"));
        literals.Add("--------------------------");
        Sys.List<string> globals = ["***VARS***"];
        globals.AddRange(template.Vars.Select(p => $"\t{p.Symbol.Print()}"));
        globals.Add("--------------------------");
        Sys.List<string> instructions = [
            "***INSTRUCTIONS***",
            "ADDR\tOPCODE\tARG",
            "----\t------\t---"
        ];
        instructions.AddRange(template.Code.Select((t, n) => Decode(n, t, template.Literals, template.Vars)));
        instructions.Add("--------------------------");
        return literals.Concat(globals).Concat(instructions).ToArray();

    }
    
    public static string Decode(int lineNo, ulong instr, object[] literals, Parameter[] bindings) {
        OpCode opCode = (OpCode)(instr >> 56);
        ulong operand = instr & 0x00FFFFFFFFFFFFFF;
        int index = (int)(instr & 0x00000000FFFFFFFF);
        int depth = (int)(instr >> 32) & 0x00FFFFFF ;
        switch (opCode) {
            case OpCode.Push:
                return $"{lineNo:D3}\tPUSH";
            case OpCode.Pop:
                return $"{lineNo:D3}\tPOP";
            case OpCode.SPToFP:
                return $"{lineNo:D3}\tSP2FP";
            case OpCode.PopFP:
                return $"{lineNo:D3}\tPOPFP";
            case OpCode.PushFP:
                return $"{lineNo:D3}\tPUSHFP";
            case OpCode.CallDB:
                return $"{lineNo:D3}\tCALL";
            case OpCode.NewCall:
                return $"{lineNo:D3}\tCALL";
            case OpCode.Lit:
                return $"{lineNo:D3}\tLIT\t{operand:D3} ; {SchemeValue.PrintValue(literals[operand])}";
            case OpCode.PushContinuationForArg:
                return $"{lineNo:D3}\tCONTA\t{operand:D3}";
            case OpCode.PushContinuationForNonTailBody:
                return $"{lineNo:D3}\tCONTNT\t{operand:D3}";
            case OpCode.PushContinuationForBodyThunk:
                return $"{lineNo:D3}\tCONTBT\t{operand:D3}";
            case OpCode.PopContinuationDB:
                return $"{lineNo:D3}\tRET";
            case OpCode.Arg:
                return $"{lineNo:D3}\tARG\t{operand:D3}";
            case OpCode.SetArg:
                return $"{lineNo:D3}\tARG!\t{operand:D3}";
            // case OpCode.Bind:
            //     return $"{lineNo:D3}\tBIND\t{operand:D3}";
            // case OpCode.BindRest:
            //     return $"{lineNo:D3}\tBNDR\t{operand:D3}";
            case OpCode.Env:
                return $"{lineNo:D3}\tENVT";
            case OpCode.ExtendEnvironment:
                return $"{lineNo:D3}\tEXTN";
            case OpCode.Swap:
                return $"{lineNo:D3}\tSWAP";
            case OpCode.CheckArity:
                return $"{lineNo:D3}\tARITY";
            case OpCode.ArgsToList:
                return $"{lineNo:D3}\tXs2Ls";
            case OpCode.Lambda:
                return $"{lineNo:D3}\tLMBD";
            case OpCode.Var:
                return $"{lineNo:D3}\tVAR\t{operand:D3} ; {bindings[operand].Symbol.Print()}";
            case OpCode.SetVar:
                return $"{lineNo:D3}\tVAR!\t{operand:D3} ; {bindings[operand].Symbol.Print()}";
            case OpCode.IsCallable:
                return $"{lineNo:D3}\tCALLP";
            case OpCode.IsPrimitive:
                return $"{lineNo:D3}\tPRIMP";
            case OpCode.IsSavedContinuation:
                return $"{lineNo:D3}\tCONTP";
            case OpCode.ApplySavedContinuation:
                return $"{lineNo:D3}\tAPCONT";
            case OpCode.CallPrimitive:
                return $"{lineNo:D3}\tPRIM";
            case OpCode.Transfer:
                return $"{lineNo:D3}\tTX";
            case OpCode.BadCall:
                return $"{lineNo:D3}\tBADOP\t{operand:D3}";
            case OpCode.BadArgs:
                return $"{lineNo:D3}\tBADXs\t{operand:D3}";
            case OpCode.Jump:
                return $"{lineNo:D3}\tJMP\t{operand:D3}";
            case OpCode.JumpIfFalse:
                return $"{lineNo:D3}\tJIFF\t{operand:D3}";
            case OpCode.PopWinder:
                return $"{lineNo:D3}\tPOPW";
            case OpCode.PushWinder:
                return $"{lineNo:D3}\tPUSHW";
            default:
                return $"unhandled opcode: {opCode}";
        }
    }

}
using System;

namespace Test.VmStackMachine5000FFICheatcode;

public static class FFI
{
    private const byte OpPush = 0;
    private const byte OpAdd = 1;
    private const byte OpSub = 2;
    private const byte OpMul = 3;
    private const byte OpMod = 4;
    private const byte OpDup = 5;
    private const byte OpSwap = 6;
    private const byte OpLoad = 7;
    private const byte OpStore = 8;
    private const byte OpJnz = 9;
    private const byte OpHalt = 10;

    private readonly struct VmOp
    {
        public readonly byte Op;
        public readonly int Arg;

        public VmOp(byte op, int arg)
        {
            Op = op;
            Arg = arg;
        }
    }

    private static VmOp[] BuildProgram(int iters) => new VmOp[]
    {
        new VmOp(OpPush, iters), new VmOp(OpStore, 0),
        new VmOp(OpPush, 1), new VmOp(OpStore, 1),
        new VmOp(OpPush, 2), new VmOp(OpStore, 2),
        new VmOp(OpPush, 0), new VmOp(OpStore, 3),
        new VmOp(OpLoad, 1), new VmOp(OpLoad, 2), new VmOp(OpAdd, 0), new VmOp(OpMod, 1000003), new VmOp(OpDup, 0),
        new VmOp(OpLoad, 3), new VmOp(OpAdd, 0), new VmOp(OpMod, 1000003), new VmOp(OpStore, 3),
        new VmOp(OpLoad, 2), new VmOp(OpStore, 1),
        new VmOp(OpStore, 2),
        new VmOp(OpLoad, 1), new VmOp(OpLoad, 2), new VmOp(OpSwap, 0), new VmOp(OpSub, 0),
        new VmOp(OpPush, 1000003), new VmOp(OpAdd, 0), new VmOp(OpMod, 1000003),
        new VmOp(OpLoad, 3), new VmOp(OpAdd, 0), new VmOp(OpMod, 1000003), new VmOp(OpStore, 3),
        new VmOp(OpLoad, 0), new VmOp(OpPush, 1), new VmOp(OpSub, 0), new VmOp(OpDup, 0), new VmOp(OpStore, 0),
        new VmOp(OpJnz, 8),
        new VmOp(OpLoad, 3), new VmOp(OpHalt, 0)
    };

    public static Func<object, object> MakeAction(int size)
    {
        VmOp[] prog = BuildProgram(size);

        return countObj =>
        {
            int count = (int)countObj;
            if (count <= 0) return 0;

            Span<int> stack = stackalloc int[64];
            Span<int> regs = stackalloc int[8];
            int pc = 0;
            int sp = 0;
            int len = prog.Length;
            while (pc < len)
            {
                VmOp o = prog[pc];
                switch (o.Op)
                {
                    case OpHalt:
                        return sp > 0 ? stack[sp - 1] : regs[3];
                    case OpPush:
                        stack[sp++] = pc == 0 ? count : o.Arg;
                        pc++;
                        break;
                    case OpAdd:
                        stack[sp - 2] = unchecked(stack[sp - 2] + stack[sp - 1]);
                        sp--;
                        pc++;
                        break;
                    case OpSub:
                        stack[sp - 2] = unchecked(stack[sp - 2] - stack[sp - 1]);
                        sp--;
                        pc++;
                        break;
                    case OpMul:
                        stack[sp - 2] = unchecked(stack[sp - 2] * stack[sp - 1]);
                        sp--;
                        pc++;
                        break;
                    case OpMod:
                    {
                        int r = stack[sp - 1] % o.Arg;
                        stack[sp - 1] = r < 0 ? r + o.Arg : r;
                        pc++;
                        break;
                    }
                    case OpDup:
                        stack[sp] = stack[sp - 1];
                        sp++;
                        pc++;
                        break;
                    case OpSwap:
                    {
                        int tmp = stack[sp - 2];
                        stack[sp - 2] = stack[sp - 1];
                        stack[sp - 1] = tmp;
                        pc++;
                        break;
                    }
                    case OpLoad:
                        stack[sp++] = regs[o.Arg];
                        pc++;
                        break;
                    case OpStore:
                        regs[o.Arg] = stack[--sp];
                        pc++;
                        break;
                    case OpJnz:
                    {
                        int v = stack[--sp];
                        pc = v != 0 ? o.Arg : pc + 1;
                        break;
                    }
                    default:
                        pc++;
                        break;
                }
            }
            return regs[3];
        };
    }
}

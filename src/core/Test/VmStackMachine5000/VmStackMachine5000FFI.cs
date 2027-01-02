using System;

namespace Test.VmStackMachine5000FFI;

public static class FFI
{
    private abstract record Op;
    private sealed record PushOp(int Value) : Op;
    private sealed record AddOp : Op;
    private sealed record SubOp : Op;
    private sealed record MulOp : Op;
    private sealed record ModOp(int Divisor) : Op;
    private sealed record DupOp : Op;
    private sealed record SwapOp : Op;
    private sealed record LoadOp(int Reg) : Op;
    private sealed record StoreOp(int Reg) : Op;
    private sealed record JnzOp(int Target) : Op;
    private sealed record HaltOp : Op;

    private abstract record StackNode;
    private sealed record NilStack : StackNode;
    private sealed record ConsStack(int Value, StackNode Tail) : StackNode;

    private readonly record struct Regs(int R0, int R1, int R2, int R3, int R4, int R5, int R6, int R7)
    {
        public int Get(int idx) => idx switch
        {
            0 => R0,
            1 => R1,
            2 => R2,
            3 => R3,
            4 => R4,
            5 => R5,
            6 => R6,
            7 => R7,
            _ => 0
        };

        public Regs Set(int idx, int val) => idx switch
        {
            0 => this with { R0 = val },
            1 => this with { R1 = val },
            2 => this with { R2 = val },
            3 => this with { R3 = val },
            4 => this with { R4 = val },
            5 => this with { R5 = val },
            6 => this with { R6 = val },
            7 => this with { R7 = val },
            _ => this
        };
    }

    private readonly record struct VmState(int Pc, StackNode Stack, Regs Regs);

    private abstract record Step<S, R>;
    private sealed record LoopStep<S, R>(S Next) : Step<S, R>;
    private sealed record DoneStep<S, R>(R Result) : Step<S, R>;

    private static readonly StackNode EmptyStack = new NilStack();

    private static int PsMod(int a, int m)
    {
        int r = a % m;
        return r < 0 ? r + m : r;
    }

    private static (int Val, StackNode Tail) Pop(StackNode s) =>
        s is ConsStack c ? (c.Value, c.Tail) : (0, EmptyStack);

    private static int? Peek(StackNode s) =>
        s is ConsStack c ? c.Value : null;

    private static StackNode Push(int v, StackNode s) => new ConsStack(v, s);

    private static R TailRecM<S, R>(Func<S, Step<S, R>> f, S initial)
    {
        S state = initial;
        while (true)
        {
            Step<S, R> step = f(state);
            if (step is LoopStep<S, R> loop)
            {
                state = loop.Next;
            }
            else if (step is DoneStep<S, R> done)
            {
                return done.Result;
            }
        }
    }

    private static Op[] BuildProgram(int iters)
    {
        Op add = new AddOp();
        Op sub = new SubOp();
        Op dup = new DupOp();
        Op swap = new SwapOp();
        Op modP = new ModOp(1000003);
        return new Op[]
        {
            new PushOp(iters), new StoreOp(0),
            new PushOp(1), new StoreOp(1),
            new PushOp(2), new StoreOp(2),
            new PushOp(0), new StoreOp(3),
            new LoadOp(1), new LoadOp(2), add, modP, dup,
            new LoadOp(3), add, modP, new StoreOp(3),
            new LoadOp(2), new StoreOp(1),
            new StoreOp(2),
            new LoadOp(1), new LoadOp(2), swap, sub, new PushOp(1000003), add, modP,
            new LoadOp(3), add, modP, new StoreOp(3),
            new LoadOp(0), new PushOp(1), sub, dup, new StoreOp(0),
            new JnzOp(8),
            new LoadOp(3), new HaltOp()
        };
    }

    public static Func<object, object> MakeAction(int size)
    {
        Op[] prog = BuildProgram(size);

        return countObj =>
        {
            int count = (int)countObj;
            if (count <= 0) return 0;

            VmState init = new VmState(0, EmptyStack, default);
            return TailRecM<VmState, int>(st =>
            {
                if (st.Pc < 0 || st.Pc >= prog.Length)
                {
                    return new DoneStep<VmState, int>(st.Regs.R3);
                }
                Op op = prog[st.Pc];
                switch (op)
                {
                    case HaltOp:
                        return new DoneStep<VmState, int>(Peek(st.Stack) ?? st.Regs.R3);
                    case PushOp p:
                    {
                        int pv = st.Pc == 0 ? count : p.Value;
                        return new LoopStep<VmState, int>(new VmState(st.Pc + 1, Push(pv, st.Stack), st.Regs));
                    }
                    case AddOp:
                    {
                        (int b, StackNode s1) = Pop(st.Stack);
                        (int a, StackNode s2) = Pop(s1);
                        return new LoopStep<VmState, int>(new VmState(st.Pc + 1, Push(unchecked(a + b), s2), st.Regs));
                    }
                    case SubOp:
                    {
                        (int b, StackNode s1) = Pop(st.Stack);
                        (int a, StackNode s2) = Pop(s1);
                        return new LoopStep<VmState, int>(new VmState(st.Pc + 1, Push(unchecked(a - b), s2), st.Regs));
                    }
                    case MulOp:
                    {
                        (int b, StackNode s1) = Pop(st.Stack);
                        (int a, StackNode s2) = Pop(s1);
                        return new LoopStep<VmState, int>(new VmState(st.Pc + 1, Push(unchecked(a * b), s2), st.Regs));
                    }
                    case ModOp m:
                    {
                        (int a, StackNode s1) = Pop(st.Stack);
                        return new LoopStep<VmState, int>(new VmState(st.Pc + 1, Push(PsMod(a, m.Divisor), s1), st.Regs));
                    }
                    case DupOp:
                    {
                        int a = Peek(st.Stack) ?? 0;
                        return new LoopStep<VmState, int>(new VmState(st.Pc + 1, Push(a, st.Stack), st.Regs));
                    }
                    case SwapOp:
                    {
                        (int b, StackNode s1) = Pop(st.Stack);
                        (int a, StackNode s2) = Pop(s1);
                        return new LoopStep<VmState, int>(new VmState(st.Pc + 1, Push(a, Push(b, s2)), st.Regs));
                    }
                    case LoadOp l:
                    {
                        int v = st.Regs.Get(l.Reg);
                        return new LoopStep<VmState, int>(new VmState(st.Pc + 1, Push(v, st.Stack), st.Regs));
                    }
                    case StoreOp s:
                    {
                        (int v, StackNode s1) = Pop(st.Stack);
                        return new LoopStep<VmState, int>(new VmState(st.Pc + 1, s1, st.Regs.Set(s.Reg, v)));
                    }
                    case JnzOp j:
                    {
                        (int v, StackNode s1) = Pop(st.Stack);
                        int nextPc = v != 0 ? j.Target : st.Pc + 1;
                        return new LoopStep<VmState, int>(new VmState(nextPc, s1, st.Regs));
                    }
                    default:
                        return new DoneStep<VmState, int>(st.Regs.R3);
                }
            }, init);
        };
    }
}

using System;
using System.Linq;

namespace Test.DslFreeRun2000FFI;

public static class FFI
{
    private const int Mod = 1000003;

    private abstract record Cmd;
    private sealed record GetStateCmd(Func<int, Free> Cont) : Cmd;
    private sealed record PutStateCmd(int State, Free Next) : Cmd;
    private sealed record EmitValCmd(int Val, Free Next) : Cmd;

    private abstract record Free;
    private sealed record PureFree(int Value) : Free;
    private sealed record ImpureFree(Cmd Command) : Free;
    private sealed record BindFreeNode(Free Inner, Func<int, Free> Cont) : Free;

    private abstract record ContStack;
    private sealed record DoneK : ContStack;
    private sealed record PushK(Func<int, Free> Cont, ContStack Rest) : ContStack;

    private static readonly ContStack Done = new DoneK();
    private static readonly Free GetStateProg = new ImpureFree(new GetStateCmd(s => new PureFree(s)));

    private static Free BindFree(Free m, Func<int, Free> k) => new BindFreeNode(m, k);

    private static Free PutState(int s) => new ImpureFree(new PutStateCmd(s, new PureFree(s)));

    private static Free EmitVal(int v) => new ImpureFree(new EmitValCmd(v, new PureFree(v)));

    private static Free StepProgram(int x) =>
        BindFree(GetStateProg, s =>
        {
            int sNext = (s + x * 3 + 7) % Mod;
            return BindFree(PutState(sNext), _ =>
                (x % 4 == 0) ? EmitVal(sNext) : new PureFree(sNext));
        });

    private static Free BuildChain(int n) =>
        Enumerable.Range(0, n).Aggregate(
            (Free)new PureFree(0),
            (acc, i) => BindFree(acc, _ => StepProgram(i)));

    private static int RunFree(int st, int em, Free prog)
    {
        ContStack stk = Done;
        while (true)
        {
            switch (prog)
            {
                case PureFree p:
                    if (stk is PushK top)
                    {
                        prog = top.Cont(p.Value);
                        stk = top.Rest;
                    }
                    else
                    {
                        return (st * 7 + em) % Mod;
                    }
                    break;
                case BindFreeNode b:
                    stk = new PushK(b.Cont, stk);
                    prog = b.Inner;
                    break;
                case ImpureFree imp:
                    switch (imp.Command)
                    {
                        case GetStateCmd g:
                            prog = g.Cont(st);
                            break;
                        case PutStateCmd ps:
                            st = ps.State;
                            prog = ps.Next;
                            break;
                        case EmitValCmd ev:
                            em = (em * 31 + ev.Val) % Mod;
                            prog = ev.Next;
                            break;
                    }
                    break;
            }
        }
    }

    public static Func<object, object> MakeAction(int size)
    {
        return countObj =>
        {
            int n = (int)countObj;
            if (n < 0) n = 0;
            Free prog = BuildChain(n);
            return RunFree(17, 0, prog);
        };
    }
}

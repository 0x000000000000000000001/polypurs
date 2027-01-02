using System;
using System.Collections.Generic;
using System.Linq;

namespace Test.VmBrainfuckInterpFFI;

public static class FFI
{
    private const int Mod = 1000003;
    private const string BfSource =
        "+++++++++++++++++++++++++[>++++++++++++++++++++++++++++++++++++++++[>+++>+<<-]>.[->>+<<]<<-]>.";

    private abstract record Instr;
    private sealed record IncPtr : Instr;
    private sealed record DecPtr : Instr;
    private sealed record IncByte : Instr;
    private sealed record DecByte : Instr;
    private sealed record Emit : Instr;
    private sealed record JmpZ(int Target) : Instr;
    private sealed record JmpNZ(int Target) : Instr;

    private abstract record ListNode<T>;
    private sealed record Nil<T> : ListNode<T>;
    private sealed record Cons<T>(T Head, ListNode<T> Tail) : ListNode<T>;

    private readonly record struct Tape(ListNode<int> Left, int Focus, ListNode<int> Right);
    private readonly record struct VmState(int Pc, Tape Tape, int Acc);

    private abstract record Step<S, R>;
    private sealed record LoopStep<S, R>(S Next) : Step<S, R>;
    private sealed record DoneStep<S, R>(R Result) : Step<S, R>;

    private static readonly ListNode<int> EmptyInt = new Nil<int>();
    private static readonly Instr IncPtrInst = new IncPtr();
    private static readonly Instr DecPtrInst = new DecPtr();
    private static readonly Instr IncByteInst = new IncByte();
    private static readonly Instr DecByteInst = new DecByte();
    private static readonly Instr EmitInst = new Emit();

    private static (int Val, ListNode<int> Tail) PopList(ListNode<int> list) =>
        list is Cons<int> c ? (c.Head, c.Tail) : (0, EmptyInt);

    private static Tape MoveRight(Tape tape)
    {
        (int nextFocus, ListNode<int> nextRight) = PopList(tape.Right);
        return new Tape(new Cons<int>(tape.Focus, tape.Left), nextFocus, nextRight);
    }

    private static Tape MoveLeft(Tape tape)
    {
        (int nextFocus, ListNode<int> nextLeft) = PopList(tape.Left);
        return new Tape(nextLeft, nextFocus, new Cons<int>(tape.Focus, tape.Right));
    }

    private static Instr[] ParseBf(string src)
    {
        char[] tokens = src.Where(c => c is '>' or '<' or '+' or '-' or '.' or '[' or ']').ToArray();
        var pairs = new List<(int Open, int Close)>();
        ListNode<int> stk = EmptyInt;
        for (int pos = 0; pos < tokens.Length; pos++)
        {
            char c = tokens[pos];
            if (c == '[')
            {
                stk = new Cons<int>(pos, stk);
            }
            else if (c == ']' && stk is Cons<int> top)
            {
                pairs.Add((top.Head, pos));
                stk = top.Tail;
            }
        }

        int FindMatch(int pos, bool isOpen)
        {
            for (int i = 0; i < pairs.Count; i++)
            {
                if (isOpen && pairs[i].Open == pos) return pairs[i].Close;
                if (!isOpen && pairs[i].Close == pos) return pairs[i].Open;
            }
            return pos;
        }

        return tokens.Select((c, pos) => c switch
        {
            '>' => IncPtrInst,
            '<' => DecPtrInst,
            '+' => IncByteInst,
            '-' => DecByteInst,
            '.' => EmitInst,
            '[' => (Instr)new JmpZ(FindMatch(pos, true)),
            ']' => new JmpNZ(FindMatch(pos, false)),
            _ => EmitInst
        }).ToArray();
    }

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

    private static int ExecBf(Instr[] code)
    {
        VmState init = new VmState(0, new Tape(EmptyInt, 0, EmptyInt), 0);
        return TailRecM<VmState, int>(st =>
        {
            if (st.Pc < 0 || st.Pc >= code.Length)
            {
                return new DoneStep<VmState, int>(st.Acc);
            }
            return code[st.Pc] switch
            {
                IncPtr => new LoopStep<VmState, int>(new VmState(st.Pc + 1, MoveRight(st.Tape), st.Acc)),
                DecPtr => new LoopStep<VmState, int>(new VmState(st.Pc + 1, MoveLeft(st.Tape), st.Acc)),
                IncByte => new LoopStep<VmState, int>(
                    new VmState(st.Pc + 1, st.Tape with { Focus = (st.Tape.Focus + 1) & 255 }, st.Acc)),
                DecByte => new LoopStep<VmState, int>(
                    new VmState(st.Pc + 1, st.Tape with { Focus = (st.Tape.Focus + 255) & 255 }, st.Acc)),
                Emit => new LoopStep<VmState, int>(
                    new VmState(st.Pc + 1, st.Tape, (st.Acc * 31 + st.Tape.Focus) % Mod)),
                JmpZ j => new LoopStep<VmState, int>(
                    new VmState(st.Tape.Focus == 0 ? j.Target + 1 : st.Pc + 1, st.Tape, st.Acc)),
                JmpNZ j => new LoopStep<VmState, int>(
                    new VmState(st.Tape.Focus != 0 ? j.Target + 1 : st.Pc + 1, st.Tape, st.Acc)),
                _ => new DoneStep<VmState, int>(st.Acc)
            };
        }, init);
    }

    public static Func<object, object> MakeAction(int size)
    {
        string src = BfSource;

        return countObj =>
        {
            int count = (int)countObj;
            int k = count < 0 ? 0 : (count < src.Length ? count : src.Length);
            string slice = k == src.Length ? src : src.Substring(0, k);
            return ExecBf(ParseBf(slice));
        };
    }
}

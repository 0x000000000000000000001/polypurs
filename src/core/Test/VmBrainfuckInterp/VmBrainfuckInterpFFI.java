package ffi.Test.VmBrainfuckInterp;

import java.util.ArrayList;
import java.util.List;
import java.util.function.Function;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class VmBrainfuckInterpFFIFfi {
    private static final int MOD = 1_000_003;
    private static final String BF_SOURCE =
        "+++++++++++++++++++++++++[>++++++++++++++++++++++++++++++++++++++++[>+++>+<<-]>.[->>+<<]<<-]>.";

    private VmBrainfuckInterpFFIFfi() {}

    private sealed interface Instr permits IncPtr, DecPtr, IncByte, DecByte, Emit, JmpZ, JmpNZ {}

    private record IncPtr() implements Instr {}

    private record DecPtr() implements Instr {}

    private record IncByte() implements Instr {}

    private record DecByte() implements Instr {}

    private record Emit() implements Instr {}

    private record JmpZ(int target) implements Instr {}

    private record JmpNZ(int target) implements Instr {}

    private sealed interface IntList permits Nil, Cons {}

    private record Nil() implements IntList {}

    private record Cons(int head, IntList tail) implements IntList {}

    private record PopResult(int value, IntList rest) {}

    private record Tape(IntList left, int focus, IntList right) {}

    private record State(int pc, Tape tape, int acc) {}

    private sealed interface Step<S, R> permits Loop, Done {}

    private record Loop<S, R>(S state) implements Step<S, R> {}

    private record Done<S, R>(R result) implements Step<S, R> {}

    private record BracketPair(int openPos, int closePos) {}

    private static final Instr INC_PTR = new IncPtr();
    private static final Instr DEC_PTR = new DecPtr();
    private static final Instr INC_BYTE = new IncByte();
    private static final Instr DEC_BYTE = new DecByte();
    private static final Instr EMIT = new Emit();
    private static final IntList NIL = new Nil();

    private static PopResult popList(IntList list) {
        if (list instanceof Cons cons) {
            return new PopResult(cons.head(), cons.tail());
        }
        return new PopResult(0, NIL);
    }

    private static Tape moveRight(Tape tape) {
        PopResult next = popList(tape.right());
        return new Tape(new Cons(tape.focus(), tape.left()), next.value(), next.rest());
    }

    private static Tape moveLeft(Tape tape) {
        PopResult next = popList(tape.left());
        return new Tape(next.rest(), next.value(), new Cons(tape.focus(), tape.right()));
    }

    private static int findMatch(List<BracketPair> pairs, int pos, boolean isOpen) {
        for (BracketPair p : pairs) {
            if (isOpen && p.openPos() == pos) {
                return p.closePos();
            }
            if (!isOpen && p.closePos() == pos) {
                return p.openPos();
            }
        }
        return pos;
    }

    private static List<Instr> parseBf(String src) {
        List<Character> tokens = new ArrayList<>(src.length());
        for (int i = 0; i < src.length(); i++) {
            char c = src.charAt(i);
            if (c == '>' || c == '<' || c == '+' || c == '-' || c == '.' || c == '[' || c == ']') {
                tokens.add(c);
            }
        }
        IntList stk = NIL;
        List<BracketPair> pairs = new ArrayList<>();
        for (int pos = 0; pos < tokens.size(); pos++) {
            char c = tokens.get(pos);
            if (c == '[') {
                stk = new Cons(pos, stk);
            } else if (c == ']' && stk instanceof Cons cons) {
                pairs.add(new BracketPair(cons.head(), pos));
                stk = cons.tail();
            }
        }
        List<Instr> ops = new ArrayList<>(tokens.size());
        for (int pos = 0; pos < tokens.size(); pos++) {
            char c = tokens.get(pos);
            switch (c) {
                case '>' -> ops.add(INC_PTR);
                case '<' -> ops.add(DEC_PTR);
                case '+' -> ops.add(INC_BYTE);
                case '-' -> ops.add(DEC_BYTE);
                case '.' -> ops.add(EMIT);
                case '[' -> ops.add(new JmpZ(findMatch(pairs, pos, true)));
                case ']' -> ops.add(new JmpNZ(findMatch(pairs, pos, false)));
                default -> {}
            }
        }
        return List.copyOf(ops);
    }

    private static <S, R> R tailRecM(Function<S, Step<S, R>> f, S initial) {
        S state = initial;
        while (true) {
            Step<S, R> step = f.apply(state);
            if (step instanceof Done<S, R> done) {
                return done.result();
            }
            state = ((Loop<S, R>) step).state();
        }
    }

    private static int execBf(List<Instr> code) {
        int len = code.size();
        State init = new State(0, new Tape(NIL, 0, NIL), 0);
        return tailRecM(st -> {
            int pc = st.pc();
            if (pc < 0 || pc >= len) {
                return new Done<>(st.acc());
            }
            Instr instr = code.get(pc);
            Tape tape = st.tape();
            if (instr instanceof IncPtr) {
                return new Loop<>(new State(pc + 1, moveRight(tape), st.acc()));
            }
            if (instr instanceof DecPtr) {
                return new Loop<>(new State(pc + 1, moveLeft(tape), st.acc()));
            }
            if (instr instanceof IncByte) {
                Tape nextTape = new Tape(tape.left(), Math.floorMod(tape.focus() + 1, 256), tape.right());
                return new Loop<>(new State(pc + 1, nextTape, st.acc()));
            }
            if (instr instanceof DecByte) {
                Tape nextTape = new Tape(tape.left(), Math.floorMod(tape.focus() + 255, 256), tape.right());
                return new Loop<>(new State(pc + 1, nextTape, st.acc()));
            }
            if (instr instanceof Emit) {
                int nextAcc = Math.floorMod((long) st.acc() * 31 + tape.focus(), MOD);
                return new Loop<>(new State(pc + 1, tape, nextAcc));
            }
            if (instr instanceof JmpZ jmpZ) {
                int nextPc = tape.focus() == 0 ? jmpZ.target() + 1 : pc + 1;
                return new Loop<>(new State(nextPc, tape, st.acc()));
            }
            JmpNZ jmpNZ = (JmpNZ) instr;
            int nextPc = tape.focus() != 0 ? jmpNZ.target() + 1 : pc + 1;
            return new Loop<>(new State(nextPc, tape, st.acc()));
        }, init);
    }

    public static Function<Object, Object> makeAction(int size) {
        final String src = BF_SOURCE;
        return countObj -> {
            int count = (Integer) countObj;
            int k = Math.min(Math.max(0, count), src.length());
            return execBf(parseBf(src.substring(0, k)));
        };
    }
}

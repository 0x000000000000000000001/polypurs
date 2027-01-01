package ffi.Test.VmStackMachine5000;

import java.util.Arrays;
import java.util.List;
import java.util.function.Function;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class VmStackMachine5000FFIFfi {
    private static final int MOD = 1_000_003;

    private VmStackMachine5000FFIFfi() {}

    private sealed interface Op permits Push, Add, Sub, Mul, Mod, Dup, Swap, Load, Store, Jnz, Halt {}

    private record Push(int value) implements Op {}

    private record Add() implements Op {}

    private record Sub() implements Op {}

    private record Mul() implements Op {}

    private record Mod(int divisor) implements Op {}

    private record Dup() implements Op {}

    private record Swap() implements Op {}

    private record Load(int reg) implements Op {}

    private record Store(int reg) implements Op {}

    private record Jnz(int target) implements Op {}

    private record Halt() implements Op {}

    private sealed interface Stack permits SNil, SCons {}

    private record SNil() implements Stack {}

    private record SCons(int head, Stack tail) implements Stack {}

    private record PopResult(int value, Stack rest) {}

    private record VmState(int pc, Stack stack, int[] regs) {}

    private sealed interface Step<S, R> permits Loop, Done {}

    private record Loop<S, R>(S state) implements Step<S, R> {}

    private record Done<S, R>(R result) implements Step<S, R> {}

    private static final Op ADD = new Add();
    private static final Op SUB = new Sub();
    private static final Op DUP = new Dup();
    private static final Op SWAP = new Swap();
    private static final Op HALT = new Halt();
    private static final Stack SNIL = new SNil();

    private static List<Op> buildProgram(int iters) {
        return List.of(
            new Push(iters), new Store(0),
            new Push(1), new Store(1),
            new Push(2), new Store(2),
            new Push(0), new Store(3),
            // loop @ 8:
            new Load(1), new Load(2), ADD, new Mod(MOD), DUP,
            new Load(3), ADD, new Mod(MOD), new Store(3),
            new Load(2), new Store(1),
            new Store(2),
            new Load(1), new Load(2), SWAP, SUB, new Push(MOD), ADD, new Mod(MOD),
            new Load(3), ADD, new Mod(MOD), new Store(3),
            new Load(0), new Push(1), SUB, DUP, new Store(0),
            new Jnz(8),
            new Load(3), HALT
        );
    }

    private static PopResult pop(Stack stack) {
        if (stack instanceof SCons cons) {
            return new PopResult(cons.head(), cons.tail());
        }
        return new PopResult(0, SNIL);
    }

    private static int peekOr(Stack stack, int fallback) {
        if (stack instanceof SCons cons) {
            return cons.head();
        }
        return fallback;
    }

    private static int[] setReg(int[] regs, int idx, int val) {
        int[] next = Arrays.copyOf(regs, regs.length);
        if (idx >= 0 && idx < next.length) {
            next[idx] = val;
        }
        return next;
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

    private static int run(List<Op> prog, int count) {
        if (count <= 0) {
            return 0;
        }
        int len = prog.size();
        VmState init = new VmState(0, SNIL, new int[8]);
        return tailRecM(st -> {
            int pc = st.pc();
            if (pc < 0 || pc >= len) {
                return new Done<>(st.regs()[3]);
            }
            Op op = prog.get(pc);
            if (op instanceof Halt) {
                return new Done<>(peekOr(st.stack(), st.regs()[3]));
            }
            if (op instanceof Push push) {
                int pv = pc == 0 ? count : push.value();
                return new Loop<>(new VmState(pc + 1, new SCons(pv, st.stack()), st.regs()));
            }
            if (op instanceof Add) {
                PopResult b = pop(st.stack());
                PopResult a = pop(b.rest());
                return new Loop<>(new VmState(pc + 1, new SCons(a.value() + b.value(), a.rest()), st.regs()));
            }
            if (op instanceof Sub) {
                PopResult b = pop(st.stack());
                PopResult a = pop(b.rest());
                return new Loop<>(new VmState(pc + 1, new SCons(a.value() - b.value(), a.rest()), st.regs()));
            }
            if (op instanceof Mul) {
                PopResult b = pop(st.stack());
                PopResult a = pop(b.rest());
                return new Loop<>(new VmState(pc + 1, new SCons(a.value() * b.value(), a.rest()), st.regs()));
            }
            if (op instanceof Mod modOp) {
                PopResult a = pop(st.stack());
                int r = Math.floorMod(a.value(), modOp.divisor());
                return new Loop<>(new VmState(pc + 1, new SCons(r, a.rest()), st.regs()));
            }
            if (op instanceof Dup) {
                int a = peekOr(st.stack(), 0);
                return new Loop<>(new VmState(pc + 1, new SCons(a, st.stack()), st.regs()));
            }
            if (op instanceof Swap) {
                PopResult b = pop(st.stack());
                PopResult a = pop(b.rest());
                return new Loop<>(new VmState(pc + 1, new SCons(a.value(), new SCons(b.value(), a.rest())), st.regs()));
            }
            if (op instanceof Load load) {
                int r = load.reg();
                int v = r >= 0 && r < st.regs().length ? st.regs()[r] : 0;
                return new Loop<>(new VmState(pc + 1, new SCons(v, st.stack()), st.regs()));
            }
            if (op instanceof Store store) {
                PopResult v = pop(st.stack());
                return new Loop<>(new VmState(pc + 1, v.rest(), setReg(st.regs(), store.reg(), v.value())));
            }
            Jnz jnz = (Jnz) op;
            PopResult v = pop(st.stack());
            int nextPc = v.value() != 0 ? jnz.target() : pc + 1;
            return new Loop<>(new VmState(nextPc, v.rest(), st.regs()));
        }, init);
    }

    public static Function<Object, Object> makeAction(int size) {
        final List<Op> prog = buildProgram(size);
        return countObj -> {
            int count = (Integer) countObj;
            return run(prog, count);
        };
    }
}

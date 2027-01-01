package ffi.Test.VmStackMachine5000;

import java.util.function.Function;

// Imperative native Java implementation; immutable fixtures are prepared once in makeAction.
public final class VmStackMachine5000FFICheatcodeFfi {
    private static final int MOD = 1_000_003;
    private static final byte VM_PUSH = 0;
    private static final byte VM_ADD = 1;
    private static final byte VM_SUB = 2;
    private static final byte VM_MUL = 3;
    private static final byte VM_MOD = 4;
    private static final byte VM_DUP = 5;
    private static final byte VM_SWAP = 6;
    private static final byte VM_LOAD = 7;
    private static final byte VM_STORE = 8;
    private static final byte VM_JNZ = 9;
    private static final byte VM_HALT = 10;

    private VmStackMachine5000FFICheatcodeFfi() {}

    private static final class Program {
        final byte[] ops;
        final int[] args;

        Program(byte[] ops, int[] args) {
            this.ops = ops;
            this.args = args;
        }
    }

    private static Program buildProgram(int iters) {
        byte[] ops = new byte[] {
            VM_PUSH, VM_STORE,
            VM_PUSH, VM_STORE,
            VM_PUSH, VM_STORE,
            VM_PUSH, VM_STORE,
            VM_LOAD, VM_LOAD, VM_ADD, VM_MOD, VM_DUP,
            VM_LOAD, VM_ADD, VM_MOD, VM_STORE,
            VM_LOAD, VM_STORE,
            VM_STORE,
            VM_LOAD, VM_LOAD, VM_SWAP, VM_SUB, VM_PUSH, VM_ADD, VM_MOD,
            VM_LOAD, VM_ADD, VM_MOD, VM_STORE,
            VM_LOAD, VM_PUSH, VM_SUB, VM_DUP, VM_STORE,
            VM_JNZ,
            VM_LOAD, VM_HALT
        };
        int[] args = new int[] {
            iters, 0,
            1, 1,
            2, 2,
            0, 3,
            1, 2, 0, MOD, 0,
            3, 0, MOD, 3,
            2, 1,
            2,
            1, 2, 0, 0, MOD, 0, MOD,
            3, 0, MOD, 3,
            0, 1, 0, 0, 0,
            8,
            3, 0
        };
        return new Program(ops, args);
    }

    public static Function<Object, Object> makeAction(int size) {
        final Program prog = buildProgram(size);
        final byte[] ops = prog.ops;
        final int[] args = prog.args;
        final int len = ops.length;
        return countObj -> {
            int count = (Integer) countObj;
            if (count <= 0) {
                return 0;
            }
            int[] stack = new int[64];
            int[] regs = new int[8];
            int pc = 0;
            int sp = 0;
            while (pc < len) {
                switch (ops[pc]) {
                    case VM_HALT -> {
                        return sp > 0 ? stack[sp - 1] : regs[3];
                    }
                    case VM_PUSH -> {
                        stack[sp++] = pc == 0 ? count : args[pc];
                        pc++;
                    }
                    case VM_ADD -> {
                        stack[sp - 2] = stack[sp - 2] + stack[sp - 1];
                        sp--;
                        pc++;
                    }
                    case VM_SUB -> {
                        stack[sp - 2] = stack[sp - 2] - stack[sp - 1];
                        sp--;
                        pc++;
                    }
                    case VM_MUL -> {
                        stack[sp - 2] = stack[sp - 2] * stack[sp - 1];
                        sp--;
                        pc++;
                    }
                    case VM_MOD -> {
                        int m = args[pc];
                        int r = stack[sp - 1] % m;
                        stack[sp - 1] = r < 0 ? r + m : r;
                        pc++;
                    }
                    case VM_DUP -> {
                        stack[sp] = stack[sp - 1];
                        sp++;
                        pc++;
                    }
                    case VM_SWAP -> {
                        int tmp = stack[sp - 2];
                        stack[sp - 2] = stack[sp - 1];
                        stack[sp - 1] = tmp;
                        pc++;
                    }
                    case VM_LOAD -> {
                        stack[sp++] = regs[args[pc]];
                        pc++;
                    }
                    case VM_STORE -> {
                        regs[args[pc]] = stack[--sp];
                        pc++;
                    }
                    case VM_JNZ -> {
                        int v = stack[--sp];
                        pc = v != 0 ? args[pc] : pc + 1;
                    }
                    default -> pc++;
                }
            }
            return regs[3];
        };
    }
}

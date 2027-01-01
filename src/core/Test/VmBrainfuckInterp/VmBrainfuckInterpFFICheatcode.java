package ffi.Test.VmBrainfuckInterp;

import java.nio.charset.StandardCharsets;
import java.util.function.Function;

// Imperative native Java implementation; immutable fixtures are prepared once in makeAction.
public final class VmBrainfuckInterpFFICheatcodeFfi {
    private static final int MOD = 1_000_003;
    private static final String BF_SOURCE =
        "+++++++++++++++++++++++++[>++++++++++++++++++++++++++++++++++++++++[>+++>+<<-]>.[->>+<<]<<-]>.";

    private VmBrainfuckInterpFFICheatcodeFfi() {}

    private static int runOnce(byte[] src, int len) {
        byte[] ops = new byte[Math.max(256, len)];
        int[] jmp = new int[ops.length];
        int[] stk = new int[Math.max(64, len)];
        int sp = 0;
        int nops = 0;
        for (int i = 0; i < len; i++) {
            byte c = src[i];
            switch (c) {
                case '>', '<', '+', '-', '.' -> ops[nops++] = c;
                case '[' -> {
                    stk[sp++] = nops;
                    ops[nops++] = '[';
                }
                case ']' -> {
                    if (sp > 0) {
                        int openPos = stk[--sp];
                        jmp[openPos] = nops;
                        jmp[nops] = openPos;
                        ops[nops++] = ']';
                    }
                }
                default -> {}
            }
        }
        int[] tape = new int[256];
        int pc = 0;
        int dp = 0;
        long acc = 0;
        while (pc < nops) {
            switch (ops[pc]) {
                case '>' -> {
                    dp++;
                    pc++;
                }
                case '<' -> {
                    dp--;
                    pc++;
                }
                case '+' -> {
                    tape[dp] = (tape[dp] + 1) & 255;
                    pc++;
                }
                case '-' -> {
                    tape[dp] = (tape[dp] + 255) & 255;
                    pc++;
                }
                case '.' -> {
                    acc = (acc * 31 + tape[dp]) % MOD;
                    pc++;
                }
                case '[' -> pc = tape[dp] == 0 ? jmp[pc] + 1 : pc + 1;
                case ']' -> pc = tape[dp] != 0 ? jmp[pc] + 1 : pc + 1;
                default -> pc++;
            }
        }
        return (int) acc;
    }

    public static Function<Object, Object> makeAction(int size) {
        final byte[] src = BF_SOURCE.getBytes(StandardCharsets.US_ASCII);
        return countObj -> {
            int count = (Integer) countObj;
            int k = Math.min(Math.max(0, count), src.length);
            return runOnce(src, k);
        };
    }
}

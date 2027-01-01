package ffi.Test.ArrayNub1000;

import java.util.function.Function;

// Imperative native Java implementation (open-addressing int hash set); fixtures prepared once.
public final class ArrayNub1000FFICheatcodeFfi {
    private ArrayNub1000FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final int[] input = new int[n];
        for (int i = 0; i < n; i++) {
            input[i] = (i * 37 + 13) % 251;
        }
        return arg -> {
            int count = ((Integer) arg).intValue();
            int cap = 16;
            while (cap < count * 2) {
                cap <<= 1;
            }
            int mask = cap - 1;
            int[] table = new int[cap];
            boolean[] used = new boolean[cap];
            int[] out = new int[count];
            int outLen = 0;
            for (int i = 0; i < count; i++) {
                int v = input[i];
                int slot = (v * 0x9E3779B9) & mask;
                boolean found = false;
                while (used[slot]) {
                    if (table[slot] == v) {
                        found = true;
                        break;
                    }
                    slot = (slot + 1) & mask;
                }
                if (!found) {
                    used[slot] = true;
                    table[slot] = v;
                    out[outLen++] = v;
                }
            }
            int total = 0;
            for (int i = 0; i < outLen; i++) {
                total += (1 + (i & 1)) * out[i];
            }
            return total;
        };
    }
}

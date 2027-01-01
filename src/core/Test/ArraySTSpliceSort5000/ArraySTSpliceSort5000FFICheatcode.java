package ffi.Test.ArraySTSpliceSort5000;

import java.util.Arrays;
import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class ArraySTSpliceSort5000FFICheatcodeFfi {
    private ArraySTSpliceSort5000FFICheatcodeFfi() {}

    private static final class IntBuf {
        int[] data;
        int len;

        IntBuf(int[] src, int count) {
            this.data = new int[count + 64];
            System.arraycopy(src, 0, this.data, 0, count);
            this.len = count;
        }

        void splice(int start, int del, int... ins) {
            int n = len;
            int s = start;
            if (s < 0) {
                s += n;
                if (s < 0) {
                    s = 0;
                }
            } else if (s > n) {
                s = n;
            }
            int d = del;
            if (d < 0) {
                d = 0;
            } else if (d > n - s) {
                d = n - s;
            }
            int insLen = ins.length;
            int newLen = n - d + insLen;
            if (newLen > data.length) {
                data = Arrays.copyOf(data, Math.max(newLen, data.length * 2));
            }
            int tailCount = n - (s + d);
            if (tailCount > 0 && insLen != d) {
                System.arraycopy(data, s + d, data, s + insLen, tailCount);
            }
            System.arraycopy(ins, 0, data, s, insLen);
            len = newLen;
        }

        void push(int v) {
            if (len >= data.length) {
                data = Arrays.copyOf(data, data.length * 2);
            }
            data[len++] = v;
        }
    }

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final int[] xs = new int[n];
        for (int i = 0; i < n; i++) {
            xs[i] = (i * 79 + 17) % 5000;
        }
        return arg -> {
            int count = ((Integer) arg).intValue();
            IntBuf st = new IntBuf(xs, count);
            for (int i = 0; i < 50; i++) {
                int idx = i * 50;
                st.splice(idx, 2, idx + 1, idx + 2, idx + 3);
            }
            st.splice(-5, 2, 999, 998);
            st.splice(999999, 5, 777);
            for (int i = 0; i < 500; i++) {
                st.data[i * 7] = (i * 53 + 11) % 1000;
            }
            st.push(42);
            Arrays.sort(st.data, 0, st.len);
            int acc = 0;
            for (int i = 0; i < st.len; i++) {
                acc = (acc * 3 + st.data[i]) % 1000003;
            }
            return acc;
        };
    }
}

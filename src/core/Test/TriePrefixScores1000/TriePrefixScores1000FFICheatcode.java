package ffi.Test.TriePrefixScores1000;

import java.util.Arrays;
import java.util.function.Function;

// Imperative native Java implementation; immutable fixtures are prepared once in makeAction.
public final class TriePrefixScores1000FFICheatcodeFfi {
    private static final long MOD = 1_000_003L;

    private TriePrefixScores1000FFICheatcodeFfi() {}

    private static final class Words {
        final byte[] data;
        final byte[] lens;

        Words(byte[] data, byte[] lens) {
            this.data = data;
            this.lens = lens;
        }
    }

    private static Words buildWords(int n) {
        byte[] data = new byte[n * 8];
        byte[] lens = new byte[n];
        for (int i = 0; i < n; i++) {
            int len = 4 + (i % 5);
            int base = i * 8;
            for (int j = 0; j < len; j++) {
                data[base + j] = (byte) ((i * (j + 3) + j * 5 + 1) % 8);
            }
            lens[i] = (byte) len;
        }
        return new Words(data, lens);
    }

    private static int run(Words words, int count) {
        int n = Math.min(Math.max(0, count), words.lens.length);
        int cap = Math.max(n * 4, 16);
        int[] children = new int[cap * 8];
        int[] counts = new int[cap];
        Arrays.fill(children, 0, 8, -1);
        int nodes = 1;

        byte[] data = words.data;
        byte[] lens = words.lens;
        for (int i = 0; i < n; i++) {
            int len = lens[i] & 0xff;
            int base = i * 8;
            int node = 0;
            for (int j = 0; j < len; j++) {
                int ch = data[base + j] & 0xff;
                int slot = (node << 3) + ch;
                int nxt = children[slot];
                if (nxt == -1) {
                    if (nodes >= cap) {
                        int newCap = cap * 2;
                        children = Arrays.copyOf(children, newCap * 8);
                        counts = Arrays.copyOf(counts, newCap);
                        cap = newCap;
                    }
                    int allocated = nodes++;
                    children[slot] = allocated;
                    int newBase = allocated << 3;
                    for (int c = 0; c < 8; c++) {
                        children[newBase + c] = -1;
                    }
                    counts[allocated] = 1;
                    node = allocated;
                } else {
                    counts[nxt]++;
                    node = nxt;
                }
            }
        }

        long acc = 0L;
        for (int i = 0; i < n; i++) {
            int len = lens[i] & 0xff;
            int base = i * 8;
            int node = 0;
            long s = 0L;
            for (int j = 0; j < len; j++) {
                int nxt = children[(node << 3) + (data[base + j] & 0xff)];
                if (nxt == -1) {
                    break;
                }
                s += counts[nxt];
                node = nxt;
            }
            acc = (acc * 7L + s) % MOD;
        }
        return (int) acc;
    }

    public static Function<Object, Object> makeAction(int size) {
        final Words words = buildWords(Math.max(0, size));
        return countObj -> {
            int count = (Integer) countObj;
            return run(words, count);
        };
    }
}

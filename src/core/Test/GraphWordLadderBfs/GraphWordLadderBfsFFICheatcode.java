package ffi.Test.GraphWordLadderBfs;

import java.util.Arrays;
import java.util.function.Function;

// Imperative native Java implementation; immutable fixtures are prepared once in makeAction.
public final class GraphWordLadderBfsFFICheatcodeFfi {
    private static final long MOD = 1_000_003L;
    private static final byte[] ALPHABET = {'a', 'b', 'c', 'd'};

    private GraphWordLadderBfsFFICheatcodeFfi() {}

    private static int[] buildVocab() {
        int[] tmp = new int[256];
        int n = 0;
        for (int i = 0; i < 256; i++) {
            if ((i * 7 + 3) % 10 < 7 || i == 0 || i == 255) {
                int b0 = ALPHABET[(i / 64) & 3] & 0xff;
                int b1 = ALPHABET[(i / 16) & 3] & 0xff;
                int b2 = ALPHABET[(i / 4) & 3] & 0xff;
                int b3 = ALPHABET[i & 3] & 0xff;
                tmp[n++] = (b0 << 24) | (b1 << 16) | (b2 << 8) | b3;
            }
        }
        return Arrays.copyOf(tmp, n);
    }

    private static int hashWord(int w) {
        int h = 0x811c9dc5;
        h = (h ^ ((w >>> 24) & 0xff)) * 16777619;
        h = (h ^ ((w >>> 16) & 0xff)) * 16777619;
        h = (h ^ ((w >>> 8) & 0xff)) * 16777619;
        h = (h ^ (w & 0xff)) * 16777619;
        return h;
    }

    private static int run(int[] words, int count) {
        int nw = count > 0 ? Math.min(count, words.length) : words.length;
        int[] htIdx = new int[512];
        Arrays.fill(htIdx, -1);
        int[] dist = new int[256];
        Arrays.fill(dist, -1);

        for (int i = 0; i < nw; i++) {
            int slot = hashWord(words[i]) & 511;
            while (htIdx[slot] != -1) {
                slot = (slot + 1) & 511;
            }
            htIdx[slot] = i;
        }

        int[] q = new int[256];
        int qh = 0;
        int qt = 0;
        dist[0] = 0;
        q[qt++] = 0;

        while (qh < qt) {
            int u = q[qh++];
            int base = words[u];
            int nextD = dist[u] + 1;
            for (int pos = 0; pos < 4; pos++) {
                int shift = (3 - pos) * 8;
                int orig = (base >>> shift) & 0xff;
                int cleared = base & ~(0xff << shift);
                for (int a = 0; a < 4; a++) {
                    int ch = ALPHABET[a] & 0xff;
                    if (ch == orig) {
                        continue;
                    }
                    int cand = cleared | (ch << shift);
                    int slot = hashWord(cand) & 511;
                    while (htIdx[slot] != -1) {
                        int v = htIdx[slot];
                        if (words[v] == cand) {
                            if (dist[v] < 0) {
                                dist[v] = nextD;
                                q[qt++] = v;
                            }
                            break;
                        }
                        slot = (slot + 1) & 511;
                    }
                }
            }
        }

        long total = 0L;
        for (int i = 0; i < nw; i++) {
            int d = dist[i];
            if (d >= 0) {
                total = (total * 31L + d + 1L) % MOD;
            }
        }
        return (int) total;
    }

    public static Function<Object, Object> makeAction(int size) {
        final int[] words = buildVocab();
        return countObj -> {
            int count = (Integer) countObj;
            return run(words, count);
        };
    }
}

package ffi.Test.BitsBloomFilter5000;

import java.util.function.Function;

// Imperative native Java implementation; immutable fixtures are prepared once in makeAction.
public final class BitsBloomFilter5000FFICheatcodeFfi {
    private BitsBloomFilter5000FFICheatcodeFfi() {}

    private static int bfH1(int x) {
        return ((x * 26543 + 17) ^ (x >>> 4)) & 16383;
    }

    private static int bfH2(int x) {
        return ((x * 15973 + 97) ^ (x >>> 6)) & 16383;
    }

    private static int bfH3(int x) {
        return ((x * 31337 + 53) ^ (x >>> 3)) & 16383;
    }

    private static int run(int n) {
        int count = Math.max(0, n);
        int[] words = new int[1024];
        for (int i = 0; i < count; i++) {
            int k = i * 2;
            int p1 = bfH1(k);
            int p2 = bfH2(k);
            int p3 = bfH3(k);
            words[p1 >>> 4] |= 1 << (p1 & 15);
            words[p2 >>> 4] |= 1 << (p2 & 15);
            words[p3 >>> 4] |= 1 << (p3 & 15);
        }
        int hits = 0;
        int limit = count * 2;
        for (int i = 0; i < limit; i++) {
            int p1 = bfH1(i);
            if ((words[p1 >>> 4] & (1 << (p1 & 15))) == 0) {
                continue;
            }
            int p2 = bfH2(i);
            if ((words[p2 >>> 4] & (1 << (p2 & 15))) == 0) {
                continue;
            }
            int p3 = bfH3(i);
            if ((words[p3 >>> 4] & (1 << (p3 & 15))) != 0) {
                hits++;
            }
        }
        return hits;
    }

    public static Function<Object, Object> makeAction(int size) {
        return countObj -> {
            int count = (Integer) countObj;
            return run(count);
        };
    }
}

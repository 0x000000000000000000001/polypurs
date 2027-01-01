package ffi.Test.TextLz77Rle1000;

import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class TextLz77Rle1000FFICheatcodeFfi {
    private TextLz77Rle1000FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final int[] input = new int[n];
        for (int i = 0; i < n; i++) {
            int blk = i % 32;
            input[i] = (blk < 16) ? (65 + (blk % 6)) : (65 + ((i * 7 + blk) % 12));
        }
        return arg -> {
            int count = ((Integer) arg).intValue();
            int k = Math.min(Math.max(0, count), n);
            boolean[] isMatch = new boolean[k];
            short[] tokA = new short[k];
            short[] tokB = new short[k];
            int tokCount = 0;
            int pos = 0;

            while (pos < k) {
                int start = pos > 64 ? pos - 64 : 0;
                int bestDist = 0;
                int bestLen = 0;
                for (int cur = start; cur < pos; cur++) {
                    int l = 0;
                    while (l < 18 && pos + l < k && input[cur + l] == input[pos + l]) {
                        l++;
                    }
                    if (l > bestLen) {
                        bestLen = l;
                        bestDist = pos - cur;
                    }
                }
                if (bestLen >= 3) {
                    isMatch[tokCount] = true;
                    tokA[tokCount] = (short) bestDist;
                    tokB[tokCount] = (short) bestLen;
                    tokCount++;
                    pos += bestLen;
                } else {
                    isMatch[tokCount] = false;
                    tokA[tokCount] = (short) input[pos];
                    tokB[tokCount] = 0;
                    tokCount++;
                    pos++;
                }
            }

            int[] out = new int[k];
            int outLen = 0;
            for (int i = 0; i < tokCount; i++) {
                if (!isMatch[i]) {
                    out[outLen++] = tokA[i];
                } else {
                    int dist = tokA[i];
                    int len = tokB[i];
                    for (int j = 0; j < len; j++) {
                        int v = out[outLen - dist];
                        out[outLen++] = v;
                    }
                }
            }

            long ck = 0L;
            for (int i = 0; i < outLen; i++) {
                ck = (ck * 31L + out[i]) % 1_000_003L;
            }
            return (int) (((long) tokCount * 17L + ck) % 1_000_003L);
        };
    }
}

package ffi.Test.ArrayConcat100x100;

import java.util.function.Function;

public final class ArrayConcat100x100FFICheatcodeFfi {
    private ArrayConcat100x100FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final int outer = Math.max(0, size);
        final int inner = 100;
        final int[][] chunks = new int[outer][inner];
        for (int i = 0; i < outer; i++) {
            int base = i * inner + 1;
            for (int j = 0; j < inner; j++) {
                chunks[i][j] = base + j;
            }
        }
        return countObj -> {
            int count = Math.min(Math.max(0, ((Number) countObj).intValue()), chunks.length);
            int totalLen = 0;
            for (int i = 0; i < count; i++) totalLen += chunks[i].length;
            int[] flat = new int[totalLen];
            int pos = 0;
            for (int i = 0; i < count; i++) {
                int[] ch = chunks[i];
                System.arraycopy(ch, 0, flat, pos, ch.length);
                pos += ch.length;
            }
            int total = 0;
            for (int i = 0; i < flat.length; i++) {
                total += (1 + (i & 1)) * flat[i];
            }
            return total;
        };
    }
}

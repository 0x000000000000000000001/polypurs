package ffi.Test.ArrayOps;

import java.util.Arrays;

public final class ArrayOpsFFIFfi {
    private ArrayOpsFFIFfi() {}

    private static Integer[] rangeFromOne(int end) {
        int size = Math.toIntExact(Math.abs((long) end - 1) + 1);
        Integer[] result = new Integer[size];
        int direction = end >= 1 ? 1 : -1;
        for (int i = 0; i < size; i++) result[i] = 1 + direction * i;
        return result;
    }

    public static int runArrayOpsFFI(int end) {
        Integer[] values = rangeFromOne(end);
        Integer[] evens = Arrays.stream(values).filter(value -> value % 2 == 0).toArray(Integer[]::new);
        return Arrays.stream(evens).reduce(0, Integer::sum);
    }
}

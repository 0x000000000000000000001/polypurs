package ffi.Test.RecordSetSmall1000;

import java.util.function.Function;

public final class RecordSetSmall1000FFIFfi {
    private RecordSetSmall1000FFIFfi() {}

    private record Small(int a, int b) {}

    private static int sumSmall(Small r) {
        return r.a() + r.b();
    }

    private static Small updateSmall(int count, Small r) {
        Small result = r;
        for (int i = 0; i < count; i++) {
            result = new Small(result.a(), result.b() + 1);
        }
        return result;
    }

    public static Function<Object, Object> makeAction(int size) {
        final Small input = new Small(1, 2);
        return countObj -> {
            int count = Math.max(0, ((Number) countObj).intValue());
            Small result = updateSmall(count, input);
            return sumSmall(result) + sumSmall(input);
        };
    }
}

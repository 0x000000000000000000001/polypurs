package ffi.Test.RecordSetSmall1000;

import java.util.function.Function;

public final class RecordSetSmall1000FFICheatcodeFfi {
    private RecordSetSmall1000FFICheatcodeFfi() {}

    private static final class Small {
        int a;
        int b;

        Small(int a, int b) {
            this.a = a;
            this.b = b;
        }

        Small copy() {
            return new Small(a, b);
        }
    }

    private static int sumSmall(Small r) {
        return r.a + r.b;
    }

    public static Function<Object, Object> makeAction(int size) {
        final Small input = new Small(1, 2);
        return countObj -> {
            int count = Math.max(0, ((Number) countObj).intValue());
            Small result = input.copy();
            for (int i = 0; i < count; i++) result.b++;
            return sumSmall(result) + sumSmall(input);
        };
    }
}

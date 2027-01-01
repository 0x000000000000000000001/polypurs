package ffi.Test.PureMutualRec1000;

import java.util.function.Function;

public final class PureMutualRec1000FFICheatcodeFfi {
    private PureMutualRec1000FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        return countObj -> {
            int count = Math.max(0, ((Number) countObj).intValue());
            int total = 0;
            for (int r = 10; r > 0; r--) {
                int acc = r;
                int state = 0;
                for (int n = count; n > 0; n--) {
                    if (state == 0) {
                        acc = (acc + n) % 1000003;
                        state = 1;
                    } else if (state == 1) {
                        acc = (acc + n * 2 + 1) % 1000003;
                        state = 2;
                    } else {
                        acc = (acc + (n % 17) + 3) % 1000003;
                        state = 0;
                    }
                }
                total += acc;
            }
            return total;
        };
    }
}

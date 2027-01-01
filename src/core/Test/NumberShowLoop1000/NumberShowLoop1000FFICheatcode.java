package ffi.Test.NumberShowLoop1000;

import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class NumberShowLoop1000FFICheatcodeFfi {
    private NumberShowLoop1000FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final double[] nums = new double[n];
        for (int i = 0; i < n; i++) {
            int r = i & 3;
            if (r == 0) {
                nums[i] = (i % 97) + 0.25;
            } else if (r == 1) {
                nums[i] = -((i % 53) + 1 + 0.5);
            } else if (r == 2) {
                nums[i] = (i % 89) + 1;
            } else {
                nums[i] = (i % 41) + 0.75;
            }
        }
        return arg -> {
            int count = ((Integer) arg).intValue();
            int acc = 0;
            for (int i = 0; i < count; i++) {
                String s = Double.toString(nums[i]);
                acc += s.length();
            }
            return acc;
        };
    }
}

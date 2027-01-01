package ffi.Test.EffectRefWrite10000;

import java.util.function.Function;

public final class EffectRefWrite10000FFICheatcodeFfi {
    private EffectRefWrite10000FFICheatcodeFfi() {}

    private static final class IntRef {
        int value;
    }

    public static Function<Object, Object> makeAction(int size) {
        return countObj -> {
            int count = Math.max(0, ((Number) countObj).intValue());
            IntRef ref = new IntRef();
            for (int i = 1; i <= count; i++) ref.value = i;
            return ref.value;
        };
    }
}

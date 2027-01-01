package ffi.Test.EffectRefModify10000;

import java.util.function.Function;

public final class EffectRefModify10000FFICheatcodeFfi {
    private EffectRefModify10000FFICheatcodeFfi() {}

    private static final class IntRef {
        int value;
    }

    public static Function<Object, Object> makeAction(int size) {
        return countObj -> {
            int count = Math.max(0, ((Number) countObj).intValue());
            IntRef ref = new IntRef();
            for (int i = 0; i < count; i++) ref.value++;
            return ref.value;
        };
    }
}

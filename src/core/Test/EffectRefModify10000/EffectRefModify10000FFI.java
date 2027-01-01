package ffi.Test.EffectRefModify10000;

import java.util.function.Function;
import java.util.function.UnaryOperator;

public final class EffectRefModify10000FFIFfi {
    private EffectRefModify10000FFIFfi() {}

    private static final class Ref<A> {
        A value;

        Ref(A value) {
            this.value = value;
        }
    }

    private static <A> Ref<A> newRef(A initial) {
        return new Ref<>(initial);
    }

    private static <A> void modifyRef(UnaryOperator<A> update, Ref<A> ref) {
        ref.value = update.apply(ref.value);
    }

    private static <A> A readRef(Ref<A> ref) {
        return ref.value;
    }

    public static Function<Object, Object> makeAction(int size) {
        return countObj -> {
            int count = Math.max(0, ((Number) countObj).intValue());
            Ref<Integer> ref = newRef(0);
            for (int i = 0; i < count; i++) {
                modifyRef(value -> value + 1, ref);
            }
            return readRef(ref);
        };
    }
}

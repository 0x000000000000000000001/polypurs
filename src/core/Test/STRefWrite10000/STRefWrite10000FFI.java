package ffi.Test.STRefWrite10000;

import java.util.function.Function;

public final class STRefWrite10000FFIFfi {
    private STRefWrite10000FFIFfi() {}

    private static final class Ref<A> {
        A value;

        Ref(A value) {
            this.value = value;
        }
    }

    private static <A> Ref<A> newRef(A initial) {
        return new Ref<>(initial);
    }

    private static <A> void writeRef(A value, Ref<A> ref) {
        ref.value = value;
    }

    private static <A> A readRef(Ref<A> ref) {
        return ref.value;
    }

    public static Function<Object, Object> makeAction(int size) {
        // A reference belongs to one invocation, never to the prepared fixture.
        return countObj -> {
            int count = Math.max(0, ((Number) countObj).intValue());
            Ref<Integer> ref = newRef(0);
            for (int i = 1; i <= count; i++) {
                writeRef(i, ref);
            }
            return readRef(ref);
        };
    }
}

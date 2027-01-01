package ffi.Test.ExceptionsThrowCatchLoop100;

import java.util.function.Function;
import java.util.function.Supplier;

// FP-style native Java implementation; fixtures are prepared once in makeAction.
public final class ExceptionsThrowCatchLoop100FFIFfi {
    private ExceptionsThrowCatchLoop100FFIFfi() {}

    private static <A> A catchEffect(Function<RuntimeException, A> handler, Supplier<A> action) {
        try {
            return action.get();
        } catch (RuntimeException e) {
            return handler.apply(e);
        }
    }

    public static Function<Object, Object> makeAction(int size) {
        return arg -> {
            int count = ((Integer) arg).intValue();
            int acc = 0;
            for (int i = 1; i <= count; i++) {
                int len = catchEffect(
                    e -> e.getMessage().length(),
                    () -> {
                        throw new RuntimeException("boom");
                    }
                );
                acc += i + len;
            }
            return acc;
        };
    }
}

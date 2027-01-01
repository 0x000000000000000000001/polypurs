package ffi.Test.ExceptionsTryLoop100;

import java.util.function.Function;
import java.util.function.Supplier;

// FP-style native Java implementation; fixtures are prepared once in makeAction.
public final class ExceptionsTryLoop100FFIFfi {
    private ExceptionsTryLoop100FFIFfi() {}

    private sealed interface TryResult<A> permits Ok, Err {}
    private record Ok<A>(A value) implements TryResult<A> {}
    private record Err<A>(RuntimeException error) implements TryResult<A> {}

    private static <A> TryResult<A> tryEffect(Supplier<A> action) {
        try {
            return new Ok<>(action.get());
        } catch (RuntimeException e) {
            return new Err<>(e);
        }
    }

    public static Function<Object, Object> makeAction(int size) {
        return arg -> {
            int count = ((Integer) arg).intValue();
            int acc = 0;
            for (int i = 1; i <= count; i++) {
                final int cur = acc;
                final int idx = i;
                TryResult<Integer> res = tryEffect(() -> cur + idx);
                if (res instanceof Ok<Integer> ok) {
                    acc = ok.value();
                }
            }
            return acc;
        };
    }
}

package ffi.Test.ExceptionsTryLoop100;

import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class ExceptionsTryLoop100FFICheatcodeFfi {
    private ExceptionsTryLoop100FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        return arg -> {
            int count = ((Integer) arg).intValue();
            int acc = 0;
            for (int i = 1; i <= count; i++) {
                try {
                    acc = acc + i;
                } catch (RuntimeException ignored) {
                    // no-op
                }
            }
            return acc;
        };
    }
}

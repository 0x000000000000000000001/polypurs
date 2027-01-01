package ffi.Test.ExceptionsThrowCatchLoop100;

import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class ExceptionsThrowCatchLoop100FFICheatcodeFfi {
    private ExceptionsThrowCatchLoop100FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        return arg -> {
            int count = ((Integer) arg).intValue();
            int acc = 0;
            for (int i = 1; i <= count; i++) {
                try {
                    throw new RuntimeException("boom");
                } catch (RuntimeException e) {
                    acc += i + e.getMessage().length();
                }
            }
            return acc;
        };
    }
}

package ffi.Test.Church;

import java.util.function.Function;

public final class ChurchFFIFfi {
    private ChurchFFIFfi() {}

    @FunctionalInterface
    private interface Church<A> {
        Function<A, A> apply(Function<A, A> f);
    }

    private static <A> Church<A> zero() {
        return f -> x -> x;
    }

    private static <A> Church<A> successor(Church<A> previous) {
        return f -> x -> f.apply(previous.apply(f).apply(x));
    }

    private static Church<Integer> fromInt(int n) {
        return n == 0 ? zero() : successor(fromInt(n - 1));
    }

    private static <A> Church<A> multiply(Church<A> m, Church<A> n) {
        return f -> x -> m.apply(n.apply(f)).apply(x);
    }

    private static Church<Integer> square(int n) {
        return multiply(fromInt(n), fromInt(n));
    }

    public static int runChurchFFI(int n) {
        Church<Integer> fourthPower = multiply(square(n), square(n));
        Church<Integer> fifthPower = multiply(fourthPower, fromInt(n));
        return fifthPower.apply(x -> x + 1).apply(0);
    }
}

package ffi.Test.Polymorphism;

import java.util.function.Function;

public final class PolymorphismFFIFfi {
    private PolymorphismFFIFfi() {}

    private record Monoidish<A>(A mempty, Function<A, Function<A, A>> mappend) {}

    private static <A> A polyLoop(Monoidish<A> dictionary, int count, A initial) {
        A result = initial;
        while (count > 0) {
            result = dictionary.mappend().apply(result).apply(dictionary.mempty());
            count--;
        }
        return result;
    }

    public static int runPolymorphismFFI(int count) {
        return polyLoop(new Monoidish<>(1, left -> right -> left + right), count, 0);
    }
}

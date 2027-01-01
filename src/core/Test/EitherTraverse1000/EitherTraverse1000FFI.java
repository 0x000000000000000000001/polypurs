package ffi.Test.EitherTraverse1000;

import java.util.ArrayList;
import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class EitherTraverse1000FFIFfi {
    private EitherTraverse1000FFIFfi() {}

    private sealed interface Either<E, A> permits Left, Right {}
    private record Left<E, A>(E error) implements Either<E, A> {}
    private record Right<E, A>(A value) implements Either<E, A> {}

    private static Either<String, Integer> validate(int limit, int x) {
        return x > limit ? new Left<>("overflow") : new Right<>(x * 3 + 1);
    }

    private static <E, A, B> Either<E, List<B>> traverseEither(List<A> xs, Function<A, Either<E, B>> f) {
        List<B> out = new ArrayList<>(xs.size());
        for (A x : xs) {
            Either<E, B> res = f.apply(x);
            if (res instanceof Left<E, B> left) {
                return new Left<>(left.error());
            }
            out.add(((Right<E, B>) res).value());
        }
        return new Right<>(List.copyOf(out));
    }

    public static Function<Object, Object> makeAction(int size) {
        final List<Integer> input = IntStream.rangeClosed(1, Math.max(0, size)).boxed().toList();
        return arg -> {
            int count = ((Integer) arg).intValue();
            List<Integer> xs = count == input.size() ? input : input.subList(0, count);
            Either<String, List<Integer>> r1 = traverseEither(xs, x -> validate(2000, x));
            int s1 = (r1 instanceof Right<String, List<Integer>> ok)
                ? ok.value().stream().reduce(0, (a, b) -> (a + b) % 1000003)
                : -1;
            Either<String, List<Integer>> r2 = traverseEither(xs, x -> validate(950, x));
            int s2 = (r2 instanceof Right<String, List<Integer>> ok) ? ok.value().size() : 77;
            return s1 + s2;
        };
    }
}

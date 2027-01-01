package ffi.Test.FoldableFoldMEffect5000;

import java.util.List;
import java.util.function.BiFunction;
import java.util.function.Consumer;
import java.util.function.Function;
import java.util.function.IntConsumer;
import java.util.function.Supplier;
import java.util.stream.IntStream;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class FoldableFoldMEffect5000FFIFfi {
    private FoldableFoldMEffect5000FFIFfi() {}

    private static final class IntRef {
        int value;
    }

    private sealed interface Either<E, A> permits Left, Right {}
    private record Left<E, A>(E error) implements Either<E, A> {}
    private record Right<E, A>(A value) implements Either<E, A> {}

    private static void forE(int lo, int hi, IntConsumer body) {
        for (int i = lo; i < hi; i++) {
            body.accept(i);
        }
    }

    private static <A> void foreachE(List<A> xs, Consumer<A> body) {
        for (A x : xs) {
            body.accept(x);
        }
    }

    private static <E, A, B> Either<E, B> foldMEither(BiFunction<B, A, Either<E, B>> f, B init, List<A> xs) {
        B acc = init;
        for (A x : xs) {
            Either<E, B> res = f.apply(acc, x);
            if (res instanceof Left<E, B> left) {
                return left;
            }
            acc = ((Right<E, B>) res).value();
        }
        return new Right<>(acc);
    }

    private static <A, B> B foldMEffect(BiFunction<B, A, Supplier<B>> f, B init, List<A> xs) {
        B acc = init;
        for (A x : xs) {
            acc = f.apply(acc, x).get();
        }
        return acc;
    }

    public static Function<Object, Object> makeAction(int size) {
        final List<Integer> input = IntStream.range(0, Math.max(0, size))
            .mapToObj(i -> (i * 23 + 7) % 997)
            .toList();
        return arg -> {
            int count = ((Integer) arg).intValue();
            List<Integer> arr = count == input.size() ? input : input.subList(0, count);
            IntRef ref = new IntRef();
            forE(0, count, i -> ref.value = (ref.value + i * 3) % 1000003);
            foreachE(arr, x -> ref.value = (ref.value + x) % 1000003);
            Either<String, Integer> eEither = foldMEither(
                (acc, x) -> x < 0 ? new Left<>("neg") : new Right<>((acc + x * 5) % 1000003),
                0,
                arr
            );
            int eRes = (eEither instanceof Right<String, Integer> ok) ? ok.value() : -1;
            int effRes = foldMEffect(
                (acc, x) -> () -> (acc + x + (ref.value % 17)) % 1000003,
                0,
                arr
            );
            return (eRes + effRes + ref.value) % 1000003;
        };
    }
}

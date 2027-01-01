package ffi.Test.TraverseMaybeFailLast1000;

import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;
import java.util.stream.Stream;

public final class TraverseMaybeFailLast1000FFIFfi {
    private TraverseMaybeFailLast1000FFIFfi() {}

    private sealed interface Maybe<A> permits Nothing, Just {}
    private record Nothing<A>() implements Maybe<A> {}
    private record Just<A>(A value) implements Maybe<A> {}

    private static <A, B> Maybe<B> mapMaybe(Function<A, B> f, Maybe<A> value) {
        if (value instanceof Just<A> just) {
            return new Just<>(f.apply(just.value()));
        }
        return new Nothing<>();
    }

    private static <A, B> Maybe<B> applyMaybe(Maybe<Function<A, B>> mf, Maybe<A> value) {
        if (mf instanceof Just<Function<A, B>> jf && value instanceof Just<A> jv) {
            return new Just<>(jf.value().apply(jv.value()));
        }
        return new Nothing<>();
    }

    // Match Data.Traversable.traverseArrayImpl split/concat structure with eager callbacks.
    private static Maybe<List<Integer>> traverseRange(
        Function<Integer, Maybe<Integer>> f,
        List<Integer> values,
        int bottom,
        int top
    ) {
        int span = top - bottom;
        return switch (span) {
            case 0 -> new Just<>(List.of());
            case 1 -> mapMaybe(List::of, f.apply(values.get(bottom)));
            case 2 -> applyMaybe(
                mapMaybe(a -> (Function<Integer, List<Integer>>) b -> List.of(a, b), f.apply(values.get(bottom))),
                f.apply(values.get(bottom + 1)));
            case 3 -> applyMaybe(
                applyMaybe(
                    mapMaybe(
                        a -> (Function<Integer, Function<Integer, List<Integer>>>) b -> c -> List.of(a, b, c),
                        f.apply(values.get(bottom))),
                    f.apply(values.get(bottom + 1))),
                f.apply(values.get(bottom + 2)));
            default -> {
                int pivot = bottom + (span / 4) * 2;
                Maybe<List<Integer>> left = traverseRange(f, values, bottom, pivot);
                Maybe<List<Integer>> right = traverseRange(f, values, pivot, top);
                yield applyMaybe(
                    mapMaybe(
                        xs -> (Function<List<Integer>, List<Integer>>) ys -> Stream.concat(xs.stream(), ys.stream()).toList(),
                        left),
                    right);
            }
        };
    }

    private static int weightedChecksum(List<Integer> values) {
        return IntStream.range(0, values.size())
            .reduce(0, (total, index) -> total + (1 + (index & 1)) * values.get(index));
    }

    public static Function<Object, Object> makeAction(int size) {
        final List<Integer> input = IntStream.rangeClosed(1, Math.max(0, size)).boxed().toList();
        return countObj -> {
            int count = Math.min(Math.max(0, ((Number) countObj).intValue()), input.size());
            List<Integer> slice = count == input.size() ? input : input.subList(0, count);
            final int rejected = count;
            Maybe<List<Integer>> result = traverseRange(
                value -> value == rejected ? new Nothing<>() : new Just<>(value + 1),
                slice,
                0,
                slice.size());
            if (result instanceof Just<List<Integer>> just) {
                return weightedChecksum(just.value());
            }
            return -1;
        };
    }
}

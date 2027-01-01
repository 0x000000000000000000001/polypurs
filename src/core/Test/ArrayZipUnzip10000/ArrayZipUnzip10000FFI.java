package ffi.Test.ArrayZipUnzip10000;

import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;

public final class ArrayZipUnzip10000FFIFfi {
    private ArrayZipUnzip10000FFIFfi() {}

    private record Pair(int first, int second) {}

    private static int weightedChecksum(List<Integer> values) {
        return IntStream.range(0, values.size())
            .reduce(0, (total, index) -> total + (1 + (index & 1)) * values.get(index));
    }

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final List<Integer> xs0 = IntStream.rangeClosed(1, n).boxed().toList();
        final List<Integer> ys0 = xs0.stream().map(x -> (x % 500) + 1).toList();
        return countObj -> {
            int count = Math.min(Math.max(0, ((Number) countObj).intValue()), xs0.size());
            List<Integer> xs = count == xs0.size() ? xs0 : xs0.subList(0, count);
            List<Integer> ys = count == ys0.size() ? ys0 : ys0.subList(0, count);
            List<Pair> zipped = IntStream.range(0, count)
                .mapToObj(i -> new Pair(xs.get(i), ys.get(i)))
                .toList();
            List<Integer> left = zipped.stream().map(Pair::first).toList();
            List<Integer> right = zipped.stream().map(Pair::second).toList();
            return weightedChecksum(left) + weightedChecksum(right);
        };
    }
}

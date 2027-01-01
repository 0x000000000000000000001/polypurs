package ffi.Test.SetOps1000;

import java.util.List;
import java.util.Set;
import java.util.function.Function;
import java.util.stream.Collectors;
import java.util.stream.IntStream;
import java.util.stream.Stream;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class SetOps1000FFIFfi {
    private SetOps1000FFIFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final List<Integer> as = IntStream.range(0, n).mapToObj(i -> (i * 37 + 11) % 1500).toList();
        final List<Integer> bs = IntStream.range(0, n).mapToObj(i -> 500 + ((i * 43 + 7) % 1500)).toList();
        final List<Integer> qs = IntStream.range(0, n).mapToObj(i -> (i * 29) % 2200).toList();
        return arg -> {
            int count = ((Integer) arg).intValue();
            List<Integer> aSlice = count == as.size() ? as : as.subList(0, count);
            List<Integer> bSlice = count == bs.size() ? bs : bs.subList(0, count);
            List<Integer> qSlice = count == qs.size() ? qs : qs.subList(0, count);
            Set<Integer> sa = Set.copyOf(aSlice);
            Set<Integer> sb = Set.copyOf(bSlice);
            Set<Integer> su = Stream.concat(sa.stream(), sb.stream()).collect(Collectors.toUnmodifiableSet());
            Set<Integer> si = sa.stream().filter(sb::contains).collect(Collectors.toUnmodifiableSet());
            Set<Integer> sd = sa.stream().filter(x -> !sb.contains(x)).collect(Collectors.toUnmodifiableSet());
            int hits = (int) qSlice.stream().filter(su::contains).count();
            int s1 = si.stream().reduce(0, (acc, x) -> (acc + x) % 1000003);
            int s2 = sd.stream().reduce(0, (acc, x) -> (acc + x) % 1000003);
            return (hits * 13 + s1 + s2 + su.size()) % 1000003;
        };
    }
}

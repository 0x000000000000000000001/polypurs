package ffi.Test.ArraySTSpliceSort5000;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class ArraySTSpliceSort5000FFIFfi {
    private ArraySTSpliceSort5000FFIFfi() {}

    private static List<Integer> splice(List<Integer> src, int start, int del, List<Integer> ins) {
        int n = src.size();
        int s = start;
        if (s < 0) {
            s += n;
            if (s < 0) {
                s = 0;
            }
        } else if (s > n) {
            s = n;
        }
        int d = Math.max(0, Math.min(del, n - s));
        List<Integer> out = new ArrayList<>(n - d + ins.size());
        out.addAll(src.subList(0, s));
        out.addAll(ins);
        out.addAll(src.subList(s + d, n));
        return out;
    }

    public static Function<Object, Object> makeAction(int size) {
        final List<Integer> input = IntStream.range(0, Math.max(0, size))
            .mapToObj(i -> (i * 79 + 17) % 5000)
            .toList();
        return arg -> {
            int count = ((Integer) arg).intValue();
            List<Integer> st = new ArrayList<>(input.subList(0, count));
            for (int i = 0; i < 50; i++) {
                int idx = i * 50;
                st = splice(st, idx, 2, List.of(idx + 1, idx + 2, idx + 3));
            }
            st = splice(st, -5, 2, List.of(999, 998));
            st = splice(st, 999999, 5, List.of(777));
            for (int i = 0; i < 500; i++) {
                st.set(i * 7, (i * 53 + 11) % 1000);
            }
            st.add(42);
            Collections.sort(st);
            int acc = 0;
            for (int x : st) {
                acc = (acc * 3 + x) % 1000003;
            }
            return acc;
        };
    }
}

package ffi.Test.PerceusQuicksortST4000;

import java.util.ArrayList;
import java.util.List;
import java.util.function.Function;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class PerceusQuicksortST4000FFIFfi {
    private static final int MOD = 1_000_003;

    private PerceusQuicksortST4000FFIFfi() {}

    private static List<Integer> buildInput(int size) {
        int n = Math.max(0, size);
        List<Integer> vals = new ArrayList<>(n);
        int seed = 12345;
        for (int i = 0; i < n; i++) {
            seed = Math.floorMod(seed * 11035 + 12345, 65521);
            vals.add(seed);
        }
        return List.copyOf(vals);
    }

    private static List<Integer> qsortFp(List<Integer> xs) {
        int len = xs.size();
        if (len <= 1) {
            return xs;
        }
        int pivot = xs.get(len / 2);
        List<Integer> lt = new ArrayList<>();
        List<Integer> eq = new ArrayList<>();
        List<Integer> gt = new ArrayList<>();
        for (int v : xs) {
            if (v < pivot) {
                lt.add(v);
            } else if (v > pivot) {
                gt.add(v);
            } else {
                eq.add(v);
            }
        }
        List<Integer> left = qsortFp(lt);
        List<Integer> right = qsortFp(gt);
        List<Integer> out = new ArrayList<>(len);
        out.addAll(left);
        out.addAll(eq);
        out.addAll(right);
        return List.copyOf(out);
    }

    private static int checksum(List<Integer> xs) {
        long acc = 0;
        for (int i = 0; i < xs.size(); i++) {
            acc = Math.floorMod(acc * 31 + xs.get(i) + i, MOD);
        }
        return (int) acc;
    }

    public static Function<Object, Object> makeAction(int size) {
        final List<Integer> input = buildInput(size);
        return countObj -> {
            int count = (Integer) countObj;
            int k = Math.min(Math.max(0, count), input.size());
            List<Integer> slice = k == input.size() ? input : input.subList(0, k);
            return checksum(qsortFp(slice));
        };
    }
}

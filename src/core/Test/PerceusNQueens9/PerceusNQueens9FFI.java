package ffi.Test.PerceusNQueens9;

import java.util.function.Function;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class PerceusNQueens9FFIFfi {
    private PerceusNQueens9FFIFfi() {}

    private sealed interface PList<T> permits Nil, Cons {}

    private record Nil<T>() implements PList<T> {}

    private record Cons<T>(T head, PList<T> tail) implements PList<T> {}

    private static final PList<Integer> INT_NIL = new Nil<>();
    private static final PList<PList<Integer>> SOL_NIL = new Nil<>();

    private static boolean safe(int queen, int diag, PList<Integer> placed) {
        if (placed instanceof Cons<Integer> cons) {
            int q = cons.head();
            return queen != q
                && queen != q + diag
                && queen != q - diag
                && safe(queen, diag + 1, cons.tail());
        }
        return true;
    }

    private static PList<PList<Integer>> appendSafe(
        int k,
        PList<Integer> soln,
        PList<PList<Integer>> solns
    ) {
        if (k <= 0) {
            return solns;
        }
        if (safe(k, 1, soln)) {
            return appendSafe(k - 1, soln, new Cons<>(new Cons<>(k, soln), solns));
        }
        return appendSafe(k - 1, soln, solns);
    }

    private static PList<PList<Integer>> extend(
        int n,
        PList<PList<Integer>> acc,
        PList<PList<Integer>> solns
    ) {
        PList<PList<Integer>> curAcc = acc;
        PList<PList<Integer>> cur = solns;
        while (cur instanceof Cons<PList<Integer>> cons) {
            curAcc = appendSafe(n, cons.head(), curAcc);
            cur = cons.tail();
        }
        return curAcc;
    }

    private static PList<PList<Integer>> findSolutions(int n, int k) {
        if (k <= 0) {
            return new Cons<>(INT_NIL, SOL_NIL);
        }
        PList<PList<Integer>> prev = findSolutions(n, k - 1);
        return extend(n, SOL_NIL, prev);
    }

    private static <T> int countList(PList<T> list) {
        int acc = 0;
        PList<T> cur = list;
        while (cur instanceof Cons<T> cons) {
            acc++;
            cur = cons.tail();
        }
        return acc;
    }

    public static Function<Object, Object> makeAction(int size) {
        return countObj -> {
            int n = Math.max(0, (Integer) countObj);
            return countList(findSolutions(n, n));
        };
    }
}

package ffi.Test.ListPipeline10000;

import java.util.function.Function;
import java.util.function.IntBinaryOperator;
import java.util.function.IntPredicate;
import java.util.function.IntUnaryOperator;

// FP-style native Java implementation (persistent cons list pipeline); fixtures prepared once.
public final class ListPipeline10000FFIFfi {
    private ListPipeline10000FFIFfi() {}

    private record Cons(int head, Cons tail) {}

    private static Cons reverse(Cons xs) {
        Cons r = null;
        while (xs != null) {
            r = new Cons(xs.head(), r);
            xs = xs.tail();
        }
        return r;
    }

    private static Cons filter(IntPredicate pred, Cons xs) {
        Cons r = null;
        while (xs != null) {
            if (pred.test(xs.head())) {
                r = new Cons(xs.head(), r);
            }
            xs = xs.tail();
        }
        return reverse(r);
    }

    private static Cons map(IntUnaryOperator f, Cons xs) {
        Cons r = null;
        while (xs != null) {
            r = new Cons(f.applyAsInt(xs.head()), r);
            xs = xs.tail();
        }
        return reverse(r);
    }

    private static Cons zipWith(IntBinaryOperator f, Cons a, Cons b) {
        Cons r = null;
        while (a != null && b != null) {
            r = new Cons(f.applyAsInt(a.head(), b.head()), r);
            a = a.tail();
            b = b.tail();
        }
        return reverse(r);
    }

    private static int foldl(IntBinaryOperator f, int init, Cons xs) {
        int acc = init;
        while (xs != null) {
            acc = f.applyAsInt(acc, xs.head());
            xs = xs.tail();
        }
        return acc;
    }

    public static Function<Object, Object> makeAction(int size) {
        return arg -> {
            int count = ((Integer) arg).intValue();
            Cons xs = null;
            for (int k = count; k > 0; k--) {
                xs = new Cons(k, xs);
            }
            Cons evens = filter(x -> (x % 2) == 0, xs);
            Cons mapped = map(x -> (x * 3 + 1) % 1000003, evens);
            Cons rev = reverse(mapped);
            Cons zipped = zipWith((a, b) -> (a + b) % 1000003, mapped, rev);
            return foldl((acc, x) -> (acc + x) % 1000003, 0, zipped);
        };
    }
}

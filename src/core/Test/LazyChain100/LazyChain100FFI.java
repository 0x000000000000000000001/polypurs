package ffi.Test.LazyChain100;

import java.util.function.Function;
import java.util.function.Supplier;

// FP-style native Java implementation (memoized Lazy thunks); fixtures prepared once in makeAction.
public final class LazyChain100FFIFfi {
    private LazyChain100FFIFfi() {}

    private static final class Lazy<A> {
        private Supplier<A> thunk;
        private A value;
        private boolean forced;

        private Lazy(Supplier<A> thunk) {
            this.thunk = thunk;
        }

        static <A> Lazy<A> defer(Supplier<A> thunk) {
            return new Lazy<>(thunk);
        }

        A force() {
            if (!forced) {
                value = thunk.get();
                thunk = null;
                forced = true;
            }
            return value;
        }

        <B> Lazy<B> map(Function<A, B> f) {
            return defer(() -> f.apply(this.force()));
        }

        <B> Lazy<B> bind(Function<A, Lazy<B>> f) {
            return defer(() -> f.apply(this.force()).force());
        }

        static <A, B> Lazy<B> ap(Lazy<Function<A, B>> lf, Lazy<A> lx) {
            return defer(() -> lf.force().apply(lx.force()));
        }
    }

    private static Lazy<Integer> buildChain(int k, Lazy<Integer> l) {
        if (k == 0) {
            return l;
        }
        final int step = k;
        Lazy<Integer> mapped = l.map(x -> (x + step) % 1000003);
        Lazy<Integer> bound = mapped.bind(x -> Lazy.defer(() -> (x * 2 + 1) % 1000003));
        Lazy<Integer> applied = Lazy.ap(
            bound.map(a -> b -> (a + b) % 1000003),
            Lazy.defer(() -> step)
        );
        return buildChain(k - 1, applied);
    }

    public static Function<Object, Object> makeAction(int size) {
        return arg -> {
            int count = ((Integer) arg).intValue();
            int total = 0;
            for (int r = 10; r > 0; r--) {
                final int r0 = r;
                total += buildChain(count, Lazy.defer(() -> r0)).force();
            }
            return total;
        };
    }
}

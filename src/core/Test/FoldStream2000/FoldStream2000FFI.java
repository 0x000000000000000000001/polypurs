package ffi.Test.FoldStream2000;

import java.util.Optional;
import java.util.function.BiFunction;
import java.util.function.Consumer;
import java.util.function.Function;
import java.util.function.Predicate;

// FP-style native Java implementation (composed CPS streams and existential fold); fixtures are prepared once in makeAction.
public final class FoldStream2000FFIFfi {
    private FoldStream2000FFIFfi() {}

    @FunctionalInterface
    private interface PushStream<A> {
        void forEach(Consumer<A> yieldFn);
    }

    private static PushStream<Integer> range(int start, int end) {
        return yieldFn -> {
            for (int i = start; i < end; i++) {
                yieldFn.accept(i);
            }
        };
    }

    private static <A, B> PushStream<B> map(PushStream<A> s, Function<A, B> f) {
        return yieldFn -> s.forEach(a -> yieldFn.accept(f.apply(a)));
    }

    private static <A> PushStream<A> filter(PushStream<A> s, Predicate<A> pred) {
        return yieldFn -> s.forEach(a -> {
            if (pred.test(a)) {
                yieldFn.accept(a);
            }
        });
    }

    private static <A, B> PushStream<B> mapMaybe(PushStream<A> s, Function<A, Optional<B>> f) {
        return yieldFn -> s.forEach(a -> {
            Optional<B> b = f.apply(a);
            if (b.isPresent()) {
                yieldFn.accept(b.get());
            }
        });
    }

    private record Fold<S, A, B>(BiFunction<S, A, S> step, S init, Function<S, B> extract) {
        B run(PushStream<A> s) {
            final class Box {
                S value = init;
            }
            Box box = new Box();
            s.forEach(a -> box.value = step.apply(box.value, a));
            return extract.apply(box.value);
        }
    }

    private record WeightedState(int idx, int acc) {}
    private record MinMaxState(boolean empty, int lo, int hi) {}
    private record CombinedState(int sum, int count, WeightedState weighted, MinMaxState minmax) {}

    private static int psMod(int a, int b) {
        return Math.floorMod(a, b);
    }

    private static final Fold<CombinedState, Integer, Integer> COMBINED = new Fold<>(
        (st, aObj) -> {
            int a = aObj.intValue();
            MinMaxState mm = st.minmax();
            MinMaxState nextMm = mm.empty()
                ? new MinMaxState(false, a, a)
                : new MinMaxState(false, Math.min(a, mm.lo()), Math.max(a, mm.hi()));
            WeightedState w = st.weighted();
            WeightedState nextW = new WeightedState(
                w.idx() + 1,
                psMod(w.acc() + a * (psMod(w.idx(), 17) + 1), 1_000_003)
            );
            return new CombinedState(
                psMod(st.sum() + a, 1_000_003),
                st.count() + 1,
                nextW,
                nextMm
            );
        },
        new CombinedState(0, 0, new WeightedState(0, 0), new MinMaxState(true, 0, 0)),
        st -> psMod(
            st.sum() + st.count() * 17 + st.weighted().acc() * 3 + (st.minmax().hi() - st.minmax().lo()),
            1_000_003
        )
    );

    public static Function<Object, Object> makeAction(int size) {
        return arg -> {
            int length = ((Integer) arg).intValue();
            int acc = 0;
            for (int r = 0; r < 40; r++) {
                final int seed = acc;
                PushStream<Integer> stream = mapMaybe(
                    filter(
                        map(range(0, length), k -> psMod(k.intValue() * 13 + seed + 7, 1009)),
                        v -> psMod(v.intValue(), 3) != 0
                    ),
                    v -> {
                        int val = v.intValue();
                        if (psMod(val, 7) == 0) {
                            return Optional.empty();
                        }
                        return Optional.of(psMod(val * 5 + 11, 10_007));
                    }
                );
                int res = COMBINED.run(stream).intValue();
                acc = psMod(acc + res, 1_000_003);
            }
            return acc;
        };
    }
}

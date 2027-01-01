package ffi.Test.VariantDispatch2000;

import java.util.List;
import java.util.Optional;
import java.util.function.Function;
import java.util.function.IntFunction;

// FP-style native Java implementation (open-variant handler dispatch and immutable state); fixtures are prepared once in makeAction.
public final class VariantDispatch2000FFIFfi {
    private VariantDispatch2000FFIFfi() {}

    private record State(int total, int energy, int count) {}

    @FunctionalInterface
    private interface IntBiFn<R> {
        R apply(int a, int b);
    }

    private record Handlers<R>(
        IntBiFn<R> add,
        IntBiFn<R> mul,
        IntBiFn<R> clamp,
        IntFunction<R> shift,
        IntBiFn<R> pair,
        Function<Optional<Integer>, R> maybeBoost
    ) {}

    private sealed interface OpenEvent permits EvAdd, EvMul, EvClamp, EvShift, EvPair, EvMaybeBoost {
        <R> R dispatch(Handlers<R> h);
    }

    private record EvAdd(int amount, int weight) implements OpenEvent {
        @Override
        public <R> R dispatch(Handlers<R> h) {
            return h.add().apply(amount, weight);
        }
    }

    private record EvMul(int factor, int offset) implements OpenEvent {
        @Override
        public <R> R dispatch(Handlers<R> h) {
            return h.mul().apply(factor, offset);
        }
    }

    private record EvClamp(int lo, int hi) implements OpenEvent {
        @Override
        public <R> R dispatch(Handlers<R> h) {
            return h.clamp().apply(lo, hi);
        }
    }

    private record EvShift(int k) implements OpenEvent {
        @Override
        public <R> R dispatch(Handlers<R> h) {
            return h.shift().apply(k);
        }
    }

    private record EvPair(int a, int b) implements OpenEvent {
        @Override
        public <R> R dispatch(Handlers<R> h) {
            return h.pair().apply(a, b);
        }
    }

    private record EvMaybeBoost(Optional<Integer> value) implements OpenEvent {
        @Override
        public <R> R dispatch(Handlers<R> h) {
            return h.maybeBoost().apply(value);
        }
    }

    private static int psMod(int a, int b) {
        return Math.floorMod(a, b);
    }

    private static final Handlers<Integer> SCORE_HANDLERS = new Handlers<>(
        (amount, weight) -> psMod(amount + weight * 3, 997),
        (factor, offset) -> psMod(factor * 13 + offset, 997),
        (lo, hi) -> psMod(hi - lo + 7, 997),
        k -> psMod(k * 19 + 5, 997),
        (a, b) -> psMod(a * 7 + b * 11, 997),
        m -> m.isPresent() ? psMod(m.get().intValue() * 23 + 1, 997) : 13
    );

    private static State applyEvent(State st, OpenEvent ev) {
        return ev.dispatch(new Handlers<>(
            (amount, weight) -> new State(
                psMod(st.total() + amount * weight, 1_000_003),
                st.energy(),
                st.count() + 1
            ),
            (factor, offset) -> new State(
                psMod(st.total() * factor + offset, 1_000_003),
                psMod(st.energy() + offset, 1009),
                st.count()
            ),
            (lo, hi) -> {
                int clamped = st.total() < lo ? lo : (st.total() > hi ? hi : st.total());
                return new State(clamped, st.energy(), st.count() + 1);
            },
            k -> new State(
                psMod(st.total() + k * 7 + st.energy(), 1_000_003),
                psMod(st.energy() + k, 1009),
                st.count()
            ),
            (a, b) -> new State(
                psMod(st.total() + a * 3 + b * 5, 1_000_003),
                psMod(st.energy() + a + b, 1009),
                st.count() + 1
            ),
            m -> {
                if (m.isPresent()) {
                    int b = m.get().intValue();
                    return new State(
                        psMod(st.total() + b * 11, 1_000_003),
                        psMod(st.energy() + b, 1009),
                        st.count()
                    );
                }
                return new State(st.total(), st.energy(), st.count() + 1);
            }
        ));
    }

    private static int scoreEvent(OpenEvent ev) {
        return ev.dispatch(SCORE_HANDLERS).intValue();
    }

    private static OpenEvent mkStepEvent(int i, int seed) {
        return switch (psMod(i, 6)) {
            case 0 -> new EvAdd(psMod(i * 7 + seed, 97) + 1, psMod(i, 5) + 1);
            case 1 -> new EvMul(psMod(i, 7) + 2, psMod(i * 3 + 11, 89));
            case 2 -> new EvClamp(100, 500_000);
            case 3 -> new EvShift(psMod(i * 11 + 3, 43));
            case 4 -> new EvPair(psMod(i * 5 + 2, 61), psMod(seed + i, 59));
            default -> psMod(i, 12) == 5
                ? new EvMaybeBoost(Optional.empty())
                : new EvMaybeBoost(Optional.of(psMod(i * 3 + 7, 37)));
        };
    }

    public static Function<Object, Object> makeAction(int size) {
        final List<OpenEvent> table = List.of(
            new EvAdd(17, 3),
            new EvMul(3, 19),
            new EvShift(11),
            new EvPair(23, 29),
            new EvMaybeBoost(Optional.of(13)),
            new EvClamp(50, 400_000),
            new EvMaybeBoost(Optional.empty()),
            new EvAdd(31, 2)
        );
        final State st0 = new State(42, 7, 0);
        return arg -> {
            int n = ((Integer) arg).intValue();
            State st = st0;
            int acc = 0;
            for (int i = 0; i < n; i++) {
                OpenEvent ev1 = mkStepEvent(i, st.total());
                OpenEvent ev2 = table.get(i & 7);
                State st1 = applyEvent(st, ev1);
                State st2 = applyEvent(st1, ev2);
                int s1 = scoreEvent(ev1);
                int s2 = scoreEvent(ev2);
                acc = psMod(acc + s1 + s2 * 3, 1_000_003);
                st = st2;
            }
            return psMod(acc + st.total() + st.energy() * 3 + st.count() * 7, 1_000_003);
        };
    }
}

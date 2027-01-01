package ffi.Test.RowToListCodec2000;

import java.util.Optional;
import java.util.function.Function;

// FP-style native Java implementation (immutable nested records and field codecs); fixtures are prepared once in makeAction.
public final class RowToListCodec2000FFIFfi {
    private RowToListCodec2000FFIFfi() {}

    private record Flags(boolean active, int priority, Optional<Integer> bonus) {}
    private record Metrics(int score, int delta, int cap) {}
    private record Payload(int id, Flags flags, Metrics metrics, int tag) {}

    private interface FieldCodec<T> {
        int hashField(T value);
        T stepField(T value, int d);
    }

    private static int psMod(int a, int b) {
        return Math.floorMod(a, b);
    }

    private static int combine(int hTail, String key, int fieldHash) {
        int hHead = psMod(key.length() * 131 + fieldHash, 1_000_003);
        return psMod(hTail * 37 + hHead, 1_000_003);
    }

    private static final FieldCodec<Integer> INT_CODEC = new FieldCodec<>() {
        @Override
        public int hashField(Integer value) {
            return psMod(value.intValue() * 31 + 17, 1_000_003);
        }

        @Override
        public Integer stepField(Integer value, int d) {
            return psMod(value.intValue() + d + 3, 1_000_003);
        }
    };

    private static final FieldCodec<Boolean> BOOL_CODEC = new FieldCodec<>() {
        @Override
        public int hashField(Boolean value) {
            return value.booleanValue() ? 1231 : 1237;
        }

        @Override
        public Boolean stepField(Boolean value, int d) {
            return psMod(d, 2) == 1 ? !value.booleanValue() : value;
        }
    };

    private static final FieldCodec<Optional<Integer>> MAYBE_INT_CODEC = new FieldCodec<>() {
        @Override
        public int hashField(Optional<Integer> value) {
            if (value.isEmpty()) {
                return 7;
            }
            return psMod(INT_CODEC.hashField(value.get()) * 3 + 11, 1_000_003);
        }

        @Override
        public Optional<Integer> stepField(Optional<Integer> value, int d) {
            if (value.isEmpty()) {
                return Optional.of(psMod(d, 97));
            }
            int v = value.get().intValue();
            if (psMod(v + d, 7) == 0) {
                return Optional.empty();
            }
            return Optional.of(psMod(v + d + 5, 251));
        }
    };

    private static final FieldCodec<Flags> FLAGS_CODEC = new FieldCodec<>() {
        @Override
        public int hashField(Flags f) {
            int h = combine(17, "priority", INT_CODEC.hashField(f.priority()));
            h = combine(h, "bonus", MAYBE_INT_CODEC.hashField(f.bonus()));
            return combine(h, "active", BOOL_CODEC.hashField(f.active()));
        }

        @Override
        public Flags stepField(Flags f, int d) {
            return new Flags(
                BOOL_CODEC.stepField(f.active(), d).booleanValue(),
                INT_CODEC.stepField(f.priority(), d).intValue(),
                MAYBE_INT_CODEC.stepField(f.bonus(), d)
            );
        }
    };

    private static final FieldCodec<Metrics> METRICS_CODEC = new FieldCodec<>() {
        @Override
        public int hashField(Metrics m) {
            int h = combine(17, "score", INT_CODEC.hashField(m.score()));
            h = combine(h, "delta", INT_CODEC.hashField(m.delta()));
            return combine(h, "cap", INT_CODEC.hashField(m.cap()));
        }

        @Override
        public Metrics stepField(Metrics m, int d) {
            return new Metrics(
                INT_CODEC.stepField(m.score(), d).intValue(),
                INT_CODEC.stepField(m.delta(), d).intValue(),
                INT_CODEC.stepField(m.cap(), d).intValue()
            );
        }
    };

    private static final FieldCodec<Payload> PAYLOAD_CODEC = new FieldCodec<>() {
        @Override
        public int hashField(Payload p) {
            int h = combine(17, "tag", INT_CODEC.hashField(p.tag()));
            h = combine(h, "metrics", METRICS_CODEC.hashField(p.metrics()));
            h = combine(h, "id", INT_CODEC.hashField(p.id()));
            return combine(h, "flags", FLAGS_CODEC.hashField(p.flags()));
        }

        @Override
        public Payload stepField(Payload p, int d) {
            return new Payload(
                INT_CODEC.stepField(p.id(), d).intValue(),
                FLAGS_CODEC.stepField(p.flags(), d),
                METRICS_CODEC.stepField(p.metrics(), d),
                INT_CODEC.stepField(p.tag(), d).intValue()
            );
        }
    };

    public static Function<Object, Object> makeAction(int size) {
        final Payload init = new Payload(
            11,
            new Flags(true, 5, Optional.of(19)),
            new Metrics(42, 9, 500),
            3
        );
        return arg -> {
            int n = ((Integer) arg).intValue();
            Payload cur = init;
            int acc = 0;
            for (int i = 0; i < n; i++) {
                int d = psMod(i * 5 + 1, 53);
                Payload next = PAYLOAD_CODEC.stepField(cur, d);
                int same = cur.equals(next) ? 1 : 0;
                int h = PAYLOAD_CODEC.hashField(next);
                acc = psMod(acc + h + same, 1_000_003);
                cur = next;
            }
            return acc;
        };
    }
}

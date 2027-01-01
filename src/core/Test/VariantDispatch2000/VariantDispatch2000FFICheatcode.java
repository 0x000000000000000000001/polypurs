package ffi.Test.VariantDispatch2000;

import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class VariantDispatch2000FFICheatcodeFfi {
    private VariantDispatch2000FFICheatcodeFfi() {}

    private static final int EV_ADD = 0;
    private static final int EV_MUL = 1;
    private static final int EV_CLAMP = 2;
    private static final int EV_SHIFT = 3;
    private static final int EV_PAIR = 4;
    private static final int EV_MAYBE_BOOST = 5;

    private static int psMod(long a, int b) {
        int r = (int) (a % b);
        return r < 0 ? r + b : r;
    }

    private static int scoreEvent(int tag, int a, int b, boolean present) {
        return switch (tag) {
            case EV_ADD -> psMod((long) a + (long) b * 3L, 997);
            case EV_MUL -> psMod((long) a * 13L + b, 997);
            case EV_CLAMP -> psMod((long) b - a + 7L, 997);
            case EV_SHIFT -> psMod((long) a * 19L + 5L, 997);
            case EV_PAIR -> psMod((long) a * 7L + (long) b * 11L, 997);
            default -> present ? psMod((long) a * 23L + 1L, 997) : 13;
        };
    }

    public static Function<Object, Object> makeAction(int size) {
        final int[] tTag = {EV_ADD, EV_MUL, EV_SHIFT, EV_PAIR, EV_MAYBE_BOOST, EV_CLAMP, EV_MAYBE_BOOST, EV_ADD};
        final int[] tA = {17, 3, 11, 23, 13, 50, 0, 31};
        final int[] tB = {3, 19, 0, 29, 0, 400_000, 0, 2};
        final boolean[] tPresent = {false, false, false, false, true, false, false, false};

        return arg -> {
            int n = ((Integer) arg).intValue();
            int total = 42;
            int energy = 7;
            int count = 0;
            int acc = 0;

            for (int i = 0; i < n; i++) {
                int tag1;
                int a1;
                int b1;
                boolean pres1;
                switch (i % 6) {
                    case 0 -> {
                        tag1 = EV_ADD;
                        a1 = psMod((long) i * 7L + total, 97) + 1;
                        b1 = (i % 5) + 1;
                        pres1 = false;
                    }
                    case 1 -> {
                        tag1 = EV_MUL;
                        a1 = (i % 7) + 2;
                        b1 = psMod((long) i * 3L + 11L, 89);
                        pres1 = false;
                    }
                    case 2 -> {
                        tag1 = EV_CLAMP;
                        a1 = 100;
                        b1 = 500_000;
                        pres1 = false;
                    }
                    case 3 -> {
                        tag1 = EV_SHIFT;
                        a1 = psMod((long) i * 11L + 3L, 43);
                        b1 = 0;
                        pres1 = false;
                    }
                    case 4 -> {
                        tag1 = EV_PAIR;
                        a1 = psMod((long) i * 5L + 2L, 61);
                        b1 = psMod((long) total + i, 59);
                        pres1 = false;
                    }
                    default -> {
                        tag1 = EV_MAYBE_BOOST;
                        if (i % 12 == 5) {
                            a1 = 0;
                            b1 = 0;
                            pres1 = false;
                        } else {
                            a1 = psMod((long) i * 3L + 7L, 37);
                            b1 = 0;
                            pres1 = true;
                        }
                    }
                }

                // Apply ev1
                switch (tag1) {
                    case EV_ADD -> {
                        total = psMod((long) total + (long) a1 * (long) b1, 1_000_003);
                        count++;
                    }
                    case EV_MUL -> {
                        total = psMod((long) total * (long) a1 + b1, 1_000_003);
                        energy = psMod((long) energy + b1, 1009);
                    }
                    case EV_CLAMP -> {
                        if (total < a1) {
                            total = a1;
                        } else if (total > b1) {
                            total = b1;
                        }
                        count++;
                    }
                    case EV_SHIFT -> {
                        total = psMod((long) total + (long) a1 * 7L + energy, 1_000_003);
                        energy = psMod((long) energy + a1, 1009);
                    }
                    case EV_PAIR -> {
                        total = psMod((long) total + (long) a1 * 3L + (long) b1 * 5L, 1_000_003);
                        energy = psMod((long) energy + a1 + b1, 1009);
                        count++;
                    }
                    default -> {
                        if (pres1) {
                            total = psMod((long) total + (long) a1 * 11L, 1_000_003);
                            energy = psMod((long) energy + a1, 1009);
                        } else {
                            count++;
                        }
                    }
                }

                int idx2 = i & 7;
                int tag2 = tTag[idx2];
                int a2 = tA[idx2];
                int b2 = tB[idx2];
                boolean pres2 = tPresent[idx2];

                // Apply ev2
                switch (tag2) {
                    case EV_ADD -> {
                        total = psMod((long) total + (long) a2 * (long) b2, 1_000_003);
                        count++;
                    }
                    case EV_MUL -> {
                        total = psMod((long) total * (long) a2 + b2, 1_000_003);
                        energy = psMod((long) energy + b2, 1009);
                    }
                    case EV_CLAMP -> {
                        if (total < a2) {
                            total = a2;
                        } else if (total > b2) {
                            total = b2;
                        }
                        count++;
                    }
                    case EV_SHIFT -> {
                        total = psMod((long) total + (long) a2 * 7L + energy, 1_000_003);
                        energy = psMod((long) energy + a2, 1009);
                    }
                    case EV_PAIR -> {
                        total = psMod((long) total + (long) a2 * 3L + (long) b2 * 5L, 1_000_003);
                        energy = psMod((long) energy + a2 + b2, 1009);
                        count++;
                    }
                    default -> {
                        if (pres2) {
                            total = psMod((long) total + (long) a2 * 11L, 1_000_003);
                            energy = psMod((long) energy + a2, 1009);
                        } else {
                            count++;
                        }
                    }
                }

                int s1 = scoreEvent(tag1, a1, b1, pres1);
                int s2 = scoreEvent(tag2, a2, b2, pres2);
                acc = psMod((long) acc + s1 + (long) s2 * 3L, 1_000_003);
            }
            return psMod((long) acc + total + (long) energy * 3L + (long) count * 7L, 1_000_003);
        };
    }
}

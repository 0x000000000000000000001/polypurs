package ffi.Test.RowToListCodec2000;

import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class RowToListCodec2000FFICheatcodeFfi {
    private RowToListCodec2000FFICheatcodeFfi() {}

    private static int psMod(long a, int b) {
        int r = (int) (a % b);
        return r < 0 ? r + b : r;
    }

    private static int hashInt(int x) {
        return psMod((long) x * 31L + 17L, 1_000_003);
    }

    private static int hashMaybeInt(boolean has, int v) {
        if (!has) {
            return 7;
        }
        return psMod((long) hashInt(v) * 3L + 11L, 1_000_003);
    }

    private static int hashPayload(
        int id, boolean active, int priority, boolean hasBonus, int bonus,
        int score, int delta, int cap, int tag
    ) {
        int hf = 17;
        hf = psMod((long) hf * 37L + psMod(8L * 131L + hashInt(priority), 1_000_003), 1_000_003);
        hf = psMod((long) hf * 37L + psMod(5L * 131L + hashMaybeInt(hasBonus, bonus), 1_000_003), 1_000_003);
        hf = psMod((long) hf * 37L + psMod(6L * 131L + (active ? 1231 : 1237), 1_000_003), 1_000_003);

        int hm = 17;
        hm = psMod((long) hm * 37L + psMod(5L * 131L + hashInt(score), 1_000_003), 1_000_003);
        hm = psMod((long) hm * 37L + psMod(5L * 131L + hashInt(delta), 1_000_003), 1_000_003);
        hm = psMod((long) hm * 37L + psMod(3L * 131L + hashInt(cap), 1_000_003), 1_000_003);

        int hp = 17;
        hp = psMod((long) hp * 37L + psMod(3L * 131L + hashInt(tag), 1_000_003), 1_000_003);
        hp = psMod((long) hp * 37L + psMod(7L * 131L + hm, 1_000_003), 1_000_003);
        hp = psMod((long) hp * 37L + psMod(2L * 131L + hashInt(id), 1_000_003), 1_000_003);
        hp = psMod((long) hp * 37L + psMod(5L * 131L + hf, 1_000_003), 1_000_003);
        return hp;
    }

    public static Function<Object, Object> makeAction(int size) {
        final int initId = 11;
        final boolean initActive = true;
        final int initPriority = 5;
        final boolean initHasBonus = true;
        final int initBonus = 19;
        final int initScore = 42;
        final int initDelta = 9;
        final int initCap = 500;
        final int initTag = 3;

        return arg -> {
            int n = ((Integer) arg).intValue();
            int id = initId;
            boolean active = initActive;
            int priority = initPriority;
            boolean hasBonus = initHasBonus;
            int bonus = initBonus;
            int score = initScore;
            int delta = initDelta;
            int cap = initCap;
            int tag = initTag;
            int acc = 0;

            for (int i = 0; i < n; i++) {
                int d = psMod((long) i * 5L + 1L, 53);
                int nId = psMod((long) id + d + 3L, 1_000_003);
                int nTag = psMod((long) tag + d + 3L, 1_000_003);
                boolean nActive = ((d & 1) == 1) ? !active : active;
                int nPriority = psMod((long) priority + d + 3L, 1_000_003);
                boolean nHasBonus;
                int nBonus;
                if (!hasBonus) {
                    nHasBonus = true;
                    nBonus = psMod(d, 97);
                } else if (psMod((long) bonus + d, 7) == 0) {
                    nHasBonus = false;
                    nBonus = 0;
                } else {
                    nHasBonus = true;
                    nBonus = psMod((long) bonus + d + 5L, 251);
                }
                int nScore = psMod((long) score + d + 3L, 1_000_003);
                int nDelta = psMod((long) delta + d + 3L, 1_000_003);
                int nCap = psMod((long) cap + d + 3L, 1_000_003);

                boolean eq = active == nActive
                    && priority == nPriority
                    && hasBonus == nHasBonus
                    && (!hasBonus || bonus == nBonus)
                    && id == nId
                    && cap == nCap
                    && delta == nDelta
                    && score == nScore
                    && tag == nTag;
                int same = eq ? 1 : 0;
                int h = hashPayload(nId, nActive, nPriority, nHasBonus, nBonus, nScore, nDelta, nCap, nTag);
                acc = psMod((long) acc + h + same, 1_000_003);

                id = nId;
                active = nActive;
                priority = nPriority;
                hasBonus = nHasBonus;
                bonus = nBonus;
                score = nScore;
                delta = nDelta;
                cap = nCap;
                tag = nTag;
            }
            return acc;
        };
    }
}

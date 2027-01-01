package ffi.Test.TextJsonDiff200;

import java.util.Arrays;
import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class TextJsonDiff200FFICheatcodeFfi {
    private TextJsonDiff200FFICheatcodeFfi() {}

    private static final int TAG_NULL = 0;
    private static final int TAG_BOOL = 1;
    private static final int TAG_INT = 2;
    private static final int TAG_STR = 3;
    private static final int TAG_OBJ = 4;

    private static final int P_ADD = 0;
    private static final int P_REM = 1;
    private static final int P_CHG = 2;
    private static final int P_NEST = 3;

    private static final class JVal {
        final int tag;
        final boolean bVal;
        final int iVal;
        final String sVal;
        final String[] keys;
        final JVal[] vals;

        JVal(int tag, boolean bVal, int iVal, String sVal, String[] keys, JVal[] vals) {
            this.tag = tag;
            this.bVal = bVal;
            this.iVal = iVal;
            this.sVal = sVal;
            this.keys = keys;
            this.vals = vals;
        }
    }

    private static final JVal J_NULL = new JVal(TAG_NULL, false, 0, null, null, null);
    private static final JVal J_TRUE = new JVal(TAG_BOOL, true, 0, null, null, null);
    private static final JVal J_FALSE = new JVal(TAG_BOOL, false, 0, null, null, null);
    private static final JVal J_STR_OLD = new JVal(TAG_STR, false, 0, "old", null, null);
    private static final JVal J_STR_NEW = new JVal(TAG_STR, false, 0, "new", null, null);

    private static final class PatchPool {
        int[] tag = new int[64];
        JVal[] val = new JVal[64];
        int[] start = new int[64];
        int[] count = new int[64];
        int size = 0;

        void reset() {
            size = 0;
        }

        void ensure(int extra) {
            int need = size + extra;
            if (need > tag.length) {
                int cap = Math.max(tag.length * 2, need);
                tag = Arrays.copyOf(tag, cap);
                val = Arrays.copyOf(val, cap);
                start = Arrays.copyOf(start, cap);
                count = Arrays.copyOf(count, cap);
            }
        }
    }

    private static JVal makeJObj(int variant, int i) {
        String[] metaKeys = {"tag", "ver"};
        JVal[] metaVals = {
            (variant == 1 && i % 6 == 0) ? J_STR_NEW : J_STR_OLD,
            new JVal(TAG_INT, false, 1 + ((variant == 1 && i % 4 == 0) ? 1 : 0), null, null, null)
        };
        JVal meta = new JVal(TAG_OBJ, false, 0, null, metaKeys, metaVals);

        boolean hasExtra = (variant == 1 && i % 13 == 0);
        boolean hasLegacy = (variant == 0 && i % 11 == 0);
        int len = 4 + (hasExtra ? 1 : 0) + (hasLegacy ? 1 : 0);
        String[] keys = new String[len];
        JVal[] vals = new JVal[len];
        int idx = 0;
        if (hasExtra) {
            keys[idx] = "extra";
            vals[idx] = new JVal(TAG_INT, false, i + 1, null, null, null);
            idx++;
        }
        keys[idx] = "flag";
        vals[idx] = (((i + variant * (i % 9 == 0 ? 1 : 0)) % 2) == 0) ? J_TRUE : J_FALSE;
        idx++;
        keys[idx] = "id";
        vals[idx] = new JVal(TAG_INT, false, i, null, null, null);
        idx++;
        if (hasLegacy) {
            keys[idx] = "legacy";
            vals[idx] = J_NULL;
            idx++;
        }
        keys[idx] = "meta";
        vals[idx] = meta;
        idx++;
        keys[idx] = "score";
        vals[idx] = new JVal(TAG_INT, false, (i * 13 + variant * (i % 5 == 0 ? 7 : 0)) % 500, null, null, null);
        return new JVal(TAG_OBJ, false, 0, null, keys, vals);
    }

    private static boolean jvalEq(JVal a, JVal b) {
        if (a == b) {
            return true;
        }
        if (a.tag != b.tag) {
            return false;
        }
        switch (a.tag) {
            case TAG_NULL:
                return true;
            case TAG_BOOL:
                return a.bVal == b.bVal;
            case TAG_INT:
                return a.iVal == b.iVal;
            case TAG_STR:
                return a.sVal.equals(b.sVal);
            case TAG_OBJ:
                int len = a.keys.length;
                if (len != b.keys.length) {
                    return false;
                }
                for (int i = 0; i < len; i++) {
                    if (!a.keys[i].equals(b.keys[i]) || !jvalEq(a.vals[i], b.vals[i])) {
                        return false;
                    }
                }
                return true;
            default:
                return false;
        }
    }

    private static JVal jobjLookup(String[] keys, JVal[] vals, String key) {
        int lo = 0;
        int hi = keys.length;
        while (lo < hi) {
            int mid = (lo + hi) >>> 1;
            int cmp = keys[mid].compareTo(key);
            if (cmp == 0) {
                return vals[mid];
            }
            if (cmp < 0) {
                lo = mid + 1;
            } else {
                hi = mid;
            }
        }
        return null;
    }

    private static long jdiffObj(String[] ak, JVal[] av, String[] bk, JVal[] bv, PatchPool pool) {
        int maxLocal = ak.length + bk.length;
        int[] lTag = new int[maxLocal];
        JVal[] lVal = new JVal[maxLocal];
        int[] lStart = new int[maxLocal];
        int[] lCount = new int[maxLocal];
        int lLen = 0;

        for (int i = 0; i < ak.length; i++) {
            String k = ak[i];
            JVal va = av[i];
            JVal vb = jobjLookup(bk, bv, k);
            if (vb == null) {
                lTag[lLen++] = P_REM;
            } else if (!jvalEq(va, vb)) {
                if (va.tag == TAG_OBJ && vb.tag == TAG_OBJ) {
                    long sub = jdiffObj(va.keys, va.vals, vb.keys, vb.vals, pool);
                    int subStart = (int) (sub >>> 32);
                    int subLen = (int) sub;
                    if (subLen > 0) {
                        lTag[lLen] = P_NEST;
                        lStart[lLen] = subStart;
                        lCount[lLen] = subLen;
                        lLen++;
                    }
                } else {
                    lTag[lLen] = P_CHG;
                    lVal[lLen] = vb;
                    lLen++;
                }
            }
        }
        for (int i = 0; i < bk.length; i++) {
            if (jobjLookup(ak, av, bk[i]) == null) {
                lTag[lLen++] = P_ADD;
            }
        }

        int startIdx = pool.size;
        pool.ensure(lLen);
        for (int i = 0; i < lLen; i++) {
            int p = pool.size++;
            pool.tag[p] = lTag[i];
            pool.val[p] = lVal[i];
            pool.start[p] = lStart[i];
            pool.count[p] = lCount[i];
        }
        return (((long) startIdx) << 32) | (lLen & 0xFFFFFFFFL);
    }

    private static long scorePatch(PatchPool pool, int idx) {
        switch (pool.tag[idx]) {
            case P_ADD:
                return 3L;
            case P_REM:
                return 5L;
            case P_CHG: {
                JVal v = pool.val[idx];
                if (v.tag == TAG_INT) {
                    int r = v.iVal % 19;
                    if (r < 0) {
                        r += 19;
                    }
                    return 7L + r;
                }
                if (v.tag == TAG_BOOL) {
                    return v.bVal ? 11L : 13L;
                }
                return 17L;
            }
            case P_NEST: {
                int s = pool.start[idx];
                int end = s + pool.count[idx];
                long acc = 1L;
                for (int i = s; i < end; i++) {
                    acc = (acc * 3L + scorePatch(pool, i)) % 1_000_003L;
                }
                return acc;
            }
            default:
                return 0L;
        }
    }

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final JVal[] lefts = new JVal[n];
        final JVal[] rights = new JVal[n];
        for (int i = 0; i < n; i++) {
            lefts[i] = makeJObj(0, i);
            rights[i] = makeJObj(1, i);
        }
        return arg -> {
            int count = ((Integer) arg).intValue();
            int k = Math.min(Math.max(0, count), n);
            PatchPool pool = new PatchPool();
            long total = 0L;
            for (int i = 0; i < k; i++) {
                pool.reset();
                JVal la = lefts[i];
                JVal rb = rights[i];
                long span = jdiffObj(la.keys, la.vals, rb.keys, rb.vals, pool);
                int s = (int) (span >>> 32);
                int end = s + (int) span;
                for (int j = s; j < end; j++) {
                    total = (total * 7L + scorePatch(pool, j)) % 1_000_003L;
                }
            }
            return (int) total;
        };
    }
}

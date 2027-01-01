package ffi.Test.AppBankLedger2000;

import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class AppBankLedger2000FFICheatcodeFfi {
    private AppBankLedger2000FFICheatcodeFfi() {}

    private static int hashStr(String s) {
        int h = 0x811c9dc5;
        for (int i = 0, len = s.length(); i < len; i++) {
            h ^= s.charAt(i);
            h *= 16777619;
        }
        return h;
    }

    private static int htFind(String[] keys, int[] vals, String name, boolean insertIfMissing) {
        int s = hashStr(name) & 255;
        while (keys[s] != null) {
            if (keys[s].equals(name)) {
                return s;
            }
            s = (s + 1) & 255;
        }
        if (!insertIfMissing) {
            return -1;
        }
        keys[s] = name;
        vals[s] = 0;
        return s;
    }

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final String[] names = new String[64];
        for (int i = 0; i < 64; i++) {
            names[i] = "acct_" + i;
        }
        final byte[] kind = new byte[n];
        final String[] src = new String[n];
        final String[] dst = new String[n];
        final int[] amt = new int[n];

        for (int i = 0; i < n; i++) {
            if (i < 64) {
                kind[i] = 0;
                src[i] = names[i];
                amt[i] = 500 + (i * 37) % 500;
            } else if (i % 5 == 0) {
                kind[i] = 0;
                src[i] = names[(i * 7) % 64];
                amt[i] = 50 + (i * 13) % 200;
            } else if (i % 5 == 1) {
                kind[i] = 1;
                src[i] = names[(i * 11) % 64];
                amt[i] = 30 + (i * 17) % 300;
            } else {
                kind[i] = 2;
                src[i] = names[(i * 13 + 3) % 64];
                dst[i] = names[(i * 29 + 7) % 64];
                amt[i] = 20 + (i * 19) % 180;
            }
        }

        return arg -> {
            int count = ((Integer) arg).intValue();
            int k = Math.min(Math.max(0, count), n);
            String[] keys = new String[256];
            int[] vals = new int[256];
            long rej = 0L;
            long fees = 0L;

            for (int i = 0; i < k; i++) {
                byte kd = kind[i];
                String sName = src[i];
                int a = amt[i];
                if (kd == 0) {
                    int s = htFind(keys, vals, sName, true);
                    vals[s] += a;
                } else if (kd == 1) {
                    int s = htFind(keys, vals, sName, false);
                    int cur = s < 0 ? 0 : vals[s];
                    if (cur < a) {
                        rej++;
                    } else {
                        int si = s < 0 ? htFind(keys, vals, sName, true) : s;
                        vals[si] = cur - a;
                    }
                } else {
                    String dName = dst[i];
                    int fee = a / 50;
                    if (fee < 1) {
                        fee = 1;
                    }
                    int ss = htFind(keys, vals, sName, false);
                    int curS = ss < 0 ? 0 : vals[ss];
                    if (sName.equals(dName) || curS < a + fee) {
                        rej++;
                    } else {
                        int dIdx = htFind(keys, vals, dName, true);
                        vals[ss] -= a + fee;
                        vals[dIdx] += a;
                        fees = (fees + fee) % 1_000_003L;
                    }
                }
            }

            String[] listKeys = new String[64];
            int[] listVals = new int[64];
            int len = 0;
            for (int i = 0; i < 256; i++) {
                if (keys[i] != null) {
                    listKeys[len] = keys[i];
                    listVals[len] = vals[i];
                    len++;
                }
            }
            for (int i = 1; i < len; i++) {
                String lk = listKeys[i];
                int lv = listVals[i];
                int j = i - 1;
                while (j >= 0 && listKeys[j].compareTo(lk) > 0) {
                    listKeys[j + 1] = listKeys[j];
                    listVals[j + 1] = listVals[j];
                    j--;
                }
                listKeys[j + 1] = lk;
                listVals[j + 1] = lv;
            }
            long bsum = 0L;
            for (int i = 0; i < len; i++) {
                bsum = (bsum * 3L + listVals[i]) % 1_000_003L;
            }
            return (int) ((bsum + fees * 7L + rej * 19L) % 1_000_003L);
        };
    }
}

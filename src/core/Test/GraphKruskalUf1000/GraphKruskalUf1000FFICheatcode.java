package ffi.Test.GraphKruskalUf1000;

import java.util.Arrays;
import java.util.function.Function;

// Imperative native Java implementation; immutable fixtures are prepared once in makeAction.
public final class GraphKruskalUf1000FFICheatcodeFfi {
    private static final long MOD = 1_000_003L;

    private GraphKruskalUf1000FFICheatcodeFfi() {}

    private static final class EdgeArrays {
        final int[] u;
        final int[] v;
        final int[] w;

        EdgeArrays(int[] u, int[] v, int[] w) {
            this.u = u;
            this.v = v;
            this.w = w;
        }
    }

    private static EdgeArrays buildEdges(int n) {
        int m = n * 3;
        int[] u = new int[m];
        int[] v = new int[m];
        int[] w = new int[m];
        int idx = 0;
        for (int i = 0; i < n; i++) {
            u[idx] = i;
            v[idx] = (i + 1) % n;
            w[idx] = 1 + (i * 17 + 3) % 997;
            idx++;
            u[idx] = i;
            v[idx] = (i * 7 + 13) % n;
            w[idx] = 1 + (i * 31 + 11) % 997;
            idx++;
            u[idx] = i;
            v[idx] = (i * 13 + 29) % n;
            w[idx] = 1 + (i * 47 + 5) % 997;
            idx++;
        }
        return new EdgeArrays(u, v, w);
    }

    private static int ufFind(int[] par, int x) {
        while (par[x] != x) {
            par[x] = par[par[x]];
            x = par[x];
        }
        return x;
    }

    private static int run(EdgeArrays edges, int fixtureN, int count) {
        int n = Math.min(Math.max(0, count), fixtureN);
        if (n <= 1) {
            return 0;
        }
        int m = Math.min(n * 3, edges.w.length);
        long[] order = new long[m];
        int[] ew = edges.w;
        for (int i = 0; i < m; i++) {
            order[i] = (((long) ew[i]) << 32) | (i & 0xffffffffL);
        }
        Arrays.sort(order);

        int[] par = new int[n];
        for (int i = 0; i < n; i++) {
            par[i] = i;
        }
        byte[] rnk = new byte[n];
        int[] eu = edges.u;
        int[] ev = edges.v;
        long total = 0L;
        int taken = 0;
        int need = n - 1;
        for (int k = 0; k < m && taken < need; k++) {
            int idx = (int) order[k];
            int u = eu[idx];
            int v = ev[idx];
            if (u >= n || v >= n) {
                continue;
            }
            int ru = ufFind(par, u);
            int rv = ufFind(par, v);
            if (ru != rv) {
                if (rnk[ru] < rnk[rv]) {
                    par[ru] = rv;
                } else if (rnk[ru] > rnk[rv]) {
                    par[rv] = ru;
                } else {
                    par[rv] = ru;
                    rnk[ru]++;
                }
                total = (total + ew[idx]) % MOD;
                taken++;
            }
        }
        return (int) ((total * 13L + taken) % MOD);
    }

    public static Function<Object, Object> makeAction(int size) {
        final int nv = Math.max(0, size);
        final EdgeArrays edges = buildEdges(nv);
        return countObj -> {
            int count = (Integer) countObj;
            return run(edges, nv, count);
        };
    }
}

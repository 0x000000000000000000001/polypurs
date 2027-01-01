package ffi.Test.GraphGridDijkstra24;

import java.util.Arrays;
import java.util.function.Function;

// Imperative native Java implementation; immutable fixtures are prepared once in makeAction.
public final class GraphGridDijkstra24FFICheatcodeFfi {
    private static final long MOD = 1_000_003L;
    private static final int INF = 1_000_000_000;

    private GraphGridDijkstra24FFICheatcodeFfi() {}

    private static int[] buildWeights(int side) {
        int total = side * side;
        int[] out = new int[total];
        for (int i = 0; i < total; i++) {
            out[i] = 1 + (i * 29 + 13) % 19;
        }
        return out;
    }

    private static int run(int[] weights, int fixtureSize, int count) {
        int sz = Math.min(Math.max(0, count), fixtureSize);
        if (sz == 0) {
            return 0;
        }
        int total = sz * sz;
        int[] dist = new int[total];
        Arrays.fill(dist, INF);
        int[] hd = new int[total * 8];
        int[] hn = new int[total * 8];
        int[] nbs = new int[4];

        dist[0] = weights[0];
        hd[0] = weights[0];
        hn[0] = 0;
        int hsz = 1;

        while (hsz > 0) {
            int d = hd[0];
            int u = hn[0];
            hsz--;
            if (hsz > 0) {
                hd[0] = hd[hsz];
                hn[0] = hn[hsz];
                int idx = 0;
                while (true) {
                    int l = idx * 2 + 1;
                    if (l >= hsz) {
                        break;
                    }
                    int s = (l + 1 < hsz && hd[l + 1] < hd[l]) ? l + 1 : l;
                    if (hd[s] < hd[idx]) {
                        int td = hd[idx];
                        hd[idx] = hd[s];
                        hd[s] = td;
                        int tn = hn[idx];
                        hn[idx] = hn[s];
                        hn[s] = tn;
                        idx = s;
                    } else {
                        break;
                    }
                }
            }
            if (d > dist[u]) {
                continue;
            }
            int r = u / sz;
            int c = u % sz;
            int nn = 0;
            if (r > 0) {
                nbs[nn++] = u - sz;
            }
            if (r + 1 < sz) {
                nbs[nn++] = u + sz;
            }
            if (c > 0) {
                nbs[nn++] = u - 1;
            }
            if (c + 1 < sz) {
                nbs[nn++] = u + 1;
            }
            for (int k = 0; k < nn; k++) {
                int v = nbs[k];
                int nd = d + weights[v];
                if (nd < dist[v]) {
                    dist[v] = nd;
                    int idx = hsz++;
                    hd[idx] = nd;
                    hn[idx] = v;
                    while (idx > 0) {
                        int p = (idx - 1) >> 1;
                        if (hd[idx] < hd[p]) {
                            int td = hd[idx];
                            hd[idx] = hd[p];
                            hd[p] = td;
                            int tn = hn[idx];
                            hn[idx] = hn[p];
                            hn[p] = tn;
                            idx = p;
                        } else {
                            break;
                        }
                    }
                }
            }
        }

        long acc = 0L;
        for (int i = 0; i < total; i++) {
            acc = (acc * 7L + dist[i]) % MOD;
        }
        return (int) acc;
    }

    public static Function<Object, Object> makeAction(int size) {
        final int fixtureSize = Math.max(0, size);
        final int[] weights = buildWeights(fixtureSize);
        return countObj -> {
            int count = (Integer) countObj;
            return run(weights, fixtureSize, count);
        };
    }
}

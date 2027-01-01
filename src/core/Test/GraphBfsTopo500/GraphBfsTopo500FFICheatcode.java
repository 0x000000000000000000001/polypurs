package ffi.Test.GraphBfsTopo500;

import java.util.function.Function;

// Imperative native Java implementation; flat adjacency array prepared once in makeAction.
public final class GraphBfsTopo500FFICheatcodeFfi {
    private GraphBfsTopo500FFICheatcodeFfi() {}

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(1, size);
        final int[] adj = new int[n * 3];
        for (int u = 0; u < n; u++) {
            int base = u * 3;
            adj[base] = (u * 3 + 1) % n;
            adj[base + 1] = (u * 7 + 5) % n;
            adj[base + 2] = (u + 13) % n;
        }
        return arg -> {
            int count = ((Integer) arg).intValue();
            boolean[] vis = new boolean[count];
            int[] qNode = new int[count];
            int[] qDepth = new int[count];
            int head = 0;
            int tail = 0;
            int acc = 0;
            vis[0] = true;
            qNode[tail] = 0;
            qDepth[tail] = 0;
            tail++;
            while (head < tail) {
                int node = qNode[head];
                int depth = qDepth[head];
                head++;
                int base = node * 3;
                for (int k = 0; k < 3; k++) {
                    int nxt = adj[base + k];
                    if (!vis[nxt]) {
                        vis[nxt] = true;
                        qNode[tail] = nxt;
                        qDepth[tail] = depth + 1;
                        tail++;
                    }
                }
                acc = (acc + node * 17 + depth * 31) % 1000003;
            }
            return acc;
        };
    }
}

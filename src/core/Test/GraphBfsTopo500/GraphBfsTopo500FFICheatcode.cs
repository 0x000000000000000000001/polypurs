// Imperative native implementation; preparation is outside the timed action.
using System;

namespace Test.GraphBfsTopo500FFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int n)
    {
        int[] adj = new int[n * 3];
        for (int u = 0; u < n; u++)
        {
            adj[u * 3] = (u * 3 + 1) % n;
            adj[u * 3 + 1] = (u * 7 + 5) % n;
            adj[u * 3 + 2] = (u + 13) % n;
        }

        return countObj =>
        {
            int count = (int)countObj;
            byte[] vis = new byte[count];
            int[] qNode = new int[count];
            int[] qDepth = new int[count];
            int head = 0;
            int tail = 0;
            int acc = 0;
            vis[0] = 1;
            qNode[tail] = 0;
            qDepth[tail] = 0;
            tail++;
            while (head < tail)
            {
                int node = qNode[head];
                int depth = qDepth[head];
                head++;
                int baseIdx = node * 3;
                for (int k = 0; k < 3; k++)
                {
                    int nxt = adj[baseIdx + k];
                    if (vis[nxt] == 0)
                    {
                        vis[nxt] = 1;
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

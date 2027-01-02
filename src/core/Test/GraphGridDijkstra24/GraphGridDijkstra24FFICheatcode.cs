using System;

namespace Test.GraphGridDijkstra24FFICheatcode;

public static class FFI
{
    private const int ModVal = 1_000_003;
    private const int Inf = 1_000_000_000;

    public static Func<object, object> MakeAction(int size)
    {
        int fixtureSize = size < 0 ? 0 : size;
        int total0 = fixtureSize * fixtureSize;
        int[] weights = new int[total0];
        for (int i = 0; i < total0; i++)
        {
            weights[i] = 1 + (i * 29 + 13) % 19;
        }

        return countObj =>
        {
            int count = (int)countObj;
            int sz = count < 0 ? 0 : (count > fixtureSize ? fixtureSize : count);
            if (sz == 0) return 0;
            int total = sz * sz;
            int[] dist = new int[total];
            Array.Fill(dist, Inf);
            int[] hd = new int[total * 8];
            int[] hn = new int[total * 8];

            int w0 = weights[0];
            dist[0] = w0;
            hd[0] = w0;
            hn[0] = 0;
            int hsz = 1;

            Span<int> nbs = stackalloc int[4];
            while (hsz > 0)
            {
                int d = hd[0];
                int u = hn[0];
                hsz--;
                if (hsz > 0)
                {
                    hd[0] = hd[hsz];
                    hn[0] = hn[hsz];
                    int idx = 0;
                    while (true)
                    {
                        int l = idx * 2 + 1;
                        if (l >= hsz) break;
                        int s = (l + 1 < hsz && hd[l + 1] < hd[l]) ? l + 1 : l;
                        if (hd[s] < hd[idx])
                        {
                            (hd[idx], hd[s]) = (hd[s], hd[idx]);
                            (hn[idx], hn[s]) = (hn[s], hn[idx]);
                            idx = s;
                        }
                        else
                        {
                            break;
                        }
                    }
                }
                if (d > dist[u]) continue;

                int r = u / sz;
                int c = u % sz;
                int nn = 0;
                if (r > 0) nbs[nn++] = u - sz;
                if (r + 1 < sz) nbs[nn++] = u + sz;
                if (c > 0) nbs[nn++] = u - 1;
                if (c + 1 < sz) nbs[nn++] = u + 1;

                for (int k = 0; k < nn; k++)
                {
                    int v = nbs[k];
                    int nd = d + weights[v];
                    if (nd < dist[v])
                    {
                        dist[v] = nd;
                        int idx = hsz++;
                        hd[idx] = nd;
                        hn[idx] = v;
                        while (idx > 0)
                        {
                            int p = (idx - 1) >> 1;
                            if (hd[idx] < hd[p])
                            {
                                (hd[idx], hd[p]) = (hd[p], hd[idx]);
                                (hn[idx], hn[p]) = (hn[p], hn[idx]);
                                idx = p;
                            }
                            else
                            {
                                break;
                            }
                        }
                    }
                }
            }

            int acc = 0;
            for (int i = 0; i < total; i++)
            {
                acc = (acc * 7 + dist[i]) % ModVal;
            }
            return acc;
        };
    }
}

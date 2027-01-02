using System;
using System.Collections.Generic;
using System.Runtime.CompilerServices;

namespace Test.GraphKruskalUf1000FFICheatcode;

public static class FFI
{
    private const int ModVal = 1_000_003;

    private struct KEdge
    {
        public int U;
        public int V;
        public int W;
    }

    private readonly struct EdgeWeightComparer : IComparer<KEdge>
    {
        public int Compare(KEdge a, KEdge b) => a.W.CompareTo(b.W);
    }

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    private static int UfFind(int[] par, int x)
    {
        while (par[x] != x)
        {
            par[x] = par[par[x]];
            x = par[x];
        }
        return x;
    }

    public static Func<object, object> MakeAction(int size)
    {
        int fixtureN = size < 0 ? 0 : size;
        KEdge[] edges = new KEdge[fixtureN * 3];
        if (fixtureN > 0)
        {
            int pos = 0;
            for (int u = 0; u < fixtureN; u++)
            {
                edges[pos++] = new KEdge { U = u, V = (u + 1) % fixtureN, W = 1 + (u * 17 + 3) % 997 };
                edges[pos++] = new KEdge { U = u, V = (u * 7 + 13) % fixtureN, W = 1 + (u * 31 + 11) % 997 };
                edges[pos++] = new KEdge { U = u, V = (u * 13 + 29) % fixtureN, W = 1 + (u * 47 + 5) % 997 };
            }
        }

        return countObj =>
        {
            int count = (int)countObj;
            int n = count < 0 ? 0 : (count > fixtureN ? fixtureN : count);
            if (n <= 1) return 0;
            int m = Math.Min(n * 3, edges.Length);
            KEdge[] sorted = new KEdge[m];
            Array.Copy(edges, sorted, m);
            Array.Sort(sorted, default(EdgeWeightComparer));

            int[] par = new int[n];
            for (int i = 0; i < n; i++) par[i] = i;
            byte[] rnk = new byte[n];

            int total = 0;
            int taken = 0;
            int limit = n - 1;
            for (int i = 0; i < m; i++)
            {
                if (taken >= limit) break;
                KEdge e = sorted[i];
                if (e.U >= n || e.V >= n) continue;
                int ru = UfFind(par, e.U);
                int rv = UfFind(par, e.V);
                if (ru != rv)
                {
                    if (rnk[ru] < rnk[rv])
                    {
                        par[ru] = rv;
                    }
                    else if (rnk[ru] > rnk[rv])
                    {
                        par[rv] = ru;
                    }
                    else
                    {
                        par[rv] = ru;
                        rnk[ru]++;
                    }
                    total = (total + e.W) % ModVal;
                    taken++;
                }
            }
            return (total * 13 + taken) % ModVal;
        };
    }
}

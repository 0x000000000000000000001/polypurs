// FP-style native implementation; preparation is outside the timed action.
using System;
using System.Collections.Generic;

namespace Test.GraphBfsTopo500FFI;

public static class FFI
{
    private sealed record QNode(int Node, int Depth, QNode Tail);

    public static Func<object, object> MakeAction(int n)
    {
        var graph = new Dictionary<int, int[]>(n);
        for (int u = 0; u < n; u++)
        {
            graph[u] = new[] { (u * 3 + 1) % n, (u * 7 + 5) % n, (u + 13) % n };
        }

        return countObj =>
        {
            _ = (int)countObj;
            var visited = new HashSet<int> { 0 };
            QNode front = null;
            QNode back = new QNode(0, 0, null);
            int acc = 0;
            while (true)
            {
                if (front is null)
                {
                    if (back is null) break;
                    while (back is not null)
                    {
                        front = new QNode(back.Node, back.Depth, front);
                        back = back.Tail;
                    }
                }
                int node = front.Node;
                int depth = front.Depth;
                front = front.Tail;
                if (graph.TryGetValue(node, out int[] nbrs))
                {
                    foreach (int next in nbrs)
                    {
                        if (visited.Add(next))
                        {
                            back = new QNode(next, depth + 1, back);
                        }
                    }
                }
                acc = (acc + node * 17 + depth * 31) % 1000003;
            }
            return acc;
        };
    }
}

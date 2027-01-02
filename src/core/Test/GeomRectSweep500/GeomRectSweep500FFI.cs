using System;
using System.Collections.Immutable;
using System.Linq;

namespace Test.GeomRectSweep500FFI;

public static class FFI
{
    private const int ModVal = 1_000_003;

    private readonly record struct Event(int X, int Y1, int Y2, int Delta);

    private enum Color { Red, Black }

    private abstract record RBMap;
    private sealed record Leaf : RBMap;
    private sealed record RBNode(Color Color, RBMap Left, int Key, int Val, RBMap Right) : RBMap;

    private static readonly RBMap EmptyMap = new Leaf();

    private static RBMap Balance(Color color, RBMap left, int key, int val, RBMap right) =>
        (color, left, key, val, right) switch
        {
            (Color.Black, RBNode(Color.Red, RBNode(Color.Red, var a, var xk, var xv, var b), var lk, var lv, var lr), var k, var v, var r) =>
                new RBNode(Color.Red, new RBNode(Color.Black, a, xk, xv, b), lk, lv, new RBNode(Color.Black, lr, k, v, r)),
            (Color.Black, RBNode(Color.Red, var ll, var lk, var lv, RBNode(Color.Red, var b, var yk, var yv, var c)), var k, var v, var r) =>
                new RBNode(Color.Red, new RBNode(Color.Black, ll, lk, lv, b), yk, yv, new RBNode(Color.Black, c, k, v, r)),
            (Color.Black, var l, var k, var v, RBNode(Color.Red, RBNode(Color.Red, var b, var yk, var yv, var c), var rk, var rv, var rr)) =>
                new RBNode(Color.Red, new RBNode(Color.Black, l, k, v, b), yk, yv, new RBNode(Color.Black, c, rk, rv, rr)),
            (Color.Black, var l, var k, var v, RBNode(Color.Red, var rl, var rk, var rv, RBNode(Color.Red, var c, var zk, var zv, var d))) =>
                new RBNode(Color.Red, new RBNode(Color.Black, l, k, v, rl), rk, rv, new RBNode(Color.Black, c, zk, zv, d)),
            _ => new RBNode(color, left, key, val, right)
        };

    private static RBMap Ins(RBMap t, int k, int v) =>
        t is RBNode n
            ? k < n.Key
                ? Balance(n.Color, Ins(n.Left, k, v), n.Key, n.Val, n.Right)
                : k > n.Key
                    ? Balance(n.Color, n.Left, n.Key, n.Val, Ins(n.Right, k, v))
                    : new RBNode(n.Color, n.Left, k, v, n.Right)
            : new RBNode(Color.Red, EmptyMap, k, v, EmptyMap);

    private static RBMap MapInsert(RBMap t, int k, int v) =>
        Ins(t, k, v) is RBNode n
            ? new RBNode(Color.Black, n.Left, n.Key, n.Val, n.Right)
            : EmptyMap;

    private static int MapGet(RBMap t, int k)
    {
        while (t is RBNode n)
        {
            if (k < n.Key) t = n.Left;
            else if (k > n.Key) t = n.Right;
            else return n.Val;
        }
        return 0;
    }

    private static int Mod(int a, int m)
    {
        int r = a % m;
        return r < 0 ? r + m : r;
    }

    private static Event[] MergeSort(ReadOnlySpan<Event> events)
    {
        if (events.Length <= 1) return events.ToArray();
        int mid = events.Length / 2;
        Event[] left = MergeSort(events.Slice(0, mid));
        Event[] right = MergeSort(events.Slice(mid));
        Event[] merged = new Event[events.Length];
        int i = 0, j = 0, k = 0;
        while (i < left.Length && j < right.Length)
        {
            merged[k++] = left[i].X <= right[j].X ? left[i++] : right[j++];
        }
        while (i < left.Length) merged[k++] = left[i++];
        while (j < right.Length) merged[k++] = right[j++];
        return merged;
    }

    public static Func<object, object> MakeAction(int size)
    {
        int rectCount = size < 0 ? 0 : size;
        var events = Enumerable.Range(0, rectCount)
            .SelectMany(i =>
            {
                int x1 = Mod(i * 37 + 11, 420);
                int y1 = Mod(i * 53 + 7, 420);
                int w = 10 + Mod(i * 19 + 3, 70);
                int h = 10 + Mod(i * 23 + 5, 70);
                return new[]
                {
                    new Event(x1, y1, y1 + h, 1),
                    new Event(x1 + w, y1, y1 + h, -1)
                };
            })
            .ToImmutableArray();

        return countObj =>
        {
            int count = (int)countObj;
            int c = count < 0 ? 0 : count;
            int m = Math.Min(c * 2, events.Length);
            Event[] sorted = MergeSort(events.AsSpan().Slice(0, m));
            var (_, _, area, _) = sorted.Aggregate(
                (PrevX: 0, Active: 0, Area: 0, Cover: EmptyMap),
                (st, ev) =>
                {
                    int dx = ev.X - st.PrevX;
                    int areaNext = Mod(st.Area + dx * st.Active, ModVal);
                    var (activeNext, coverNext) = Enumerable.Range(ev.Y1, ev.Y2 - ev.Y1).Aggregate(
                        (Active: st.Active, Cover: st.Cover),
                        (inner, y) =>
                        {
                            int cur = MapGet(inner.Cover, y);
                            int nxt = cur + ev.Delta;
                            RBMap cov2 = MapInsert(inner.Cover, y, nxt);
                            int act2 = cur == 0 && nxt > 0
                                ? inner.Active + 1
                                : (cur > 0 && nxt == 0 ? inner.Active - 1 : inner.Active);
                            return (act2, cov2);
                        });
                    return (ev.X, activeNext, areaNext, coverNext);
                });
            return area;
        };
    }
}

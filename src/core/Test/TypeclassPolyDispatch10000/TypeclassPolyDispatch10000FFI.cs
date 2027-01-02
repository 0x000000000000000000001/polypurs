// FP-style native implementation; preparation is outside the timed action.
using System;
using System.Linq;

namespace Test.TypeclassPolyDispatch10000FFI;

public static class FFI
{
    private sealed record Pair(int X, int Y);

    private static int PolyStep<T>(
        Func<T, T, bool> ge,
        Func<T, T, T> add,
        Func<T, T, T> mul,
        T zero,
        T one,
        Func<T, int> toInt,
        T thr,
        T[] xs) =>
        toInt(xs.Aggregate(zero, (acc, x) => ge(x, thr) ? add(acc, x) : add(mul(acc, one), x))) % 1000003;

    public static Func<object, object> MakeAction(int size)
    {
        int[] ints = Enumerable.Range(0, size).Select(i => (i * 13 + 5) % 97).ToArray();
        double[] nums = Enumerable.Range(0, size).Select(i => (i % 2 == 0 ? 1.5 : 0.5) + (i % 5 == 0 ? 2.0 : 0.25)).ToArray();
        Pair[] pairs = Enumerable.Range(0, size).Select(i => new Pair(i % 53, (i * 7) % 41)).ToArray();

        return countObj =>
        {
            _ = (int)countObj;
            int s1 = PolyStep<int>((a, b) => a >= b, (a, b) => a + b, (a, b) => a * b, 0, 1, x => x, 40, ints);
            int s2 = PolyStep<double>((a, b) => a >= b, (a, b) => a + b, (a, b) => a * b, 0.0, 1.0, x => (int)Math.Floor(x), 1.0, nums);
            int s3 = PolyStep<int>((a, b) => a >= b, (a, b) => a + b, (a, b) => a * b, 0, 1, x => x, 40, ints);
            int s4 = PolyStep<Pair>(
                (a, b) => a.X != b.X ? a.X > b.X : a.Y >= b.Y,
                (a, b) => new Pair((a.X + b.X) % 1000003, (a.Y + b.Y) % 1000003),
                (a, b) => new Pair((a.X * b.X) % 1000003, (a.Y * b.Y) % 1000003),
                new Pair(0, 0),
                new Pair(1, 1),
                p => p.X + p.Y,
                new Pair(20, 10),
                pairs);
            return (s1 + s2 + s3 + s4) % 1000003;
        };
    }
}

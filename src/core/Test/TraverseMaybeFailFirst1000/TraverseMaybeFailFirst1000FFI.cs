using System;
using System.Linq;

namespace Test.TraverseMaybeFailFirst1000FFI;

public static class FFI
{
    private readonly struct Maybe<T>
    {
        public readonly bool HasValue;
        public readonly T Value;

        private Maybe(bool hasValue, T value)
        {
            HasValue = hasValue;
            Value = value;
        }

        public static Maybe<T> Nothing => new Maybe<T>(false, default);
        public static Maybe<T> Just(T value) => new Maybe<T>(true, value);
    }

    private static Maybe<TB> MapMaybe<TA, TB>(Func<TA, TB> f, Maybe<TA> m) =>
        m.HasValue ? Maybe<TB>.Just(f(m.Value)) : Maybe<TB>.Nothing;

    private static Maybe<TB> ApplyMaybe<TA, TB>(Maybe<Func<TA, TB>> mf, Maybe<TA> mx) =>
        mf.HasValue && mx.HasValue ? Maybe<TB>.Just(mf.Value(mx.Value)) : Maybe<TB>.Nothing;

    private static int[] Array1(int a) => new[] { a };
    private static Func<int, int[]> Array2(int a) => b => new[] { a, b };
    private static Func<int, Func<int, int[]>> Array3(int a) => b => c => new[] { a, b, c };

    private static Func<int[], int[]> Concat2(int[] left) => right =>
    {
        int[] result = new int[left.Length + right.Length];
        Array.Copy(left, 0, result, 0, left.Length);
        Array.Copy(right, 0, result, left.Length, right.Length);
        return result;
    };

    // Match Data.Traversable.traverseArrayImpl: both branches evaluate even after Nothing.
    private static Maybe<int[]> Traverse(Func<int, Maybe<int>> f, int[] values, int count)
    {
        Maybe<int[]> Go(int bottom, int top)
        {
            switch (top - bottom)
            {
                case 0:
                    return Maybe<int[]>.Just(Array.Empty<int>());
                case 1:
                    return MapMaybe(Array1, f(values[bottom]));
                case 2:
                    return ApplyMaybe(MapMaybe(Array2, f(values[bottom])), f(values[bottom + 1]));
                case 3:
                    return ApplyMaybe(
                        ApplyMaybe(MapMaybe(Array3, f(values[bottom])), f(values[bottom + 1])),
                        f(values[bottom + 2]));
                default:
                    int pivot = bottom + ((top - bottom) / 4) * 2;
                    return ApplyMaybe(MapMaybe(Concat2, Go(bottom, pivot)), Go(pivot, top));
            }
        }
        return Go(0, count);
    }

    private static int WeightedChecksum(int[] values) =>
        values.Aggregate(
            (Index: 0, Total: 0),
            (acc, value) => (acc.Index + 1, acc.Total + (1 + (acc.Index & 1)) * value),
            acc => acc.Total);

    public static Func<object, object> MakeAction(int size)
    {
        int[] input = Enumerable.Range(1, size).ToArray();
        return countObj =>
        {
            int n = Math.Clamp((int)countObj, 0, input.Length);
            int rejected = 1;
            Maybe<int[]> result = Traverse(
                value => value == rejected ? Maybe<int>.Nothing : Maybe<int>.Just(value + 1),
                input,
                n);
            return result.HasValue ? WeightedChecksum(result.Value) : -1;
        };
    }
}

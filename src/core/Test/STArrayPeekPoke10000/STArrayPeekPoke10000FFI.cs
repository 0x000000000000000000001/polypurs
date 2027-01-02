using System;
using System.Linq;

namespace Test.STArrayPeekPoke10000FFI;

public static class FFI
{
    private static T RunST<T>(Func<T> action) => action();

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
            int[] updated = RunST(() =>
            {
                int[] arr = input.Take(n).ToArray();
                Func<int, Func<int?>> peek = i => () => (i >= 0 && i < arr.Length) ? arr[i] : null;
                Func<int, int, Func<bool>> poke = (i, v) => () =>
                {
                    if (i >= 0 && i < arr.Length)
                    {
                        arr[i] = v;
                        return true;
                    }
                    return false;
                };
                for (int i = 0; i < n; i++)
                {
                    int? v = peek(i)();
                    if (v.HasValue) poke(i, v.Value + 1)();
                }
                return arr;
            });
            return WeightedChecksum(updated);
        };
    }
}

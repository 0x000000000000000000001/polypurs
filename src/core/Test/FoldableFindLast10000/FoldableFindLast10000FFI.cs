// FP-style native implementation; preparation is outside the timed action.
using System;
using System.Linq;

namespace Test.FoldableFindLast10000FFI;

public static class FFI
{
    private static int? FindFirst(int[] xs, Func<int, bool> pred)
    {
        foreach (int x in xs)
        {
            if (pred(x)) return x;
        }
        return null;
    }

    public static Func<object, object> MakeAction(int size)
    {
        int[] input = Enumerable.Range(1, size).ToArray();
        return countObj =>
        {
            int count = (int)countObj;
            int[] xs = count == input.Length ? input : input.Take(count).ToArray();
            int? a = FindFirst(xs, x => x == 9999);
            int? b = FindFirst(xs, x => x == -1);
            return (a ?? 0) + (b ?? -1);
        };
    }
}

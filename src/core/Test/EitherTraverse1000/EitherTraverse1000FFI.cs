// FP-style native implementation; preparation is outside the timed action.
using System;
using System.Collections.Generic;
using System.Linq;

namespace Test.EitherTraverse1000FFI;

public static class FFI
{
    private sealed record EitherResult(bool Ok, int[] Val, string Err);

    private static EitherResult TraverseEither(int[] arr, int limit)
    {
        var outList = new List<int>(arr.Length);
        foreach (int x in arr)
        {
            if (x > limit) return new EitherResult(false, null, "overflow");
            outList.Add(x * 3 + 1);
        }
        return new EitherResult(true, outList.ToArray(), null);
    }

    public static Func<object, object> MakeAction(int size)
    {
        int[] xs = Enumerable.Range(1, size).ToArray();
        return countObj =>
        {
            _ = (int)countObj;
            EitherResult r1 = TraverseEither(xs, 2000);
            int s1 = r1.Ok ? r1.Val.Aggregate(0, (a, b) => (a + b) % 1000003) : -1;
            EitherResult r2 = TraverseEither(xs, 950);
            int s2 = r2.Ok ? r2.Val.Length : 77;
            return s1 + s2;
        };
    }
}

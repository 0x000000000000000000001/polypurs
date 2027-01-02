using System;
using System.Collections.Generic;
using System.Linq;

namespace Test.ArraySTPush10000FFI;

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
        return countObj =>
        {
            int count = (int)countObj;
            int[] built = RunST(() =>
            {
                var arr = new List<int>();
                Func<int, Action> push = v => () => arr.Add(v);
                for (int i = 1; i <= count; i++) push(i)();
                return arr.ToArray();
            });
            return WeightedChecksum(built);
        };
    }
}

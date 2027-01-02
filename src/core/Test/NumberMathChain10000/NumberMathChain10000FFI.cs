// FP-style native implementation; preparation is outside the timed action.
using System;
using System.Linq;

namespace Test.NumberMathChain10000FFI;

public static class FFI
{
    private static double Step(int i, double acc)
    {
        double x = i * 0.001 + 1.0;
        return acc + Math.Sqrt(Math.Abs(Math.Sin(x)) + Math.Abs(Math.Cos(x)) + 1.0);
    }

    public static Func<object, object> MakeAction(int _size)
    {
        return countObj =>
        {
            int count = (int)countObj;
            double acc = Enumerable.Range(0, count).Aggregate(0.0, (a, i) => Step(i, a));
            return (int)Math.Floor(acc * 100.0);
        };
    }
}

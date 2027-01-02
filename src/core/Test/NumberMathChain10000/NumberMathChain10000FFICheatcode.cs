// Imperative native implementation; preparation is outside the timed action.
using System;

namespace Test.NumberMathChain10000FFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int _size)
    {
        return countObj =>
        {
            int count = (int)countObj;
            double acc = 0.0;
            for (int i = 0; i < count; i++)
            {
                double x = i * 0.001 + 1.0;
                acc += Math.Sqrt(Math.Abs(Math.Sin(x)) + Math.Abs(Math.Cos(x)) + 1.0);
            }
            return (int)Math.Floor(acc * 100.0);
        };
    }
}

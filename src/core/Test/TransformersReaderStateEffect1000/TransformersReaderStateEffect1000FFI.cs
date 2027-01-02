// FP-style native implementation; preparation is outside the timed action.
using System;

namespace Test.TransformersReaderStateEffect1000FFI;

public static class FFI
{
    private sealed class IntRef
    {
        public int V;
        public IntRef(int v) { V = v; }
    }

    private sealed record AppEnv(int Mul, int Bias, int Mask, IntRef Ref);

    private static int StepApp(AppEnv env, int s, int i)
    {
        int cur = unchecked(s * env.Mul + env.Bias + i) & env.Mask;
        if (i % 4 == 0)
        {
            env.Ref.V = unchecked(env.Ref.V + cur) & env.Mask;
        }
        return cur;
    }

    public static Func<object, object> MakeAction(int _size)
    {
        return countObj =>
        {
            int count = (int)countObj;
            var cell = new IntRef(7);
            var env = new AppEnv(1103515245, 12345, 1048575, cell);
            int st = 1;
            for (int i = 0; i < count; i++)
            {
                st = StepApp(env, st, i);
            }
            return unchecked(st + cell.V) & env.Mask;
        };
    }
}

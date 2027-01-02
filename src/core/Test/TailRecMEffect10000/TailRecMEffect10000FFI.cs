// FP-style native implementation; preparation is outside the timed action.
using System;

namespace Test.TailRecMEffect10000FFI;

public static class FFI
{
    private sealed class IntRef
    {
        public int V;
        public IntRef(int v) { V = v; }
    }

    private sealed record StepOut(bool Done, int Val, int Next);

    public static Func<object, object> MakeAction(int _size)
    {
        return countObj =>
        {
            int count = (int)countObj;
            var cell = new IntRef(1);
            Func<int, StepOut> step = i =>
            {
                if (i >= count) return new StepOut(true, cell.V, 0);
                cell.V = (cell.V * 3 + i + 7) % 1000003;
                return new StepOut(false, 0, i + 1);
            };
            int cur = 0;
            while (true)
            {
                StepOut r = step(cur);
                if (r.Done) return r.Val;
                cur = r.Next;
            }
        };
    }
}

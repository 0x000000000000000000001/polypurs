// FP-style native implementation; preparation is outside the timed action.
using System;

namespace Test.TailRecMEither10000FFI;

public static class FFI
{
    private sealed record LoopState(int I, int A, int B);
    private sealed record StepOut(bool Ok, bool Done, int Val, LoopState Next);

    private static StepOut Step(int n, LoopState st)
    {
        if (st.I >= n) return new StepOut(true, true, (st.A * 7 + st.B * 13) % 1000003, null);
        if (st.A < 0) return new StepOut(false, false, 0, null);
        return new StepOut(
            true,
            false,
            0,
            new LoopState(
                st.I + 1,
                (st.A + st.B + st.I) % 1000003,
                (st.B * 3 + st.A + 1) % 1000003));
    }

    public static Func<object, object> MakeAction(int _size)
    {
        return countObj =>
        {
            int count = (int)countObj;
            var st = new LoopState(0, 1, 2);
            while (true)
            {
                StepOut r = Step(count, st);
                if (!r.Ok) return -1;
                if (r.Done) return r.Val;
                st = r.Next;
            }
        };
    }
}

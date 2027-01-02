// FP-style native implementation; preparation is outside the timed action.
using System;
using System.Linq;

namespace Test.TransformersStateExceptEval1000FFI;

public static class FFI
{
    private sealed record VmState(int R0, int R1, int Acc);
    private sealed record StepResult(bool Ok, VmState St, string Err);

    private static StepResult StepVm(VmState st, int op)
    {
        int kind = op % 5;
        if (kind == 0)
        {
            return new StepResult(true, new VmState((st.R0 + op * 3 + 7) % 1000003, st.R1, (st.Acc + st.R0) % 1000003), null);
        }
        if (kind == 1)
        {
            return new StepResult(true, new VmState(st.R0, (st.R1 + st.R0 + 11) % 1000003, (st.Acc + st.R1) % 1000003), null);
        }
        if (kind == 2)
        {
            return new StepResult(true, new VmState((st.R0 * 3 + st.R1 + 1) % 1000003, st.R1, st.Acc), null);
        }
        if (kind == 3)
        {
            StepResult inner = op % 15 == 3
                ? new StepResult(false, st, "trap")
                : new StepResult(true, st with { Acc = (st.Acc + op) % 1000003 }, null);
            return inner.Ok ? inner : new StepResult(true, st with { Acc = (st.Acc + 17) % 1000003 }, null);
        }
        return new StepResult(true, new VmState(st.R1, st.R0, (st.Acc + st.R0 + st.R1) % 1000003), null);
    }

    public static Func<object, object> MakeAction(int size)
    {
        int[] ops = Enumerable.Range(0, size).Select(i => (i * 37 + 13) % 997).ToArray();
        return countObj =>
        {
            int count = (int)countObj;
            int[] slice = count == ops.Length ? ops : ops.Take(count).ToArray();
            StepResult res = slice.Aggregate(
                new StepResult(true, new VmState(42, 43, 0), null),
                (acc, op) => acc.Ok ? StepVm(acc.St, op) : acc);
            return res.Ok ? (res.St.Acc + res.St.R0 * 7 + res.St.R1 * 13) % 1000003 : -1;
        };
    }
}

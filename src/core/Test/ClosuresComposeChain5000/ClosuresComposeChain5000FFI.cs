// FP-style native implementation; preparation is outside the timed action.
using System;
using System.Linq;

namespace Test.ClosuresComposeChain5000FFI;

public static class FFI
{
    private sealed record Stage(int A, int B, int C);

    private static Func<int, int> MakeStage(Stage cfg) =>
        x => ((x * cfg.A + cfg.B) ^ cfg.C) & 1048575;

    public static Func<object, object> MakeAction(int size)
    {
        Stage[] stages = Enumerable.Range(0, size)
            .Select(i => new Stage((i * 7 + 3) % 19 + 1, (i * 13 + 5) % 97, (i * 29 + 11) % 251))
            .ToArray();

        return countObj =>
        {
            _ = (int)countObj;
            Func<int, int> pipeline = stages.Aggregate<Stage, Func<int, int>>(
                x => x,
                (accFn, cfg) =>
                {
                    Func<int, int> f = MakeStage(cfg);
                    return x => f(accFn(x));
                });
            int acc = 7;
            for (int k = 10; k > 0; k--)
            {
                acc = (acc + pipeline(acc + k)) % 1000003;
            }
            return acc;
        };
    }
}

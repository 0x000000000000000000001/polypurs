// FP-style native implementation; preparation is outside the timed action.
using System;
using System.Collections.Generic;

namespace Test.RecordBuilderRowOps1000FFI;

public static class FFI
{
    private sealed record ExpectedRec(int A, string B, int Count, int Extra, string Tag);

    public static Func<object, object> MakeAction(int _size)
    {
        var baseRec = new Dictionary<string, object>(4, StringComparer.Ordinal)
        {
            ["a"] = 10,
            ["b"] = "alpha",
            ["c"] = 99,
            ["d"] = true,
        };

        return countObj =>
        {
            int count = (int)countObj;
            int acc = 0;
            for (int i = 0; i < count; i++)
            {
                var r = new Dictionary<string, object>(baseRec, StringComparer.Ordinal);
                r["tag"] = "v1";
                r.Remove("d");
                r["count"] = r["c"];
                r.Remove("c");
                r["a"] = (int)r["a"] + i;
                r["extra"] = i * 3 + 1;

                var exp = new ExpectedRec(10 + i, "alpha", 99, i * 3 + 1, "v1");
                int rA = (int)r["a"];
                int rExtra = (int)r["extra"];
                int eq = (rA == exp.A
                    && string.Equals((string)r["b"], exp.B, StringComparison.Ordinal)
                    && (int)r["count"] == exp.Count
                    && rExtra == exp.Extra
                    && string.Equals((string)r["tag"], exp.Tag, StringComparison.Ordinal)) ? 1 : 0;
                acc = (acc + rA + rExtra + eq) % 1000003;
            }
            return acc;
        };
    }
}

// Imperative native implementation; preparation is outside the timed action.
using System;

namespace Test.RecordBuilderRowOps1000FFICheatcode;

public static class FFI
{
    private readonly struct BuiltRec
    {
        public readonly int A;
        public readonly string B;
        public readonly int Count;
        public readonly int Extra;
        public readonly string Tag;

        public BuiltRec(int a, string b, int count, int extra, string tag)
        {
            A = a;
            B = b;
            Count = count;
            Extra = extra;
            Tag = tag;
        }
    }

    public static Func<object, object> MakeAction(int _size)
    {
        const int baseA = 10;
        const string baseB = "alpha";
        const int baseC = 99;
        return countObj =>
        {
            int count = (int)countObj;
            int acc = 0;
            for (int i = 0; i < count; i++)
            {
                var built = new BuiltRec(baseA + i, baseB, baseC, i * 3 + 1, "v1");
                var exp = new BuiltRec(baseA + i, baseB, baseC, i * 3 + 1, "v1");
                int eq = (built.A == exp.A
                    && string.Equals(built.B, exp.B, StringComparison.Ordinal)
                    && built.Count == exp.Count
                    && built.Extra == exp.Extra
                    && string.Equals(built.Tag, exp.Tag, StringComparison.Ordinal)) ? 1 : 0;
                acc = (acc + built.A + built.Extra + eq) % 1000003;
            }
            return acc;
        };
    }
}

// FP-style native implementation; preparation is outside the timed action.
using System;
using System.Linq;

namespace Test.StringCharEnumFold2000FFI;

public static class FFI
{
    private static int TransformCode(int code) =>
        (code >= 97 && code <= 122) ? code - 32 :
        (code >= 65 && code <= 90) ? code + 32 :
        (code >= 224 && code <= 246) ? code - 32 : code;

    public static Func<object, object> MakeAction(int reps)
    {
        string big = string.Concat(Enumerable.Repeat("Hello_World_0123_\u00E9\u00E0\u00FC_PureScript_", reps));
        return countObj =>
        {
            _ = (int)countObj;
            string rebuilt = new string(big.Select(c => (char)TransformCode(c)).ToArray());
            int hash = rebuilt.Aggregate(0, (h, c) => (h * 31 + c) % 1000003);
            return (hash + rebuilt.Length) % 1000003;
        };
    }
}

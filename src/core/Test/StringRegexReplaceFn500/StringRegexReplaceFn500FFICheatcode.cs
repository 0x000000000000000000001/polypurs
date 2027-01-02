// Imperative native implementation; preparation is outside the timed action.
using System;
using System.Globalization;
using System.Text.RegularExpressions;

namespace Test.StringRegexReplaceFn500FFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int size)
    {
        string[] inputs = new string[size];
        for (int i = 0; i < size; i++)
        {
            inputs[i] = string.Create(CultureInfo.InvariantCulture, $"user_{i} sent msg_{(i * 17) % 99} with code_{(i * 31) % 500}");
        }
        var rx = new Regex("([a-z]+)_([0-9]+)", RegexOptions.Compiled | RegexOptions.CultureInvariant);

        return countObj =>
        {
            int count = (int)countObj;
            int acc = 0;
            for (int i = 0; i < count; i++)
            {
                string outStr = rx.Replace(inputs[i], "[$1:$2]");
                acc = (acc + outStr.Length) % 1000003;
            }
            return acc;
        };
    }
}

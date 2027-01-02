// FP-style native implementation; preparation is outside the timed action.
using System;
using System.Globalization;
using System.Linq;
using System.Text.RegularExpressions;

namespace Test.StringRegexReplaceFn500FFI;

public static class FFI
{
    public static Func<object, object> MakeAction(int size)
    {
        string[] inputs = Enumerable.Range(0, size)
            .Select(i => string.Create(CultureInfo.InvariantCulture, $"user_{i} sent msg_{(i * 17) % 99} with code_{(i * 31) % 500}"))
            .ToArray();
        var rx = new Regex("([a-z]+)_([0-9]+)", RegexOptions.CultureInvariant);

        return countObj =>
        {
            _ = (int)countObj;
            return inputs.Aggregate(0, (acc, s) =>
                (acc + rx.Replace(s, m => "[" + m.Groups[1].Value + ":" + m.Groups[2].Value + "]").Length) % 1000003);
        };
    }
}

using System;
using System.Threading;

namespace Bench.Extended;

public static class FFI
{
    private static string _extendedResult = string.Empty;

    public static void ConsumeResult(string expected, string result)
    {
        Volatile.Write(ref _extendedResult, result);
        if (!string.Equals(result, expected, StringComparison.Ordinal))
        {
            throw new InvalidOperationException($"Unstable extended benchmark result: got {result}, expected {expected}");
        }
    }
}

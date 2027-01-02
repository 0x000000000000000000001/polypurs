// FP-style native implementation; preparation is outside the timed action.
using System;
using System.Linq;

namespace Test.IntBitsHash10000FFI;

public static class FFI
{
    private static int JsMul(int a, int b)
    {
        double p = (double)a * (double)b;
        ulong bits = BitConverter.DoubleToUInt64Bits(p);
        int exp = (int)((bits >> 52) & 0x7FFUL) - 1023;
        if (exp < 0) return 0;
        ulong mant = (bits & ((1UL << 52) - 1UL)) | (1UL << 52);
        uint u = exp <= 52
            ? (uint)(mant >> (52 - exp))
            : (exp < 84 ? (uint)(mant << (exp - 52)) : 0u);
        return (bits >> 63) != 0 ? unchecked(-(int)u) : unchecked((int)u);
    }

    private static int Mix32(int h, int x)
    {
        int h1 = JsMul(h ^ x, 16777619);
        int h2 = (h1 << 13) | (h1 >>> 19);
        return unchecked(JsMul(h2, 5) + 386429219) ^ (h2 >>> 16);
    }

    public static Func<object, object> MakeAction(int size)
    {
        int[] xs = Enumerable.Range(0, size)
            .Select(i => JsMul(i, -1640531535) ^ unchecked(i * 31 + 17))
            .ToArray();
        return countObj =>
        {
            _ = (int)countObj;
            return xs.Aggregate(-2128831035, Mix32) & 2147483647;
        };
    }
}

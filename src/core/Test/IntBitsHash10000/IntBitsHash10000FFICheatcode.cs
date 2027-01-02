// Imperative native implementation; preparation is outside the timed action.
using System;
using System.Runtime.CompilerServices;

namespace Test.IntBitsHash10000FFICheatcode;

public static class FFI
{
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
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

    public static Func<object, object> MakeAction(int size)
    {
        int[] xs = new int[size];
        for (int i = 0; i < size; i++)
        {
            xs[i] = JsMul(i, -1640531535) ^ unchecked(i * 31 + 17);
        }
        return countObj =>
        {
            int count = (int)countObj;
            int h = -2128831035;
            for (int i = 0; i < count; i++)
            {
                int h1 = JsMul(h ^ xs[i], 16777619);
                int h2 = (h1 << 13) | (h1 >>> 19);
                h = unchecked(JsMul(h2, 5) + 386429219) ^ (h2 >>> 16);
            }
            return h & 2147483647;
        };
    }
}

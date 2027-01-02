using System;
using System.Runtime.CompilerServices;

namespace Test.BitsBloomFilter5000FFICheatcode;

public static class FFI
{
    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    private static int H1(int x) =>
        unchecked((x * 26543 + 17) ^ (int)((uint)x >> 4)) & 16383;

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    private static int H2(int x) =>
        unchecked((x * 15973 + 97) ^ (int)((uint)x >> 6)) & 16383;

    [MethodImpl(MethodImplOptions.AggressiveInlining)]
    private static int H3(int x) =>
        unchecked((x * 31337 + 53) ^ (int)((uint)x >> 3)) & 16383;

    public static Func<object, object> MakeAction(int size)
    {
        return countObj =>
        {
            int count = (int)countObj;
            int n = count < 0 ? 0 : count;
            Span<ushort> words = stackalloc ushort[1024];
            words.Clear();

            for (int i = 0; i < n; i++)
            {
                int k = i * 2;
                int p1 = H1(k);
                int p2 = H2(k);
                int p3 = H3(k);
                words[p1 >> 4] |= (ushort)(1 << (p1 & 15));
                words[p2 >> 4] |= (ushort)(1 << (p2 & 15));
                words[p3 >> 4] |= (ushort)(1 << (p3 & 15));
            }

            int hits = 0;
            int limit = n * 2;
            for (int i = 0; i < limit; i++)
            {
                int p1 = H1(i);
                if ((words[p1 >> 4] & (1 << (p1 & 15))) == 0) continue;
                int p2 = H2(i);
                if ((words[p2 >> 4] & (1 << (p2 & 15))) == 0) continue;
                int p3 = H3(i);
                if ((words[p3 >> 4] & (1 << (p3 & 15))) != 0) hits++;
            }
            return hits;
        };
    }
}

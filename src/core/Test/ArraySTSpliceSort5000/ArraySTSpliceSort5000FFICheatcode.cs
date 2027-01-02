// Imperative native implementation; preparation is outside the timed action.
using System;

namespace Test.ArraySTSpliceSort5000FFICheatcode;

public static class FFI
{
    private static void Splice(ref int[] buf, ref int len, int start, int deleteCount, ReadOnlySpan<int> items)
    {
        int actualStart = start < 0 ? Math.Max(len + start, 0) : Math.Min(start, len);
        int actualDelete = Math.Clamp(deleteCount, 0, len - actualStart);
        int delta = items.Length - actualDelete;
        int newLen = len + delta;
        if (newLen > buf.Length)
        {
            Array.Resize(ref buf, Math.Max(buf.Length * 2, newLen));
        }
        int tailStart = actualStart + actualDelete;
        int tailCount = len - tailStart;
        if (delta != 0 && tailCount > 0)
        {
            Array.Copy(buf, tailStart, buf, actualStart + items.Length, tailCount);
        }
        for (int i = 0; i < items.Length; i++)
        {
            buf[actualStart + i] = items[i];
        }
        len = newLen;
    }

    public static Func<object, object> MakeAction(int size)
    {
        int[] xs = new int[size];
        for (int i = 0; i < size; i++)
        {
            xs[i] = (i * 79 + 17) % 5000;
        }
        return countObj =>
        {
            _ = (int)countObj;
            int len = xs.Length;
            int[] buf = new int[len + 128];
            Array.Copy(xs, buf, len);
            Span<int> ins3 = stackalloc int[3];
            for (int i = 0; i < 50; i++)
            {
                int idx = i * 50;
                ins3[0] = idx + 1;
                ins3[1] = idx + 2;
                ins3[2] = idx + 3;
                Splice(ref buf, ref len, idx, 2, ins3);
            }
            Span<int> ins2 = stackalloc int[2] { 999, 998 };
            Splice(ref buf, ref len, -5, 2, ins2);
            Span<int> ins1 = stackalloc int[1] { 777 };
            Splice(ref buf, ref len, 999999, 5, ins1);
            for (int i = 0; i < 500; i++)
            {
                buf[i * 7] = (i * 53 + 11) % 1000;
            }
            if (len >= buf.Length) Array.Resize(ref buf, len + 1);
            buf[len++] = 42;
            Array.Sort(buf, 0, len);
            int acc = 0;
            for (int i = 0; i < len; i++)
            {
                acc = (acc * 3 + buf[i]) % 1000003;
            }
            return acc;
        };
    }
}

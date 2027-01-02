using System;

namespace Test.AlgoSlidingWindow5000FFICheatcode;

public static class FFI
{
    private const int ModVal = 1_000_003;

    public static Func<object, object> MakeAction(int size)
    {
        int n0 = size < 0 ? 0 : size;
        int[] xs = new int[n0];
        for (int i = 0; i < n0; i++)
        {
            xs[i] = 1 + (i * 73 + 19) % 1000;
        }

        return countObj =>
        {
            int count = (int)countObj;
            int n = count < 0 ? 0 : (count > xs.Length ? xs.Length : count);
            const int k = 64;
            int[] deq = new int[n];
            int hd = 0;
            int tl = 0;
            int s1 = 0;

            for (int i = 0; i < n; i++)
            {
                int v = xs[i];
                if (hd < tl && i >= k && deq[hd] <= i - k) hd++;
                while (tl > hd && xs[deq[tl - 1]] <= v) tl--;
                deq[tl++] = i;
                if (i + 1 >= k)
                {
                    s1 = (s1 + xs[deq[hd]]) % ModVal;
                }
            }

            int[] stk = new int[n + 1];
            int sp = 0;
            int best = 0;
            for (int i = 0; i <= n; i++)
            {
                int h = i < n ? xs[i] : 0;
                while (sp > 0 && xs[stk[sp - 1]] > h)
                {
                    sp--;
                    int th = xs[stk[sp]];
                    int width = sp == 0 ? i : i - stk[sp - 1] - 1;
                    int area = th * width;
                    if (area > best) best = area;
                }
                stk[sp++] = i;
            }
            return (s1 + best) % ModVal;
        };
    }
}

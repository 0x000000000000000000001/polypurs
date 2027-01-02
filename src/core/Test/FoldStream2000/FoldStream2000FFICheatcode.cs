using System;

namespace Test.FoldStream2000FFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int size)
    {
        const int rounds = 40;

        return countObj =>
        {
            int count = (int)countObj;
            int len = count > 0 ? count : 0;
            int acc = 0;

            for (int r = 0; r < rounds; r++)
            {
                int sum = 0;
                int cnt = 0;
                int wIdx = 0;
                int wAcc = 0;
                bool empty = true;
                int lo = 0;
                int hi = 0;

                for (int k = 0; k < len; k++)
                {
                    int v = (k * 13 + acc + 7) % 1009;
                    if (v % 3 == 0 || v % 7 == 0) continue;
                    int a = (v * 5 + 11) % 10007;
                    sum = (sum + a) % 1000003;
                    cnt++;
                    wAcc = (wAcc + a * ((wIdx % 17) + 1)) % 1000003;
                    wIdx++;
                    if (empty)
                    {
                        empty = false;
                        lo = a;
                        hi = a;
                    }
                    else
                    {
                        if (a < lo) lo = a;
                        if (a > hi) hi = a;
                    }
                }

                int res = (sum + cnt * 17 + wAcc * 3 + (hi - lo)) % 1000003;
                acc = (acc + res) % 1000003;
            }
            return acc;
        };
    }
}

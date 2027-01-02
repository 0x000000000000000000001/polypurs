// Imperative native implementation; preparation is outside the timed action.
using System;
using System.Globalization;

namespace Test.IntFromStringLoop1000FFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int size)
    {
        string[] samples = new string[size];
        for (int i = 0; i < size; i++)
        {
            int r = i & 3;
            if (r == 0) samples[i] = (i * 13 + 7).ToString(CultureInfo.InvariantCulture);
            else if (r == 1) samples[i] = (-(i * 7 + 3)).ToString(CultureInfo.InvariantCulture);
            else if (r == 2) samples[i] = "notanint" + i.ToString(CultureInfo.InvariantCulture);
            else samples[i] = (i * 5 + 11).ToString(CultureInfo.InvariantCulture);
        }

        return countObj =>
        {
            int count = (int)countObj;
            int acc = 0;
            for (int i = 0; i < count; i++)
            {
                ReadOnlySpan<char> s = samples[i].AsSpan();
                int j = 0;
                bool neg = false;
                if (s.Length > 0 && s[0] == '-')
                {
                    neg = true;
                    j = 1;
                }
                bool ok = j < s.Length;
                int val = 0;
                for (; j < s.Length; j++)
                {
                    int d = s[j] - '0';
                    if ((uint)d > 9u)
                    {
                        ok = false;
                        break;
                    }
                    val = val * 10 + d;
                }
                acc = unchecked(acc + (ok ? (neg ? -val : val) : -1));
            }
            return acc;
        };
    }
}

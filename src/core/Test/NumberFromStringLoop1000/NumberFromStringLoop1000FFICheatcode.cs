// Imperative native implementation; preparation is outside the timed action.
using System;
using System.Globalization;

namespace Test.NumberFromStringLoop1000FFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int size)
    {
        string[] samples = new string[size];
        for (int i = 0; i < size; i++)
        {
            int r = i & 3;
            if (r == 0) samples[i] = (i % 97).ToString(CultureInfo.InvariantCulture) + ".25";
            else if (r == 1) samples[i] = "-" + ((i % 53) + 1).ToString(CultureInfo.InvariantCulture) + ".5";
            else if (r == 2) samples[i] = ((i % 9) + 1).ToString(CultureInfo.InvariantCulture) + ".5e2";
            else samples[i] = "badnum" + i.ToString(CultureInfo.InvariantCulture);
        }

        return countObj =>
        {
            int count = (int)countObj;
            double total = 0.0;
            for (int i = 0; i < count; i++)
            {
                if (double.TryParse(samples[i].AsSpan(), NumberStyles.Float, CultureInfo.InvariantCulture, out double v) && double.IsFinite(v))
                {
                    total += v;
                }
                else
                {
                    total -= 1.0;
                }
            }
            return (int)Math.Floor(total * 100.0);
        };
    }
}

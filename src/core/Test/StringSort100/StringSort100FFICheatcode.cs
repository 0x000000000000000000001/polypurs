// Imperative native implementation; preparation is outside the timed action.
using System;
using System.Globalization;

namespace Test.StringSort100FFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int size)
    {
        string[] words = new string[size];
        for (int i = 0; i < size; i++)
        {
            words[i] = "word_" + ((i * 73 + 19) % 97).ToString(CultureInfo.InvariantCulture) + "_" + i.ToString(CultureInfo.InvariantCulture);
        }
        return countObj =>
        {
            int count = (int)countObj;
            string[] xs = new string[count];
            Array.Copy(words, xs, count);
            Array.Sort(xs, StringComparer.Ordinal);
            int acc = 0;
            for (int idx = 0; idx < count; idx++)
            {
                string s = xs[idx];
                acc = unchecked(acc + (1 + (idx % 3)) * (s.Length * 17 + s[5]));
            }
            return acc;
        };
    }
}

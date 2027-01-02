// Imperative native implementation; preparation is outside the timed action.
using System;
using System.Globalization;
using System.Text;

namespace Test.RecordMergeShow1000FFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int _size)
    {
        const int lA = 1;
        const string lB = "hello";
        const bool lC = true;
        const int rD = 42;
        const string rE = "world";
        const int rF = 7;
        return countObj =>
        {
            int count = (int)countObj;
            var sb = new StringBuilder(64);
            int acc = 0;
            for (int i = 0; i < count; i++)
            {
                sb.Clear();
                sb.Append("{ a: ");
                sb.Append((lA + i).ToString(CultureInfo.InvariantCulture));
                sb.Append(", b: \"");
                sb.Append(lB);
                sb.Append("\", c: ");
                sb.Append(lC ? "true" : "false");
                sb.Append(", d: ");
                sb.Append(rD.ToString(CultureInfo.InvariantCulture));
                sb.Append(", e: \"");
                sb.Append(rE);
                sb.Append("\", f: ");
                sb.Append((rF + i).ToString(CultureInfo.InvariantCulture));
                sb.Append(" }");
                acc = unchecked(acc + sb.Length);
            }
            return acc;
        };
    }
}

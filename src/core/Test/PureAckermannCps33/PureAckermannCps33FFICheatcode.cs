using System;

namespace Test.PureAckermannCps33FFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int size)
    {
        return countObj =>
        {
            int[] stack = new int[128];
            int sp = 0;
            stack[sp++] = (int)countObj;
            int n = 3;
            while (sp > 0)
            {
                int m = stack[--sp];
                if (m == 0)
                {
                    n++;
                }
                else if (n == 0)
                {
                    if (sp == stack.Length) Array.Resize(ref stack, stack.Length * 2);
                    stack[sp++] = m - 1;
                    n = 1;
                }
                else
                {
                    if (sp + 2 > stack.Length) Array.Resize(ref stack, stack.Length * 2);
                    stack[sp++] = m - 1;
                    stack[sp++] = m;
                    n--;
                }
            }
            return n;
        };
    }
}

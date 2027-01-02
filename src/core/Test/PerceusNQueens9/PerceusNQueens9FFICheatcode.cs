using System;

namespace Test.PerceusNQueens9FFICheatcode;

public static class FFI
{
    private static int Solve(int n, int row, Span<int> placed)
    {
        if (row == n)
        {
            return 1;
        }
        int count = 0;
        for (int q = 1; q <= n; q++)
        {
            bool ok = true;
            for (int i = 0; i < row; i++)
            {
                int d = row - i;
                int p = placed[i];
                if (p == q || p == q + d || p == q - d)
                {
                    ok = false;
                    break;
                }
            }
            if (ok)
            {
                placed[row] = q;
                count += Solve(n, row + 1, placed);
            }
        }
        return count;
    }

    public static Func<object, object> MakeAction(int size)
    {
        return countObj =>
        {
            int n = (int)countObj;
            if (n < 0) n = 0;
            Span<int> placed = n <= 32 ? stackalloc int[32] : new int[n];
            return Solve(n, 0, placed);
        };
    }
}

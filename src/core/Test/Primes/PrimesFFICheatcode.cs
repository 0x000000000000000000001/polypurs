namespace Test.PrimesFFICheatcode;

public static class FFI
{
    public static int RunPrimesFFICheatcode(int n)
    {
        if (n < 2) return 0;
        bool[] composite = new bool[n + 1];
        for (int p = 2; p <= n / p; p++)
        {
            if (!composite[p])
            {
                for (int multiple = p * p; multiple <= n; multiple += p)
                {
                    composite[multiple] = true;
                }
            }
        }
        int sum = 0;
        for (int p = 2; p <= n; p++)
        {
            if (!composite[p]) sum += p;
        }
        return sum;
    }
}

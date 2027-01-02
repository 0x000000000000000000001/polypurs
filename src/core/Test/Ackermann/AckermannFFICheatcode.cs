namespace Test.AckermannFFICheatcode;

public static class FFI
{
    private static int Ackermann(int m, int n)
    {
        while (m != 0)
        {
            n = n == 0 ? 1 : Ackermann(m, n - 1);
            m--;
        }
        return n + 1;
    }

    public static int RunAckermannFFICheatcode(int m) => Ackermann(m, 4);
}

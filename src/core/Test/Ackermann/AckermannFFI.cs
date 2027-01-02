namespace Test.AckermannFFI;

public static class FFI
{
    private static int Ackermann(int m, int n)
    {
        if (m == 0) return n + 1;
        if (n == 0) return Ackermann(m - 1, 1);
        return Ackermann(m - 1, Ackermann(m, n - 1));
    }

    public static int RunAckermannFFI(int m) => Ackermann(m, 4);
}

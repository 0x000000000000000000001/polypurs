namespace Test.FibFFICheatcode;

public static class FFI
{
    // Keep the recursive algorithm used by the native Fibonacci baselines.
    private static int Fib(int n)
    {
        if (n <= 1) return n;
        return Fib(n - 1) + Fib(n - 2);
    }

    public static int RunFibFFICheatcode(int n) => Fib(n);
}

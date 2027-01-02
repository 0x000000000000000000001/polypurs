namespace Test.FibFFI;

public static class FFI
{
    private static int Fib(int n) =>
        n <= 1 ? n : Fib(n - 1) + Fib(n - 2);

    public static int RunFibFFI(int n) => Fib(n);
}

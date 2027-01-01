package ffi.Test.Fib;

public final class FibFFICheatcodeFfi {
    private FibFFICheatcodeFfi() {}

    // Keep the recursive algorithm used by the native Fibonacci baselines.
    private static int fib(int n) {
        if (n <= 1) return n;
        return fib(n - 1) + fib(n - 2);
    }

    public static int runFibFFICheatcode(int n) {
        return fib(n);
    }
}

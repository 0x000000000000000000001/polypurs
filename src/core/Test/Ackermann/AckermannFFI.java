package ffi.Test.Ackermann;

public final class AckermannFFIFfi {
    private AckermannFFIFfi() {}

    private static int ackermann(int m, int n) {
        if (m == 0) return n + 1;
        if (n == 0) return ackermann(m - 1, 1);
        return ackermann(m - 1, ackermann(m, n - 1));
    }

    public static int runAckermannFFI(int m) {
        return ackermann(m, 4);
    }
}

package ffi.Test.Ackermann;

public final class AckermannFFICheatcodeFfi {
    private AckermannFFICheatcodeFfi() {}

    private static int ackermann(int m, int n) {
        while (m != 0) {
            n = n == 0 ? 1 : ackermann(m, n - 1);
            m--;
        }
        return n + 1;
    }

    public static int runAckermannFFICheatcode(int m) {
        return ackermann(m, 4);
    }
}

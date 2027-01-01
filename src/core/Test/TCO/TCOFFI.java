package ffi.Test.TCO;

public final class TCOFFIFfi {
    private TCOFFIFfi() {}

    // Java has no tail-call elimination; this loop is the tail-recursive state transition.
    private static int deepTailRec(int n, int acc) {
        while (n > 0) {
            acc += n % 3;
            n--;
        }
        return acc;
    }

    public static int runTCOFFI(int n) {
        return deepTailRec(n, 0);
    }
}

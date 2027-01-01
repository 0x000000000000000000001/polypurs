package ffi.Test.TCO;

public final class TCOFFICheatcodeFfi {
    private TCOFFICheatcodeFfi() {}

    public static int runTCOFFICheatcode(int n) {
        int acc = 0;
        while (n > 0) {
            acc += n % 3;
            n--;
        }
        return acc;
    }
}

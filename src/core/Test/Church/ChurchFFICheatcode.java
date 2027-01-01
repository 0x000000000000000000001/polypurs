package ffi.Test.Church;

public final class ChurchFFICheatcodeFfi {
    private ChurchFFICheatcodeFfi() {}

    public static int runChurchFFICheatcode(int n) {
        int count = n * n * n * n * n;
        int result = 0;
        for (int i = 0; i < count; i++) result++;
        return result;
    }
}

package ffi.Test.ListOps;

public final class ListOpsFFICheatcodeFfi {
    private ListOpsFFICheatcodeFfi() {}

    public static int runListOpsFFICheatcode(int limit) {
        int sum = 0;
        for (int value = 1; value <= limit; value++) {
            if (value % 2 == 0) sum += value;
        }
        return sum;
    }
}

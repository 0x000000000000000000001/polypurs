namespace Test.ListOpsFFICheatcode;

public static class FFI
{
    public static int RunListOpsFFICheatcode(int n)
    {
        int sum = 0;
        for (int value = 1; value <= n; value++)
        {
            if ((value & 1) == 0) sum += value;
        }
        return sum;
    }
}

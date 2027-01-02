namespace Test.ChurchFFICheatcode;

public static class FFI
{
    public static int RunChurchFFICheatcode(int n)
    {
        int count = n * n * n * n * n;
        int result = 0;
        for (int i = 0; i < count; i++) result++;
        return result;
    }
}

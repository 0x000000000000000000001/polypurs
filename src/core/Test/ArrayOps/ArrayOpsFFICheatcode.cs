namespace Test.ArrayOpsFFICheatcode;

public static class FFI
{
    public static int RunArrayOpsFFICheatcode(int end)
    {
        int direction = end >= 1 ? 1 : -1;
        int result = 0;
        int value = 1;
        while (true)
        {
            if (value % 2 == 0) result += value;
            if (value == end) break;
            value += direction;
        }
        return result;
    }
}

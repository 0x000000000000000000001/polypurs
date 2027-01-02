namespace Test.TCOFFICheatcode;

public static class FFI
{
    public static int RunTCOFFICheatcode(int n)
    {
        int acc = 0;
        while (n > 0)
        {
            acc += n % 3;
            n--;
        }
        return acc;
    }
}

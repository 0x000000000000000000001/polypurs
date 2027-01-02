namespace Test.TCOFFI;

public static class FFI
{
    // C# does not guarantee tail-call elimination; this loop models the tail-recursive transition.
    private static int DeepTailRec(int n, int acc)
    {
        while (n > 0)
        {
            acc += n % 3;
            n--;
        }
        return acc;
    }

    public static int RunTCOFFI(int n) => DeepTailRec(n, 0);
}

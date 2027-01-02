namespace Test.PolymorphismFFICheatcode;

public static class FFI
{
    private interface IMonoidish
    {
        int Mempty();
        int Mappend(int left, int right);
    }

    private sealed class IntMonoidish : IMonoidish
    {
        public int Mempty() => 1;
        public int Mappend(int left, int right) => left + right;
    }

    public static int RunPolymorphismFFICheatcode(int n)
    {
        IMonoidish dict = new IntMonoidish();
        int acc = 0;
        for (int i = 0; i < n; i++)
        {
            acc = dict.Mappend(acc, dict.Mempty());
        }
        return acc;
    }
}

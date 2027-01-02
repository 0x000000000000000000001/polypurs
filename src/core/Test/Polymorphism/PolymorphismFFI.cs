using System;

namespace Test.PolymorphismFFI;

public static class FFI
{
    private sealed record Monoidish<T>(T Mempty, Func<T, Func<T, T>> Mappend);

    private static T PolyLoop<T>(Monoidish<T> dict, int count, T initial)
    {
        T acc = initial;
        while (count > 0)
        {
            acc = dict.Mappend(acc)(dict.Mempty);
            count--;
        }
        return acc;
    }

    public static int RunPolymorphismFFI(int n) =>
        PolyLoop(new Monoidish<int>(1, left => right => left + right), n, 0);
}

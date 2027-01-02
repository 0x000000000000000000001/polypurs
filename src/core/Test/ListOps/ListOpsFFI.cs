using System;

namespace Test.ListOpsFFI;

public static class FFI
{
    private abstract record List<T>;
    private sealed record Nil<T> : List<T>;
    private sealed record Cons<T>(T Head, List<T> Tail) : List<T>;

    private static List<int> Range(int start, int end)
    {
        List<int> acc = new Nil<int>();
        for (int curr = end; curr >= start; curr--)
        {
            acc = new Cons<int>(curr, acc);
        }
        return acc;
    }

    private static List<int> FilterEvens(List<int> list)
    {
        List<int> acc = new Nil<int>();
        while (list is Cons<int> c)
        {
            if (c.Head % 2 == 0)
            {
                acc = new Cons<int>(c.Head, acc);
            }
            list = c.Tail;
        }
        return acc;
    }

    private static TAcc Foldl<T, TAcc>(Func<TAcc, T, TAcc> f, TAcc acc, List<T> list)
    {
        while (list is Cons<T> c)
        {
            acc = f(acc, c.Head);
            list = c.Tail;
        }
        return acc;
    }

    public static int RunListOpsFFI(int n) =>
        Foldl((acc, x) => acc + x, 0, FilterEvens(Range(1, n)));
}

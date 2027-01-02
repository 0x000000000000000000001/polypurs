using System;

namespace Test.PureListCons100000FFI;

public static class FFI
{
    private abstract record List<T>;
    private sealed record Nil<T> : List<T>;
    private sealed record Cons<T>(T Head, List<T> Tail) : List<T>;

    private static List<int> BuildList(int count)
    {
        List<int> acc = new Nil<int>();
        for (int n = count; n > 0; n--)
        {
            acc = new Cons<int>((n % 1000) + 1, acc);
        }
        return acc;
    }

    private static int FoldList(Func<int, int, int, int> f, int initial, List<int> list)
    {
        int acc = initial;
        int idx = 0;
        while (list is Cons<int> c)
        {
            acc = f(idx, acc, c.Head);
            list = c.Tail;
            idx++;
        }
        return acc;
    }

    public static Func<object, object> MakeAction(int size)
    {
        return countObj =>
        {
            List<int> list = BuildList((int)countObj);
            return FoldList((idx, total, x) => total + (1 + (idx % 2)) * x, 0, list);
        };
    }
}

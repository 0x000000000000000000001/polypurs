using System;

namespace Test.PrimesFFI;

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

    private static List<T> Reverse<T>(List<T> list)
    {
        List<T> acc = new Nil<T>();
        while (list is Cons<T> c)
        {
            acc = new Cons<T>(c.Head, acc);
            list = c.Tail;
        }
        return acc;
    }

    private static List<T> Filter<T>(Predicate<T> predicate, List<T> list)
    {
        List<T> acc = new Nil<T>();
        while (list is Cons<T> c)
        {
            if (predicate(c.Head))
            {
                acc = new Cons<T>(c.Head, acc);
            }
            list = c.Tail;
        }
        return Reverse(acc);
    }

    private static List<int> Sieve(List<int> list)
    {
        if (list is Cons<int> c)
        {
            int prime = c.Head;
            return new Cons<int>(prime, Sieve(Filter(x => x % prime != 0, c.Tail)));
        }
        return new Nil<int>();
    }

    private static int SumList(List<int> list)
    {
        int acc = 0;
        while (list is Cons<int> c)
        {
            acc += c.Head;
            list = c.Tail;
        }
        return acc;
    }

    public static int RunPrimesFFI(int n) => SumList(Sieve(Range(2, n)));
}

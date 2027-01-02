using System;

namespace Test.PerceusNQueens9FFI;

public static class FFI
{
    private abstract record ListNode<T>;
    private sealed record Nil<T> : ListNode<T>;
    private sealed record Cons<T>(T Head, ListNode<T> Tail) : ListNode<T>;

    private static readonly ListNode<int> EmptyInt = new Nil<int>();
    private static readonly ListNode<ListNode<int>> EmptySolns = new Nil<ListNode<int>>();

    private static bool Safe(int queen, int diag, ListNode<int> placed) => placed switch
    {
        Nil<int> => true,
        Cons<int>(int q, ListNode<int> qs) =>
            queen != q
            && queen != q + diag
            && queen != q - diag
            && Safe(queen, diag + 1, qs),
        _ => true
    };

    private static ListNode<ListNode<int>> AppendSafe(int k, ListNode<int> soln, ListNode<ListNode<int>> solns)
    {
        if (k <= 0) return solns;
        if (Safe(k, 1, soln))
        {
            return AppendSafe(k - 1, soln, new Cons<ListNode<int>>(new Cons<int>(k, soln), solns));
        }
        return AppendSafe(k - 1, soln, solns);
    }

    private static ListNode<ListNode<int>> Extend(int n, ListNode<ListNode<int>> acc, ListNode<ListNode<int>> solns)
    {
        while (solns is Cons<ListNode<int>> c)
        {
            acc = AppendSafe(n, c.Head, acc);
            solns = c.Tail;
        }
        return acc;
    }

    private static ListNode<ListNode<int>> FindSolutions(int n, int k)
    {
        if (k <= 0)
        {
            return new Cons<ListNode<int>>(EmptyInt, EmptySolns);
        }
        return Extend(n, EmptySolns, FindSolutions(n, k - 1));
    }

    private static int CountList<T>(ListNode<T> list)
    {
        int acc = 0;
        while (list is Cons<T> c)
        {
            acc++;
            list = c.Tail;
        }
        return acc;
    }

    public static Func<object, object> MakeAction(int size)
    {
        return countObj =>
        {
            int n = (int)countObj;
            if (n < 0) n = 0;
            return CountList(FindSolutions(n, n));
        };
    }
}

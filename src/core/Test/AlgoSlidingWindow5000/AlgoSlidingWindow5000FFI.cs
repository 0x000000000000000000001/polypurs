using System;
using System.Collections.Immutable;
using System.Linq;

namespace Test.AlgoSlidingWindow5000FFI;

public static class FFI
{
    private const int ModVal = 1_000_003;

    private sealed record ListNode(int Head, ListNode Tail);

    private static ListNode RevList(ListNode list)
    {
        ListNode acc = null;
        while (list != null)
        {
            acc = new ListNode(list.Head, acc);
            list = list.Tail;
        }
        return acc;
    }

    private static (ListNode Keep, ListNode Moved) SplitHalf(ListNode list, int len)
    {
        int half = len / 2;
        ListNode firstRev = null;
        ListNode cur = list;
        for (int i = 0; i < half; i++)
        {
            firstRev = new ListNode(cur.Head, firstRev);
            cur = cur.Tail;
        }
        return (RevList(firstRev), RevList(cur));
    }

    // Pure functional balanced two-list deque (Okasaki Banker's deque).
    private readonly record struct Deque(ListNode Front, int FLen, ListNode Back, int BLen)
    {
        public static readonly Deque Empty = new Deque(null, 0, null, 0);

        private static Deque Check(ListNode front, int flen, ListNode back, int blen)
        {
            if (flen == 0 && blen > 1)
            {
                var (bKeep, fNew) = SplitHalf(back, blen);
                int newBlen = blen / 2;
                int newFlen = blen - newBlen;
                return new Deque(fNew, newFlen, bKeep, newBlen);
            }
            if (blen == 0 && flen > 1)
            {
                var (fKeep, bNew) = SplitHalf(front, flen);
                int newFlen = flen / 2;
                int newBlen = flen - newFlen;
                return new Deque(fKeep, newFlen, bNew, newBlen);
            }
            return new Deque(front, flen, back, blen);
        }

        public bool TryPeekFront(out int val)
        {
            if (Front != null) { val = Front.Head; return true; }
            if (Back != null) { val = Back.Head; return true; }
            val = 0;
            return false;
        }

        public bool TryPeekBack(out int val)
        {
            if (Back != null) { val = Back.Head; return true; }
            if (Front != null) { val = Front.Head; return true; }
            val = 0;
            return false;
        }

        public Deque PopFront() =>
            Front != null ? Check(Front.Tail, FLen - 1, Back, BLen) : Empty;

        public Deque PopBack() =>
            Back != null ? Check(Front, FLen, Back.Tail, BLen - 1) : Empty;

        public Deque PushBack(int x) =>
            Check(Front, FLen, new ListNode(x, Back), BLen + 1);
    }

    private static int Mod(int a, int m)
    {
        int r = a % m;
        return r < 0 ? r + m : r;
    }

    private static Deque PopBackLe(Deque deq, int v, ImmutableArray<int> xs) =>
        deq.TryPeekBack(out int idx) && xs[idx] <= v
            ? PopBackLe(deq.PopBack(), v, xs)
            : deq;

    private static int SlidingWindowMax(int k, int n, ImmutableArray<int> xs)
    {
        var (_, total) = Enumerable.Range(0, n).Aggregate(
            (Deq: Deque.Empty, Acc: 0),
            (st, i) =>
            {
                int v = xs[i];
                Deque deq1 = st.Deq.TryPeekFront(out int front) && i >= k && front <= i - k
                    ? st.Deq.PopFront()
                    : st.Deq;
                Deque deq2 = PopBackLe(deq1, v, xs).PushBack(i);
                int acc1 = i + 1 >= k && deq2.TryPeekFront(out int bestIdx)
                    ? Mod(st.Acc + xs[bestIdx], ModVal)
                    : st.Acc;
                return (deq2, acc1);
            });
        return total;
    }

    private static (ListNode Stack, int Best) PopStack(ListNode stk, int i, int h, int best, ImmutableArray<int> heights)
    {
        if (stk != null && heights[stk.Head] > h)
        {
            int topH = heights[stk.Head];
            ListNode rest = stk.Tail;
            int width = rest == null ? i : i - rest.Head - 1;
            int area = topH * width;
            return PopStack(rest, i, h, area > best ? area : best, heights);
        }
        return (stk, best);
    }

    private static int LargestRect(int n, ImmutableArray<int> heights)
    {
        var (_, best) = Enumerable.Range(0, n + 1).Aggregate(
            (Stk: (ListNode)null, Best: 0),
            (st, i) =>
            {
                int h = i < n ? heights[i] : 0;
                var (stk1, best1) = PopStack(st.Stk, i, h, st.Best, heights);
                return (new ListNode(i, stk1), best1);
            });
        return best;
    }

    public static Func<object, object> MakeAction(int size)
    {
        int n0 = size < 0 ? 0 : size;
        var xs = Enumerable.Range(0, n0)
            .Select(i => 1 + Mod(i * 73 + 19, 1000))
            .ToImmutableArray();

        return countObj =>
        {
            int count = (int)countObj;
            int k = count < 0 ? 0 : (count > xs.Length ? xs.Length : count);
            int s1 = SlidingWindowMax(64, k, xs);
            int s2 = LargestRect(k, xs);
            return Mod(s1 + s2, ModVal);
        };
    }
}

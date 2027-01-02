using System;
using System.Collections.Generic;

namespace Test.AppOrderBook1000FFICheatcode;

public static class FFI
{
    private readonly struct ObOrder
    {
        public readonly bool IsBuy;
        public readonly int Price;
        public readonly int Qty;

        public ObOrder(bool isBuy, int price, int qty)
        {
            IsBuy = isBuy;
            Price = price;
            Qty = qty;
        }
    }

    private sealed class PriceLvl
    {
        public readonly int Price;
        public readonly List<int> Q;
        public int Head;

        public PriceLvl(int price)
        {
            Price = price;
            Q = new List<int>(16);
            Head = 0;
        }
    }

    private static PriceLvl FindOrInsert(List<PriceLvl> arr, int price)
    {
        int lo = 0;
        int hi = arr.Count;
        while (lo < hi)
        {
            int m = (lo + hi) >> 1;
            if (arr[m].Price < price) lo = m + 1;
            else hi = m;
        }
        if (lo < arr.Count && arr[lo].Price == price) return arr[lo];
        var lvl = new PriceLvl(price);
        arr.Insert(lo, lvl);
        return lvl;
    }

    private static ObOrder[] BuildOrders(int n)
    {
        var orders = new ObOrder[n];
        for (int i = 0; i < n; i++)
        {
            orders[i] = new ObOrder(
                (i & 1) == 0,
                95 + (i * 17 + 3) % 20,
                1 + (i * 7 + 2) % 15);
        }
        return orders;
    }

    public static Func<object, object> MakeAction(int size)
    {
        int n = size > 0 ? size : 0;
        ObOrder[] orders = BuildOrders(n);

        return countObj =>
        {
            int count = (int)countObj;
            int k = count < 0 ? 0 : (count < orders.Length ? count : orders.Length);
            var bids = new List<PriceLvl>(32);
            var asks = new List<PriceLvl>(32);
            int vol = 0;
            int turn = 0;

            for (int i = 0; i < k; i++)
            {
                ObOrder o = orders[i];
                int rem = o.Qty;
                if (o.IsBuy)
                {
                    while (rem > 0 && asks.Count > 0 && asks[0].Price <= o.Price)
                    {
                        PriceLvl lvl = asks[0];
                        int ap = lvl.Price;
                        int filled = 0;
                        while (rem > 0 && lvl.Head < lvl.Q.Count)
                        {
                            int q = lvl.Q[lvl.Head];
                            if (q <= rem)
                            {
                                rem -= q;
                                filled += q;
                                lvl.Head++;
                            }
                            else
                            {
                                lvl.Q[lvl.Head] = q - rem;
                                filled += rem;
                                rem = 0;
                            }
                        }
                        if (lvl.Head >= lvl.Q.Count)
                        {
                            asks.RemoveAt(0);
                        }
                        vol = (vol + filled) % 1000003;
                        turn = (turn + filled * ap) % 1000003;
                    }
                    if (rem > 0)
                    {
                        FindOrInsert(bids, o.Price).Q.Add(rem);
                    }
                }
                else
                {
                    while (rem > 0 && bids.Count > 0 && bids[bids.Count - 1].Price >= o.Price)
                    {
                        int top = bids.Count - 1;
                        PriceLvl lvl = bids[top];
                        int bp = lvl.Price;
                        int filled = 0;
                        while (rem > 0 && lvl.Head < lvl.Q.Count)
                        {
                            int q = lvl.Q[lvl.Head];
                            if (q <= rem)
                            {
                                rem -= q;
                                filled += q;
                                lvl.Head++;
                            }
                            else
                            {
                                lvl.Q[lvl.Head] = q - rem;
                                filled += rem;
                                rem = 0;
                            }
                        }
                        if (lvl.Head >= lvl.Q.Count)
                        {
                            bids.RemoveAt(top);
                        }
                        vol = (vol + filled) % 1000003;
                        turn = (turn + filled * bp) % 1000003;
                    }
                    if (rem > 0)
                    {
                        FindOrInsert(asks, o.Price).Q.Add(rem);
                    }
                }
            }

            int bc = 0;
            for (int i = 0; i < bids.Count; i++) bc += bids[i].Q.Count - bids[i].Head;
            int ac = 0;
            for (int i = 0; i < asks.Count; i++) ac += asks[i].Q.Count - asks[i].Head;
            return (turn + vol * 7 + bc * 13 + ac * 19) % 1000003;
        };
    }
}

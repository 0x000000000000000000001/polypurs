using System;
using System.Linq;

namespace Test.AppBankLedger2000FFI;

public static class FFI
{
    private sealed class AvlNode
    {
        public readonly string Key;
        public readonly int Val;
        public readonly int Height;
        public readonly AvlNode Left;
        public readonly AvlNode Right;

        public AvlNode(string key, int val, AvlNode left, AvlNode right)
        {
            Key = key;
            Val = val;
            Left = left;
            Right = right;
            int hl = left == null ? 0 : left.Height;
            int hr = right == null ? 0 : right.Height;
            Height = 1 + (hl > hr ? hl : hr);
        }
    }

    private readonly struct AvlMap
    {
        private readonly AvlNode _root;

        private AvlMap(AvlNode root)
        {
            _root = root;
        }

        public static AvlMap Empty => new AvlMap(null);

        private static int Ht(AvlNode n) => n == null ? 0 : n.Height;

        private static AvlNode RotRight(AvlNode y)
        {
            AvlNode x = y.Left;
            return new AvlNode(x.Key, x.Val, x.Left, new AvlNode(y.Key, y.Val, x.Right, y.Right));
        }

        private static AvlNode RotLeft(AvlNode x)
        {
            AvlNode y = x.Right;
            return new AvlNode(y.Key, y.Val, new AvlNode(x.Key, x.Val, x.Left, y.Left), y.Right);
        }

        private static AvlNode Balance(string key, int val, AvlNode left, AvlNode right)
        {
            int bf = Ht(left) - Ht(right);
            if (bf > 1)
            {
                if (Ht(left.Left) < Ht(left.Right))
                {
                    return RotRight(new AvlNode(key, val, RotLeft(left), right));
                }
                return RotRight(new AvlNode(key, val, left, right));
            }
            if (bf < -1)
            {
                if (Ht(right.Right) < Ht(right.Left))
                {
                    return RotLeft(new AvlNode(key, val, left, RotRight(right)));
                }
                return RotLeft(new AvlNode(key, val, left, right));
            }
            return new AvlNode(key, val, left, right);
        }

        private static AvlNode InsertNode(AvlNode node, string key, int val)
        {
            if (node == null) return new AvlNode(key, val, null, null);
            int cmp = string.CompareOrdinal(key, node.Key);
            if (cmp < 0) return Balance(node.Key, node.Val, InsertNode(node.Left, key, val), node.Right);
            if (cmp > 0) return Balance(node.Key, node.Val, node.Left, InsertNode(node.Right, key, val));
            return new AvlNode(key, val, node.Left, node.Right);
        }

        private static TAcc FoldNode<TAcc>(AvlNode node, TAcc init, Func<TAcc, string, int, TAcc> f)
        {
            if (node == null) return init;
            TAcc b1 = FoldNode(node.Left, init, f);
            TAcc b2 = f(b1, node.Key, node.Val);
            return FoldNode(node.Right, b2, f);
        }

        public AvlMap Insert(string key, int val) => new AvlMap(InsertNode(_root, key, val));

        public int LookupOrZero(string key)
        {
            AvlNode cur = _root;
            while (cur != null)
            {
                int cmp = string.CompareOrdinal(key, cur.Key);
                if (cmp < 0) cur = cur.Left;
                else if (cmp > 0) cur = cur.Right;
                else return cur.Val;
            }
            return 0;
        }

        public TAcc FoldLeft<TAcc>(TAcc init, Func<TAcc, string, int, TAcc> f) =>
            FoldNode(_root, init, f);
    }

    private abstract record Tx;
    private sealed record Deposit(string Acc, int Amt) : Tx;
    private sealed record Withdraw(string Acc, int Amt) : Tx;
    private sealed record Transfer(string Src, string Dst, int Amt) : Tx;

    private readonly record struct Ledger(AvlMap Balances, int Rejected, int Fees);

    private static int Mod(int a, int b)
    {
        int r = a % b;
        return r < 0 ? r + b : r;
    }

    private static Ledger ApplyTx(Ledger st, Tx tx) => tx switch
    {
        Deposit d => st with
        {
            Balances = st.Balances.Insert(d.Acc, st.Balances.LookupOrZero(d.Acc) + d.Amt),
        },
        Withdraw w => ApplyWithdraw(st, w.Acc, w.Amt),
        Transfer t => ApplyTransfer(st, t.Src, t.Dst, t.Amt),
        _ => st,
    };

    private static Ledger ApplyWithdraw(Ledger st, string acc, int amt)
    {
        int cur = st.Balances.LookupOrZero(acc);
        if (cur < amt) return st with { Rejected = st.Rejected + 1 };
        return st with { Balances = st.Balances.Insert(acc, cur - amt) };
    }

    private static Ledger ApplyTransfer(Ledger st, string src, string dst, int amt)
    {
        int fee = amt / 50;
        if (fee < 1) fee = 1;
        int curSrc = st.Balances.LookupOrZero(src);
        if (string.Equals(src, dst, StringComparison.Ordinal) || curSrc < amt + fee)
        {
            return st with { Rejected = st.Rejected + 1 };
        }
        int curDst = st.Balances.LookupOrZero(dst);
        AvlMap b1 = st.Balances.Insert(src, curSrc - amt - fee);
        AvlMap b2 = b1.Insert(dst, curDst + amt);
        return st with { Balances = b2, Fees = Mod(st.Fees + fee, 1000003) };
    }

    private static Tx[] BuildTxs(int n)
    {
        string[] accts = Enumerable.Range(0, 64).Select(i => "acct_" + i).ToArray();
        return Enumerable.Range(0, n).Select<int, Tx>(i =>
        {
            if (i < 64) return new Deposit(accts[i], 500 + Mod(i * 37, 500));
            return Mod(i, 5) switch
            {
                0 => new Deposit(accts[Mod(i * 7, 64)], 50 + Mod(i * 13, 200)),
                1 => new Withdraw(accts[Mod(i * 11, 64)], 30 + Mod(i * 17, 300)),
                _ => new Transfer(accts[Mod(i * 13 + 3, 64)], accts[Mod(i * 29 + 7, 64)], 20 + Mod(i * 19, 180)),
            };
        }).ToArray();
    }

    public static Func<object, object> MakeAction(int size)
    {
        int n = size > 0 ? size : 0;
        Tx[] txs = BuildTxs(n);

        return countObj =>
        {
            int count = (int)countObj;
            int k = count < 0 ? 0 : (count < txs.Length ? count : txs.Length);
            Ledger init = new Ledger(AvlMap.Empty, 0, 0);
            Ledger finalSt = txs.Take(k).Aggregate(init, ApplyTx);
            int balSum = finalSt.Balances.FoldLeft(0, (a, _, b) => Mod(a * 3 + b, 1000003));
            return Mod(balSum + finalSt.Fees * 7 + finalSt.Rejected * 19, 1000003);
        };
    }
}

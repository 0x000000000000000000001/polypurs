using System;
using System.Linq;

namespace Test.AppSpreadsheetEval200FFI;

public static class FFI
{
    private sealed class AvlNode
    {
        public readonly int Key;
        public readonly int Val;
        public readonly int Height;
        public readonly AvlNode Left;
        public readonly AvlNode Right;

        public AvlNode(int key, int val, AvlNode left, AvlNode right)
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

        private static AvlNode Balance(int key, int val, AvlNode left, AvlNode right)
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

        private static AvlNode InsertNode(AvlNode node, int key, int val)
        {
            if (node == null) return new AvlNode(key, val, null, null);
            if (key < node.Key) return Balance(node.Key, node.Val, InsertNode(node.Left, key, val), node.Right);
            if (key > node.Key) return Balance(node.Key, node.Val, node.Left, InsertNode(node.Right, key, val));
            return new AvlNode(key, val, node.Left, node.Right);
        }

        public AvlMap Insert(int key, int val) => new AvlMap(InsertNode(_root, key, val));

        public bool TryLookup(int key, out int val)
        {
            AvlNode cur = _root;
            while (cur != null)
            {
                if (key < cur.Key) cur = cur.Left;
                else if (key > cur.Key) cur = cur.Right;
                else
                {
                    val = cur.Val;
                    return true;
                }
            }
            val = 0;
            return false;
        }
    }

    private abstract record Formula;
    private sealed record FConst(int Value) : Formula;
    private sealed record FRef(int Index) : Formula;
    private sealed record FAdd(Formula A, Formula B) : Formula;
    private sealed record FMul(Formula A, Formula B) : Formula;
    private sealed record FSumRange(int Lo, int Hi) : Formula;
    private sealed record FIfPos(Formula Cond, Formula ThenBranch, Formula ElseBranch) : Formula;

    private static int Mod(int a, int b)
    {
        int r = a % b;
        return r < 0 ? r + b : r;
    }

    private static (int Val, AvlMap Memo) EvalCell(int idx, Formula[] sheet, int len, AvlMap memo)
    {
        if (memo.TryLookup(idx, out int cached)) return (cached, memo);
        if (idx < 0 || idx >= len) return (0, memo);
        var (v, memo1) = EvalFormula(sheet[idx], sheet, len, memo);
        return (v, memo1.Insert(idx, v));
    }

    private static (int Val, AvlMap Memo) EvalFormula(Formula f, Formula[] sheet, int len, AvlMap memo)
    {
        switch (f)
        {
            case FConst c:
                return (c.Value, memo);
            case FRef r:
                return EvalCell(r.Index, sheet, len, memo);
            case FAdd add:
            {
                var (va, m1) = EvalFormula(add.A, sheet, len, memo);
                var (vb, m2) = EvalFormula(add.B, sheet, len, m1);
                return (Mod(va + vb, 1000003), m2);
            }
            case FMul mul:
            {
                var (va, m1) = EvalFormula(mul.A, sheet, len, memo);
                var (vb, m2) = EvalFormula(mul.B, sheet, len, m1);
                return (Mod(va * vb, 1000003), m2);
            }
            case FSumRange sr:
            {
                int rangeCount = sr.Hi >= sr.Lo ? sr.Hi - sr.Lo + 1 : 0;
                return Enumerable.Range(sr.Lo, rangeCount).Aggregate((Acc: 0, Memo: memo), (st, i) =>
                {
                    var (v, m1) = EvalCell(i, sheet, len, st.Memo);
                    return (Mod(st.Acc + v, 1000003), m1);
                });
            }
            case FIfPos ip:
            {
                var (vc, m1) = EvalFormula(ip.Cond, sheet, len, memo);
                return Mod(vc, 2) == 0
                    ? EvalFormula(ip.ThenBranch, sheet, len, m1)
                    : EvalFormula(ip.ElseBranch, sheet, len, m1);
            }
            default:
                return (0, memo);
        }
    }

    private static Formula[] BuildSheet(int n) =>
        Enumerable.Range(0, n).Select<int, Formula>(i =>
        {
            if (i < 20) return new FConst(3 + Mod(i * 11 + 5, 47));
            return (i % 5) switch
            {
                0 => new FAdd(new FRef(i - 1), new FMul(new FRef(i - 7), new FConst(3))),
                1 => new FSumRange(i > 8 ? i - 8 : 0, i - 1),
                2 => new FIfPos(
                    new FRef(i - 3),
                    new FAdd(new FRef(i - 2), new FConst(11)),
                    new FMul(new FRef(i - 5), new FConst(2))),
                3 => new FMul(
                    new FRef(Mod(i * 3, i)),
                    new FAdd(new FRef(i - 1), new FConst(1))),
                _ => new FAdd(
                    new FSumRange(i > 5 ? i - 5 : 0, i - 1),
                    new FRef(i - 9)),
            };
        }).ToArray();

    public static Func<object, object> MakeAction(int size)
    {
        int n = size > 0 ? size : 0;
        Formula[] sheet = BuildSheet(n);

        return countObj =>
        {
            int count = (int)countObj;
            int k = count < 0 ? 0 : (count < sheet.Length ? count : sheet.Length);
            var (acc, _) = Enumerable.Range(0, k).Aggregate((Acc: 0, Memo: AvlMap.Empty), (st, i) =>
            {
                var (v, m1) = EvalCell(i, sheet, k, st.Memo);
                return (Mod(st.Acc * 7 + v, 1000003), m1);
            });
            return acc;
        };
    }
}

using System;

namespace Test.PerceusRBTreeCk2000FFI;

public static class FFI
{
    private const int Mod = 1000003;

    private enum Color { Red, Black }

    private abstract record Tree;
    private sealed record Leaf : Tree;
    private sealed record Node(Color Color, Tree Left, int Key, int Val, Tree Right) : Tree;

    private abstract record ListNode<T>;
    private sealed record Nil<T> : ListNode<T>;
    private sealed record Cons<T>(T Head, ListNode<T> Tail) : ListNode<T>;

    private static readonly Tree EmptyLeaf = new Leaf();
    private static readonly ListNode<Tree> EmptyList = new Nil<Tree>();

    private static bool IsRed(Tree t) => t is Node { Color: Color.Red };

    private static Tree Balance1(int kv, int vv, Tree t, Tree x) => x switch
    {
        Node(_, Node(Color.Red, Tree l, int kx, int vx, Tree r1), int ky, int vy, Tree r2) =>
            new Node(Color.Red, new Node(Color.Black, l, kx, vx, r1), ky, vy, new Node(Color.Black, r2, kv, vv, t)),
        Node(_, Tree l1, int ky, int vy, Node(Color.Red, Tree l2, int kx, int vx, Tree r)) =>
            new Node(Color.Red, new Node(Color.Black, l1, ky, vy, l2), kx, vx, new Node(Color.Black, r, kv, vv, t)),
        Node(_, Tree l, int ky, int vy, Tree r) =>
            new Node(Color.Black, new Node(Color.Red, l, ky, vy, r), kv, vv, t),
        _ => EmptyLeaf
    };

    private static Tree Balance2(Tree t, int kv, int vv, Tree x) => x switch
    {
        Node(_, Node(Color.Red, Tree l, int kx1, int vx1, Tree r1), int ky, int vy, Tree r2) =>
            new Node(Color.Red, new Node(Color.Black, t, kv, vv, l), kx1, vx1, new Node(Color.Black, r1, ky, vy, r2)),
        Node(_, Tree l1, int ky, int vy, Node(Color.Red, Tree l2, int kx2, int vx2, Tree r2)) =>
            new Node(Color.Red, new Node(Color.Black, t, kv, vv, l1), ky, vy, new Node(Color.Black, l2, kx2, vx2, r2)),
        Node(_, Tree l, int ky, int vy, Tree r) =>
            new Node(Color.Black, t, kv, vv, new Node(Color.Red, l, ky, vy, r)),
        _ => EmptyLeaf
    };

    private static Tree Ins(Tree t, int kx, int vx) => t switch
    {
        Leaf => new Node(Color.Red, EmptyLeaf, kx, vx, EmptyLeaf),
        Node(Color.Red, Tree a, int ky, int vy, Tree b) =>
            kx < ky ? new Node(Color.Red, Ins(a, kx, vx), ky, vy, b) :
            ky < kx ? new Node(Color.Red, a, ky, vy, Ins(b, kx, vx)) :
            new Node(Color.Red, a, kx, vx, b),
        Node(Color.Black, Tree a, int ky, int vy, Tree b) =>
            kx < ky ? (IsRed(a) ? Balance1(ky, vy, b, Ins(a, kx, vx)) : new Node(Color.Black, Ins(a, kx, vx), ky, vy, b)) :
            ky < kx ? (IsRed(b) ? Balance2(a, ky, vy, Ins(b, kx, vx)) : new Node(Color.Black, a, ky, vy, Ins(b, kx, vx))) :
            new Node(Color.Black, a, kx, vx, b),
        _ => t
    };

    private static Tree SetBlack(Tree t) => t switch
    {
        Node(_, Tree l, int k, int v, Tree r) => new Node(Color.Black, l, k, v, r),
        _ => t
    };

    private static Tree Insert(Tree t, int k, int v) =>
        IsRed(t) ? SetBlack(Ins(t, k, v)) : Ins(t, k, v);

    private static int FindVal(Tree t, int k)
    {
        while (t is Node n)
        {
            if (k < n.Key) t = n.Left;
            else if (n.Key < k) t = n.Right;
            else return n.Val;
        }
        return 0;
    }

    private static int LookupSum(Tree t, int i, int stride, int acc)
    {
        if (i <= 0) return acc;
        int v = FindVal(t, (i * stride) % 2000);
        return LookupSum(t, i - 1, stride, (acc + v) % Mod);
    }

    public static Func<object, object> MakeAction(int size)
    {
        return countObj =>
        {
            int n = (int)countObj;
            if (n <= 0) return 0;

            Tree t = EmptyLeaf;
            ListNode<Tree> snapshots = EmptyList;
            for (int i = 0; i < n; i++)
            {
                int key = (i * 37 + 13) % n;
                int val = (i * 7 + 1) % 997;
                t = Insert(t, key, val);
                if (i % 5 == 0)
                {
                    snapshots = new Cons<Tree>(t, snapshots);
                }
            }
            snapshots = new Cons<Tree>(t, snapshots);

            int total = 0;
            while (snapshots is Cons<Tree> c)
            {
                total = (total * 3 + LookupSum(c.Head, 12, 167, 0)) % Mod;
                snapshots = c.Tail;
            }
            return total;
        };
    }
}

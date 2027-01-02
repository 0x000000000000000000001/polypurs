using System;

namespace Test.RBTreeFFI;

public static class FFI
{
    private enum Color { Red, Black }

    private abstract record Tree;
    private sealed record Empty : Tree;
    private sealed record Node(Color Color, Tree Left, int Value, Tree Right) : Tree;

    private static readonly Tree EmptyTree = new Empty();

    private static Tree Balance(Color color, Tree left, int value, Tree right) =>
        (color, left, value, right) switch
        {
            (Color.Black, Node(Color.Red, Node(Color.Red, var a, var x, var b), var y, var c), var z, var d) =>
                new Node(Color.Red, new Node(Color.Black, a, x, b), y, new Node(Color.Black, c, z, d)),
            (Color.Black, Node(Color.Red, var a, var x, Node(Color.Red, var b, var y, var c)), var z, var d) =>
                new Node(Color.Red, new Node(Color.Black, a, x, b), y, new Node(Color.Black, c, z, d)),
            (Color.Black, var a, var x, Node(Color.Red, Node(Color.Red, var b, var y, var c), var z, var d)) =>
                new Node(Color.Red, new Node(Color.Black, a, x, b), y, new Node(Color.Black, c, z, d)),
            (Color.Black, var a, var x, Node(Color.Red, var b, var y, Node(Color.Red, var c, var z, var d))) =>
                new Node(Color.Red, new Node(Color.Black, a, x, b), y, new Node(Color.Black, c, z, d)),
            _ => new Node(color, left, value, right),
        };

    private static Tree Ins(int x, Tree tree)
    {
        if (tree is Node n)
        {
            if (x < n.Value) return Balance(n.Color, Ins(x, n.Left), n.Value, n.Right);
            if (x > n.Value) return Balance(n.Color, n.Left, n.Value, Ins(x, n.Right));
            return n;
        }
        return new Node(Color.Red, EmptyTree, x, EmptyTree);
    }

    private static Tree Insert(int x, Tree tree) =>
        Ins(x, tree) is Node n ? new Node(Color.Black, n.Left, n.Value, n.Right) : EmptyTree;

    private static int Depth(Tree tree) =>
        tree is Node n ? 1 + Math.Max(Depth(n.Left), Depth(n.Right)) : 0;

    public static int RunRBTreeFFI(int n)
    {
        Tree tree = EmptyTree;
        for (int i = n; i > 0; i--)
        {
            tree = Insert(i, tree);
        }
        return Depth(tree);
    }
}

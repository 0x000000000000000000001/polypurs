using System;

namespace Test.RBTreeFFICheatcode;

public static class FFI
{
    private sealed class Node
    {
        public bool Black;
        public Node Left;
        public readonly int Value;
        public Node Right;

        public Node(int value)
        {
            Value = value;
        }
    }

    private static bool IsRed(Node node) => node != null && !node.Black;

    // Same Okasaki rotations as the functional tree, mutating nodes in place.
    private static Node Balance(Node tree)
    {
        if (!tree.Black) return tree;
        Node left = tree.Left;
        Node right = tree.Right;
        if (IsRed(left))
        {
            if (IsRed(left.Left))
            {
                tree.Left = left.Right;
                left.Right = tree;
                left.Left.Black = true;
                left.Black = false;
                return left;
            }
            if (IsRed(left.Right))
            {
                Node middle = left.Right;
                left.Right = middle.Left;
                tree.Left = middle.Right;
                middle.Left = left;
                middle.Right = tree;
                left.Black = true;
                middle.Black = false;
                return middle;
            }
        }
        if (IsRed(right))
        {
            if (IsRed(right.Left))
            {
                Node middle = right.Left;
                tree.Right = middle.Left;
                right.Left = middle.Right;
                middle.Left = tree;
                middle.Right = right;
                right.Black = true;
                middle.Black = false;
                return middle;
            }
            if (IsRed(right.Right))
            {
                tree.Right = right.Left;
                right.Left = tree;
                right.Right.Black = true;
                right.Black = false;
                return right;
            }
        }
        return tree;
    }

    private static Node InsertRed(int value, Node tree)
    {
        if (tree == null) return new Node(value);
        if (value < tree.Value) tree.Left = InsertRed(value, tree.Left);
        else if (value > tree.Value) tree.Right = InsertRed(value, tree.Right);
        else return tree;
        return Balance(tree);
    }

    private static Node Insert(int value, Node tree)
    {
        Node root = InsertRed(value, tree);
        root.Black = true;
        return root;
    }

    private static int Depth(Node tree) =>
        tree == null ? 0 : 1 + Math.Max(Depth(tree.Left), Depth(tree.Right));

    public static int RunRBTreeFFICheatcode(int n)
    {
        Node tree = null;
        for (int value = n; value > 0; value--)
        {
            tree = Insert(value, tree);
        }
        return Depth(tree);
    }
}

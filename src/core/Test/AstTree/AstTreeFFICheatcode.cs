using System;

namespace Test.AstTreeFFICheatcode;

public static class FFI
{
    private sealed class Node
    {
        public readonly int Tag;
        public readonly int Value;
        public readonly Node Left;
        public readonly Node Right;

        public Node(int tag, int value, Node left, Node right)
        {
            Tag = tag;
            Value = value;
            Left = left;
            Right = right;
        }
    }

    private static Node BuildTree(int depth)
    {
        if (depth == 0) return new Node(0, 1, null, null);
        return new Node(
            1, 0,
            new Node(2, 0, new Node(0, depth, null, null), BuildTree(depth - 1)),
            new Node(3, 0, BuildTree(depth - 1), new Node(0, 1, null, null)));
    }

    private static int Eval(Node node) => node.Tag switch
    {
        0 => node.Value,
        1 => Eval(node.Left) + Eval(node.Right),
        2 => Eval(node.Left) * Eval(node.Right),
        3 => Eval(node.Left) - Eval(node.Right),
        _ => throw new InvalidOperationException("Unknown expression tag"),
    };

    public static int RunAstTreeFFICheatcode(int n) => Eval(BuildTree(n));
}

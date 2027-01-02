// Imperative native implementation; preparation is outside the timed action.
using System;
using System.Collections.Generic;

namespace Test.TransformersWriterTell1000FFICheatcode;

public static class FFI
{
    private sealed class TreeNode
    {
        public readonly bool IsLeaf;
        public readonly int V;
        public readonly TreeNode L;
        public readonly TreeNode R;

        public TreeNode(bool isLeaf, int v, TreeNode l, TreeNode r)
        {
            IsLeaf = isLeaf;
            V = v;
            L = l;
            R = r;
        }
    }

    private static TreeNode BuildTree(int d, int seed) =>
        d <= 0
            ? new TreeNode(true, (seed * 17 + 3) % 997, null, null)
            : new TreeNode(false, (seed * 31 + d) % 997, BuildTree(d - 1, seed * 2 + 1), BuildTree(d - 1, seed * 2 + 2));

    public static Func<object, object> MakeAction(int depth)
    {
        TreeNode tree = BuildTree(depth, 5);
        int cap = 1 << (depth + 1);
        return countObj =>
        {
            _ = (int)countObj;
            var outList = new List<int>(cap);
            var stack = new Stack<TreeNode>(depth + 2);
            stack.Push(tree);
            while (stack.Count > 0)
            {
                TreeNode n = stack.Pop();
                outList.Add(n.V);
                if (!n.IsLeaf)
                {
                    stack.Push(n.R);
                    stack.Push(n.L);
                }
            }
            int acc = 0;
            for (int i = 0; i < outList.Count; i++)
            {
                acc = (acc * 31 + outList[i]) % 1000003;
            }
            return acc;
        };
    }
}

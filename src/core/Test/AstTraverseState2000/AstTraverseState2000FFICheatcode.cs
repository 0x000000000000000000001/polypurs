using System;

namespace Test.AstTraverseState2000FFICheatcode;

public static class FFI
{
    private const int Mod = 1000003;
    private const byte TagLit = 0;
    private const byte TagVar = 1;
    private const byte TagApp = 2;
    private const byte TagLet = 3;
    private const byte TagBranch = 4;

    private struct FlatNode
    {
        public byte Tag;
        public int Val;
        public int A;
        public int B;
        public int ChildStart;
        public int ChildCount;
    }

    private sealed class AstArena
    {
        public FlatNode[] Nodes;
        public int NodeCount;
        public int[] Children;
        public int ChildCount;

        public AstArena(int nodeCap, int childCap)
        {
            Nodes = new FlatNode[nodeCap];
            Children = new int[childCap];
        }

        public int AllocNode(FlatNode node)
        {
            if (NodeCount == Nodes.Length)
            {
                Array.Resize(ref Nodes, Nodes.Length * 2);
            }
            int idx = NodeCount++;
            Nodes[idx] = node;
            return idx;
        }

        public int AllocChildren(int count)
        {
            int start = ChildCount;
            int needed = start + count;
            if (needed > Children.Length)
            {
                int nextCap = Children.Length * 2;
                while (nextCap < needed) nextCap *= 2;
                Array.Resize(ref Children, nextCap);
            }
            ChildCount = needed;
            return start;
        }
    }

    private static int BuildNode(AstArena arena, int n, int seed)
    {
        if (n <= 1)
        {
            if ((seed & 1) == 0)
            {
                return arena.AllocNode(new FlatNode { Tag = TagLit, Val = seed % 19 });
            }
            return arena.AllocNode(new FlatNode { Tag = TagVar, Val = seed % 31 });
        }

        int rem = seed % 3;
        if (rem == 0)
        {
            int k = n - 1;
            int a = k / 3;
            int b = (k - a) / 2;
            int c = k - a - b;
            int fnIdx = BuildNode(arena, a, (seed * 3 + 1) % Mod);
            int arg0 = BuildNode(arena, b, (seed * 5 + 2) % Mod);
            int arg1 = BuildNode(arena, c, (seed * 7 + 3) % Mod);
            int start = arena.AllocChildren(2);
            arena.Children[start] = arg0;
            arena.Children[start + 1] = arg1;
            return arena.AllocNode(new FlatNode
            {
                Tag = TagApp,
                A = fnIdx,
                ChildStart = start,
                ChildCount = 2
            });
        }
        if (rem == 1)
        {
            int leftN = (n - 1) / 2;
            int rightN = n - 1 - leftN;
            int rhsIdx = BuildNode(arena, leftN, (seed * 11 + 5) % Mod);
            int bodyIdx = BuildNode(arena, rightN, (seed * 13 + 7) % Mod);
            return arena.AllocNode(new FlatNode
            {
                Tag = TagLet,
                Val = seed % 97,
                A = rhsIdx,
                B = bodyIdx
            });
        }
        else
        {
            int k = n - 1;
            int a = k / 3;
            int b = (k - a) / 2;
            int c = k - a - b;
            int condIdx = BuildNode(arena, a, (seed * 17 + 1) % Mod);
            int brIdx = BuildNode(arena, b, (seed * 19 + 2) % Mod);
            int fbIdx = BuildNode(arena, c, (seed * 23 + 3) % Mod);
            int start = arena.AllocChildren(2);
            arena.Children[start] = condIdx;
            arena.Children[start + 1] = brIdx;
            return arena.AllocNode(new FlatNode
            {
                Tag = TagBranch,
                A = fbIdx,
                ChildStart = start,
                ChildCount = 1
            });
        }
    }

    private static int Rewrite(FlatNode[] srcNodes, int[] srcChildren, int idx, AstArena dst, ref int st)
    {
        FlatNode n = srcNodes[idx];
        switch (n.Tag)
        {
            case TagLit:
            case TagVar:
                return dst.AllocNode(new FlatNode { Tag = n.Tag, Val = n.Val });
            case TagApp:
            {
                int fnOut = Rewrite(srcNodes, srcChildren, n.A, dst, ref st);
                int count = n.ChildCount;
                int start = dst.AllocChildren(count);
                for (int i = 0; i < count; i++)
                {
                    dst.Children[start + i] = Rewrite(srcNodes, srcChildren, srcChildren[n.ChildStart + i], dst, ref st);
                }
                return dst.AllocNode(new FlatNode
                {
                    Tag = TagApp,
                    A = fnOut,
                    ChildStart = start,
                    ChildCount = count
                });
            }
            case TagLet:
            {
                int rhsOut = Rewrite(srcNodes, srcChildren, n.A, dst, ref st);
                int bodyOut = Rewrite(srcNodes, srcChildren, n.B, dst, ref st);
                int v = n.Val + st;
                st++;
                return dst.AllocNode(new FlatNode
                {
                    Tag = TagLet,
                    Val = v,
                    A = rhsOut,
                    B = bodyOut
                });
            }
            default:
            {
                int pairCount = n.ChildCount;
                int start = dst.AllocChildren(pairCount * 2);
                for (int i = 0; i < pairCount; i++)
                {
                    int srcOff = n.ChildStart + i * 2;
                    dst.Children[start + i * 2] = Rewrite(srcNodes, srcChildren, srcChildren[srcOff], dst, ref st);
                    dst.Children[start + i * 2 + 1] = Rewrite(srcNodes, srcChildren, srcChildren[srcOff + 1], dst, ref st);
                }
                int fbOut = Rewrite(srcNodes, srcChildren, n.A, dst, ref st);
                return dst.AllocNode(new FlatNode
                {
                    Tag = TagBranch,
                    A = fbOut,
                    ChildStart = start,
                    ChildCount = pairCount
                });
            }
        }
    }

    private static int HashNode(FlatNode[] nodes, int[] children, int idx)
    {
        FlatNode n = nodes[idx];
        switch (n.Tag)
        {
            case TagLit:
                return (n.Val * 3 + 1) % Mod;
            case TagVar:
                return (n.Val * 5 + 2) % Mod;
            case TagApp:
            {
                int acc = HashNode(nodes, children, n.A) * 7 + 3;
                int end = n.ChildStart + n.ChildCount;
                for (int i = n.ChildStart; i < end; i++)
                {
                    acc = (acc * 31 + HashNode(nodes, children, children[i])) % Mod;
                }
                return acc;
            }
            case TagLet:
                return (n.Val * 11 + HashNode(nodes, children, n.A) * 13 + HashNode(nodes, children, n.B) * 17 + 5) % Mod;
            default:
            {
                int acc = HashNode(nodes, children, n.A) + 7;
                for (int i = 0; i < n.ChildCount; i++)
                {
                    int off = n.ChildStart + i * 2;
                    acc = (acc * 29 + HashNode(nodes, children, children[off]) * 19 + HashNode(nodes, children, children[off + 1]) * 23) % Mod;
                }
                return acc;
            }
        }
    }

    public static Func<object, object> MakeAction(int size)
    {
        int cap = size > 16 ? size * 2 : 32;
        var srcArena = new AstArena(cap, cap);
        int root = BuildNode(srcArena, size, 17);
        FlatNode[] srcNodes = srcArena.Nodes;
        int[] srcChildren = srcArena.Children;
        int srcNodeCount = srcArena.NodeCount;
        int srcChildCount = srcArena.ChildCount;

        return countObj =>
        {
            int count = (int)countObj;
            if (count <= 0)
            {
                return 0;
            }
            var dstArena = new AstArena(srcNodeCount > 0 ? srcNodeCount : 1, srcChildCount > 0 ? srcChildCount : 1);
            int st = 1;
            int outRoot = Rewrite(srcNodes, srcChildren, root, dstArena, ref st);
            return HashNode(dstArena.Nodes, dstArena.Children, outRoot);
        };
    }
}

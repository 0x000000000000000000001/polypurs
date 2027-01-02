// FP-style native implementation; preparation is outside the timed action.
using System;

namespace Test.TransformersWriterTell1000FFI;

public static class FFI
{
    private abstract record Tree;
    private sealed record Leaf(int V) : Tree;
    private sealed record Branch(int V, Tree L, Tree R) : Tree;
    private sealed record Cons(int H, Cons T);

    private static Tree BuildTree(int d, int seed) =>
        d <= 0
            ? new Leaf((seed * 17 + 3) % 997)
            : new Branch((seed * 31 + d) % 997, BuildTree(d - 1, seed * 2 + 1), BuildTree(d - 1, seed * 2 + 2));

    private static Func<Cons, Cons> Collect(Tree t) => t switch
    {
        Leaf leaf => tail => new Cons(leaf.V, tail),
        Branch br => tail => new Cons(br.V, Collect(br.L)(Collect(br.R)(tail))),
        _ => tail => tail,
    };

    public static Func<object, object> MakeAction(int depth)
    {
        Tree tree = BuildTree(depth, 5);
        return countObj =>
        {
            _ = (int)countObj;
            Cons xs = Collect(tree)(null);
            int acc = 0;
            while (xs is not null)
            {
                acc = (acc * 31 + xs.H) % 1000003;
                xs = xs.T;
            }
            return acc;
        };
    }
}

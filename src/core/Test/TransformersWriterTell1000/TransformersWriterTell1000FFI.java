package ffi.Test.TransformersWriterTell1000;

import java.util.function.Function;
import java.util.function.UnaryOperator;

// FP-style native Java implementation (Endo difference-list writer); tree prepared once in makeAction.
public final class TransformersWriterTell1000FFIFfi {
    private TransformersWriterTell1000FFIFfi() {}

    private sealed interface BTree permits Leaf, Branch {}
    private record Leaf(int v) implements BTree {}
    private record Branch(int v, BTree l, BTree r) implements BTree {}
    private record Cons(int head, Cons tail) {}

    private static BTree buildTree(int d, int seed) {
        if (d <= 0) {
            return new Leaf((seed * 17 + 3) % 997);
        }
        return new Branch(
            (seed * 31 + d) % 997,
            buildTree(d - 1, seed * 2 + 1),
            buildTree(d - 1, seed * 2 + 2)
        );
    }

    private static UnaryOperator<Cons> collect(BTree tree) {
        if (tree instanceof Leaf leaf) {
            return tail -> new Cons(leaf.v(), tail);
        }
        Branch branch = (Branch) tree;
        UnaryOperator<Cons> left = collect(branch.l());
        UnaryOperator<Cons> right = collect(branch.r());
        return tail -> new Cons(branch.v(), left.apply(right.apply(tail)));
    }

    public static Function<Object, Object> makeAction(int depth) {
        final BTree tree = buildTree(depth, 5);
        return ignored -> {
            Cons xs = collect(tree).apply(null);
            int acc = 0;
            while (xs != null) {
                acc = (acc * 31 + xs.head()) % 1000003;
                xs = xs.tail();
            }
            return acc;
        };
    }
}

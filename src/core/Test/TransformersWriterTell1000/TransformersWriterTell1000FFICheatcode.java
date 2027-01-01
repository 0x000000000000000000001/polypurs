package ffi.Test.TransformersWriterTell1000;

import java.util.Arrays;
import java.util.function.Function;

// Imperative native Java implementation; tree fixture is prepared once in makeAction.
public final class TransformersWriterTell1000FFICheatcodeFfi {
    private TransformersWriterTell1000FFICheatcodeFfi() {}

    private static final class Node {
        final boolean leaf;
        final int v;
        final Node l;
        final Node r;

        Node(boolean leaf, int v, Node l, Node r) {
            this.leaf = leaf;
            this.v = v;
            this.l = l;
            this.r = r;
        }
    }

    private static Node buildTree(int d, int seed) {
        if (d <= 0) {
            return new Node(true, (seed * 17 + 3) % 997, null, null);
        }
        return new Node(
            false,
            (seed * 31 + d) % 997,
            buildTree(d - 1, seed * 2 + 1),
            buildTree(d - 1, seed * 2 + 2)
        );
    }

    public static Function<Object, Object> makeAction(int depth) {
        final Node tree = buildTree(depth, 5);
        final int initCap = Math.max(16, (1 << Math.min(20, Math.max(0, depth) + 1)));
        return ignored -> {
            int[] out = new int[initCap];
            int outLen = 0;
            Node[] stack = new Node[Math.max(16, depth + 4)];
            int sp = 0;
            stack[sp++] = tree;
            while (sp > 0) {
                Node n = stack[--sp];
                if (outLen >= out.length) {
                    out = Arrays.copyOf(out, out.length * 2);
                }
                out[outLen++] = n.v;
                if (!n.leaf) {
                    if (sp + 2 > stack.length) {
                        stack = Arrays.copyOf(stack, stack.length * 2);
                    }
                    stack[sp++] = n.r;
                    stack[sp++] = n.l;
                }
            }
            int acc = 0;
            for (int i = 0; i < outLen; i++) {
                acc = (acc * 31 + out[i]) % 1000003;
            }
            return acc;
        };
    }
}

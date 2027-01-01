package ffi.Test.AstTraverseState2000;

import java.util.function.Function;

// Imperative native Java implementation; immutable fixtures are prepared once in makeAction.
public final class AstTraverseState2000FFICheatcodeFfi {
    private static final int MOD = 1_000_003;
    private static final int TAG_LIT = 0;
    private static final int TAG_VAR = 1;
    private static final int TAG_APP = 2;
    private static final int TAG_LET = 3;
    private static final int TAG_BRANCH = 4;

    private AstTraverseState2000FFICheatcodeFfi() {}

    private static final class Node {
        final int tag;
        final int iv;
        final Node a;
        final Node b;
        final Node[] args;
        final Node[] pairConds;
        final Node[] pairBodies;

        Node(int tag, int iv, Node a, Node b, Node[] args, Node[] pairConds, Node[] pairBodies) {
            this.tag = tag;
            this.iv = iv;
            this.a = a;
            this.b = b;
            this.args = args;
            this.pairConds = pairConds;
            this.pairBodies = pairBodies;
        }
    }

    private static final class Rewriter {
        int state = 1;

        Node rewrite(Node n) {
            switch (n.tag) {
                case TAG_LIT, TAG_VAR -> {
                    return new Node(n.tag, n.iv, null, null, null, null, null);
                }
                case TAG_APP -> {
                    Node fn = rewrite(n.a);
                    Node[] src = n.args;
                    Node[] dst = new Node[src.length];
                    for (int i = 0; i < src.length; i++) {
                        dst[i] = rewrite(src[i]);
                    }
                    return new Node(TAG_APP, 0, fn, null, dst, null, null);
                }
                case TAG_LET -> {
                    Node rhs = rewrite(n.a);
                    Node body = rewrite(n.b);
                    int v = n.iv + state;
                    state++;
                    return new Node(TAG_LET, v, rhs, body, null, null, null);
                }
                default -> {
                    int len = n.pairConds.length;
                    Node[] conds = new Node[len];
                    Node[] bodies = new Node[len];
                    for (int i = 0; i < len; i++) {
                        conds[i] = rewrite(n.pairConds[i]);
                        bodies[i] = rewrite(n.pairBodies[i]);
                    }
                    Node fb = rewrite(n.a);
                    return new Node(TAG_BRANCH, 0, fb, null, null, conds, bodies);
                }
            }
        }
    }

    private static Node build(int n, int seed) {
        if (n <= 1) {
            if ((seed & 1) == 0) {
                return new Node(TAG_LIT, seed % 19, null, null, null, null, null);
            }
            return new Node(TAG_VAR, seed % 31, null, null, null, null, null);
        }
        int kind = seed % 3;
        if (kind == 0) {
            int k = n - 1;
            int a = k / 3;
            int b = (k - a) / 2;
            int c = k - a - b;
            Node fn = build(a, (int) (((long) seed * 3 + 1) % MOD));
            Node[] args = new Node[] {
                build(b, (int) (((long) seed * 5 + 2) % MOD)),
                build(c, (int) (((long) seed * 7 + 3) % MOD))
            };
            return new Node(TAG_APP, 0, fn, null, args, null, null);
        }
        if (kind == 1) {
            int leftN = (n - 1) / 2;
            int rightN = n - 1 - leftN;
            return new Node(
                TAG_LET,
                seed % 97,
                build(leftN, (int) (((long) seed * 11 + 5) % MOD)),
                build(rightN, (int) (((long) seed * 13 + 7) % MOD)),
                null,
                null,
                null
            );
        }
        int k = n - 1;
        int a = k / 3;
        int b = (k - a) / 2;
        int c = k - a - b;
        Node[] conds = new Node[] { build(a, (int) (((long) seed * 17 + 1) % MOD)) };
        Node[] bodies = new Node[] { build(b, (int) (((long) seed * 19 + 2) % MOD)) };
        Node fb = build(c, (int) (((long) seed * 23 + 3) % MOD));
        return new Node(TAG_BRANCH, 0, fb, null, null, conds, bodies);
    }

    private static int hash(Node n) {
        switch (n.tag) {
            case TAG_LIT -> {
                return (n.iv * 3 + 1) % MOD;
            }
            case TAG_VAR -> {
                return (n.iv * 5 + 2) % MOD;
            }
            case TAG_APP -> {
                long acc = (long) hash(n.a) * 7 + 3;
                Node[] args = n.args;
                for (int i = 0; i < args.length; i++) {
                    acc = (acc * 31 + hash(args[i])) % MOD;
                }
                return (int) acc;
            }
            case TAG_LET -> {
                return (int) (((long) n.iv * 11 + (long) hash(n.a) * 13 + (long) hash(n.b) * 17 + 5) % MOD);
            }
            default -> {
                long acc = (long) hash(n.a) + 7;
                Node[] conds = n.pairConds;
                Node[] bodies = n.pairBodies;
                for (int i = 0; i < conds.length; i++) {
                    acc = (acc * 29 + (long) hash(conds[i]) * 19 + (long) hash(bodies[i]) * 23) % MOD;
                }
                return (int) acc;
            }
        }
    }

    public static Function<Object, Object> makeAction(int size) {
        final Node tree = build(size, 17);
        return countObj -> {
            int count = (Integer) countObj;
            Node root = count == size ? tree : build(count, 17);
            Rewriter rewriter = new Rewriter();
            Node out = rewriter.rewrite(root);
            return hash(out);
        };
    }
}

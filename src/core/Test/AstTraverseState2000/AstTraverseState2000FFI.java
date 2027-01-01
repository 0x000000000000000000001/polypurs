package ffi.Test.AstTraverseState2000;

import java.util.ArrayList;
import java.util.List;
import java.util.function.Function;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class AstTraverseState2000FFIFfi {
    private static final int MOD = 1_000_003;

    private AstTraverseState2000FFIFfi() {}

    private sealed interface Node permits Lit, Var, App, Let, Branch {}

    private record Lit(int value) implements Node {}

    private record Var(int id) implements Node {}

    private record App(Node fn, List<Node> args) implements Node {}

    private record Let(int id, Node rhs, Node body) implements Node {}

    private record Pair(Node cond, Node branch) {}

    private record Branch(List<Pair> pairs, Node fallback) implements Node {}

    private record RewriteResult(Node node, int state) {}

    private static int modP(long x) {
        return Math.floorMod(x, MOD);
    }

    private static Node build(int n, int seed) {
        if (n <= 1) {
            if (Math.floorMod(seed, 2) == 0) {
                return new Lit(Math.floorMod(seed, 19));
            }
            return new Var(Math.floorMod(seed, 31));
        }
        int kind = Math.floorMod(seed, 3);
        if (kind == 0) {
            int k = n - 1;
            int a = k / 3;
            int b = (k - a) / 2;
            int c = k - a - b;
            return new App(
                build(a, modP((long) seed * 3 + 1)),
                List.of(
                    build(b, modP((long) seed * 5 + 2)),
                    build(c, modP((long) seed * 7 + 3))
                )
            );
        }
        if (kind == 1) {
            int leftN = (n - 1) / 2;
            int rightN = n - 1 - leftN;
            return new Let(
                Math.floorMod(seed, 97),
                build(leftN, modP((long) seed * 11 + 5)),
                build(rightN, modP((long) seed * 13 + 7))
            );
        }
        int k = n - 1;
        int a = k / 3;
        int b = (k - a) / 2;
        int c = k - a - b;
        return new Branch(
            List.of(new Pair(
                build(a, modP((long) seed * 17 + 1)),
                build(b, modP((long) seed * 19 + 2))
            )),
            build(c, modP((long) seed * 23 + 3))
        );
    }

    private static RewriteResult rewrite(Node node, int st) {
        if (node instanceof Lit lit) {
            return new RewriteResult(new Lit(lit.value()), st);
        }
        if (node instanceof Var v) {
            return new RewriteResult(new Var(v.id()), st);
        }
        if (node instanceof App app) {
            RewriteResult fnRes = rewrite(app.fn(), st);
            int curSt = fnRes.state();
            List<Node> outArgs = new ArrayList<>(app.args().size());
            for (Node arg : app.args()) {
                RewriteResult argRes = rewrite(arg, curSt);
                outArgs.add(argRes.node());
                curSt = argRes.state();
            }
            return new RewriteResult(new App(fnRes.node(), List.copyOf(outArgs)), curSt);
        }
        if (node instanceof Let letNode) {
            RewriteResult rhsRes = rewrite(letNode.rhs(), st);
            RewriteResult bodyRes = rewrite(letNode.body(), rhsRes.state());
            int curSt = bodyRes.state();
            return new RewriteResult(
                new Let(letNode.id() + curSt, rhsRes.node(), bodyRes.node()),
                curSt + 1
            );
        }
        Branch branch = (Branch) node;
        int curSt = st;
        List<Pair> outPairs = new ArrayList<>(branch.pairs().size());
        for (Pair p : branch.pairs()) {
            RewriteResult cRes = rewrite(p.cond(), curSt);
            RewriteResult bRes = rewrite(p.branch(), cRes.state());
            outPairs.add(new Pair(cRes.node(), bRes.node()));
            curSt = bRes.state();
        }
        RewriteResult fbRes = rewrite(branch.fallback(), curSt);
        return new RewriteResult(new Branch(List.copyOf(outPairs), fbRes.node()), fbRes.state());
    }

    private static int hash(Node node) {
        if (node instanceof Lit lit) {
            return modP((long) lit.value() * 3 + 1);
        }
        if (node instanceof Var v) {
            return modP((long) v.id() * 5 + 2);
        }
        if (node instanceof App app) {
            long acc = (long) hash(app.fn()) * 7 + 3;
            for (Node arg : app.args()) {
                acc = modP(acc * 31 + hash(arg));
            }
            return (int) acc;
        }
        if (node instanceof Let letNode) {
            return modP(
                (long) letNode.id() * 11
                    + (long) hash(letNode.rhs()) * 13
                    + (long) hash(letNode.body()) * 17
                    + 5
            );
        }
        Branch branch = (Branch) node;
        long acc = (long) hash(branch.fallback()) + 7;
        for (Pair p : branch.pairs()) {
            acc = modP(acc * 29 + (long) hash(p.cond()) * 19 + (long) hash(p.branch()) * 23);
        }
        return (int) acc;
    }

    public static Function<Object, Object> makeAction(int size) {
        final Node tree = build(size, 17);
        return countObj -> {
            int count = (Integer) countObj;
            Node root = count == size ? tree : build(count, 17);
            RewriteResult rewritten = rewrite(root, 1);
            return hash(rewritten.node());
        };
    }
}

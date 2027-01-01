package ffi.Test.AstRewrite10000;

import java.util.function.Function;

// FP-style native Java implementation; immutable AST fixture is prepared once in makeAction.
public final class AstRewrite10000FFIFfi {
    private AstRewrite10000FFIFfi() {}

    private sealed interface Expr permits ELit, EVar, ENeg, EAdd, EMul, EIf {}
    private record ELit(int v) implements Expr {}
    private record EVar(int v) implements Expr {}
    private record ENeg(Expr e) implements Expr {}
    private record EAdd(Expr l, Expr r) implements Expr {}
    private record EMul(Expr l, Expr r) implements Expr {}
    private record EIf(Expr c, Expr t, Expr f) implements Expr {}

    private static Expr buildExpr(int n, int seed) {
        if (n <= 1) {
            return (seed % 3 == 0) ? new EVar(seed % 31) : new ELit(seed % 7);
        }
        if (n == 2) {
            return new ENeg(buildExpr(1, (seed + 1) % 100003));
        }
        return switch (seed % 4) {
            case 0 -> {
                int l = (n - 1) / 2;
                yield new EAdd(
                    buildExpr(l, (seed * 3 + 1) % 100003),
                    buildExpr(n - 1 - l, (seed * 5 + 2) % 100003)
                );
            }
            case 1 -> {
                int l = (n - 1) / 2;
                yield new EMul(
                    buildExpr(l, (seed * 7 + 3) % 100003),
                    buildExpr(n - 1 - l, (seed * 11 + 4) % 100003)
                );
            }
            case 2 -> new ENeg(buildExpr(n - 1, (seed + 13) % 100003));
            default -> {
                int a = (n - 1) / 3;
                int b = (n - 1 - a) / 2;
                yield new EIf(
                    buildExpr(a, (seed + 1) % 100003),
                    buildExpr(b, (seed + 2) % 100003),
                    buildExpr(n - 1 - a - b, (seed + 3) % 100003)
                );
            }
        };
    }

    private static Expr rewrite(Expr expr) {
        if (expr instanceof ELit lit) {
            return new ELit(lit.v());
        }
        if (expr instanceof EVar var) {
            return new EVar(var.v() + 1);
        }
        if (expr instanceof ENeg neg) {
            Expr r = rewrite(neg.e());
            if (r instanceof ENeg inner) {
                return inner.e();
            }
            if (r instanceof ELit lit) {
                return new ELit((10007 - lit.v()) % 10007);
            }
            return new ENeg(r);
        }
        if (expr instanceof EAdd add) {
            Expr l = rewrite(add.l());
            Expr r = rewrite(add.r());
            if (l instanceof ELit ll && r instanceof ELit rl) {
                return new ELit((ll.v() + rl.v()) % 10007);
            }
            if (r instanceof ELit rl && rl.v() == 0) {
                return l;
            }
            if (l instanceof ELit ll && ll.v() == 0) {
                return r;
            }
            return new EAdd(l, r);
        }
        if (expr instanceof EMul mul) {
            Expr l = rewrite(mul.l());
            Expr r = rewrite(mul.r());
            if (l instanceof ELit ll && r instanceof ELit rl) {
                return new ELit((ll.v() * rl.v()) % 10007);
            }
            if ((r instanceof ELit rl && rl.v() == 0) || (l instanceof ELit ll && ll.v() == 0)) {
                return new ELit(0);
            }
            if (r instanceof ELit rl && rl.v() == 1) {
                return l;
            }
            if (l instanceof ELit ll && ll.v() == 1) {
                return r;
            }
            return new EMul(l, r);
        }
        EIf cond = (EIf) expr;
        Expr c = rewrite(cond.c());
        if (c instanceof ELit cl) {
            return cl.v() == 0 ? rewrite(cond.f()) : rewrite(cond.t());
        }
        return new EIf(c, rewrite(cond.t()), rewrite(cond.f()));
    }

    private static int hashExpr(Expr expr) {
        if (expr instanceof ELit lit) {
            return (lit.v() * 3 + 1) % 1000003;
        }
        if (expr instanceof EVar var) {
            return (var.v() * 5 + 2) % 1000003;
        }
        if (expr instanceof ENeg neg) {
            return (hashExpr(neg.e()) * 7 + 3) % 1000003;
        }
        if (expr instanceof EAdd add) {
            return (hashExpr(add.l()) * 11 + hashExpr(add.r()) * 13 + 5) % 1000003;
        }
        if (expr instanceof EMul mul) {
            return (hashExpr(mul.l()) * 17 + hashExpr(mul.r()) * 19 + 7) % 1000003;
        }
        EIf cond = (EIf) expr;
        return (hashExpr(cond.c()) * 23 + hashExpr(cond.t()) * 29 + hashExpr(cond.f()) * 31 + 11) % 1000003;
    }

    public static Function<Object, Object> makeAction(int size) {
        final Expr ast = buildExpr(size, 17);
        return ignored -> hashExpr(rewrite(ast));
    }
}

package ffi.Test.PerceusCFold12;

import java.util.function.Function;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class PerceusCFold12FFIFfi {
    private static final int MOD = 1_000_003;

    private PerceusCFold12FFIFfi() {}

    private sealed interface Expr permits Var, Val, Add, Mul {}

    private record Var(int id) implements Expr {}

    private record Val(int value) implements Expr {}

    private record Add(Expr left, Expr right) implements Expr {}

    private record Mul(Expr left, Expr right) implements Expr {}

    private static int modP(long x) {
        return Math.floorMod(x, MOD);
    }

    private static Expr mkExpr(int n, int v) {
        if (n <= 0) {
            return v == 0 ? new Var(1) : new Val(v);
        }
        return new Add(mkExpr(n - 1, v + 1), mkExpr(n - 1, Math.max(v - 1, 0)));
    }

    private static Expr appendAdd(Expr e1, Expr e2) {
        if (e1 instanceof Add a) {
            return new Add(a.left(), appendAdd(a.right(), e2));
        }
        return new Add(e1, e2);
    }

    private static Expr appendMul(Expr e1, Expr e2) {
        if (e1 instanceof Mul m) {
            return new Mul(m.left(), appendMul(m.right(), e2));
        }
        return new Mul(e1, e2);
    }

    private static Expr reassoc(Expr e) {
        if (e instanceof Add a) {
            return appendAdd(reassoc(a.left()), reassoc(a.right()));
        }
        if (e instanceof Mul m) {
            return appendMul(reassoc(m.left()), reassoc(m.right()));
        }
        return e;
    }

    private static Expr constFolding(Expr e) {
        if (e instanceof Add add) {
            Expr a = constFolding(add.left());
            Expr b = constFolding(add.right());
            if (a instanceof Val va && b instanceof Val vb) {
                return new Val(modP((long) va.value() + vb.value()));
            }
            if (a instanceof Val va && b instanceof Add ab) {
                if (ab.right() instanceof Val vb) {
                    return new Add(new Val(modP((long) va.value() + vb.value())), ab.left());
                }
                if (ab.left() instanceof Val vb) {
                    return new Add(new Val(modP((long) va.value() + vb.value())), ab.right());
                }
            }
            return new Add(a, b);
        }
        if (e instanceof Mul mul) {
            Expr a = constFolding(mul.left());
            Expr b = constFolding(mul.right());
            if (a instanceof Val va && b instanceof Val vb) {
                return new Val(modP((long) va.value() * vb.value()));
            }
            if (a instanceof Val va && b instanceof Mul mb) {
                if (mb.right() instanceof Val vb) {
                    return new Mul(new Val(modP((long) va.value() * vb.value())), mb.left());
                }
                if (mb.left() instanceof Val vb) {
                    return new Mul(new Val(modP((long) va.value() * vb.value())), mb.right());
                }
            }
            return new Mul(a, b);
        }
        return e;
    }

    private static int eval(Expr e) {
        if (e instanceof Var) {
            return 0;
        }
        if (e instanceof Val v) {
            return v.value();
        }
        if (e instanceof Add a) {
            return modP((long) eval(a.left()) + eval(a.right()));
        }
        Mul m = (Mul) e;
        return modP((long) eval(m.left()) * eval(m.right()));
    }

    public static Function<Object, Object> makeAction(int size) {
        return countObj -> {
            int n = Math.max(0, (Integer) countObj);
            Expr e = mkExpr(n, 1);
            int v1 = eval(e);
            int v2 = eval(constFolding(reassoc(e)));
            return modP((long) v1 * 3 + v2);
        };
    }
}

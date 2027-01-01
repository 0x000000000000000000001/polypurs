package ffi.Test.PerceusDeriv6;

import java.util.function.Function;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class PerceusDeriv6FFIFfi {
    private static final int MOD = 1_000_003;

    private PerceusDeriv6FFIFfi() {}

    private sealed interface Expr permits Val, Var, Add, Mul, Pow, Ln {}

    private record Val(int value) implements Expr {}

    private record Var(int id) implements Expr {}

    private record Add(Expr left, Expr right) implements Expr {}

    private record Mul(Expr left, Expr right) implements Expr {}

    private record Pow(Expr base, Expr exp) implements Expr {}

    private record Ln(Expr inner) implements Expr {}

    private static int modP(long x) {
        return Math.floorMod(x, MOD);
    }

    private static int pown(int a, int n) {
        return pownGo(a, n, 1);
    }

    private static int pownGo(int a, int k, int acc) {
        if (k <= 0) {
            return acc;
        }
        return pownGo(a, k - 1, modP((long) acc * a));
    }

    private static Expr addE(Expr a, Expr b) {
        if (a instanceof Val va && b instanceof Val vb) {
            return new Val(modP((long) va.value() + vb.value()));
        }
        if (a instanceof Val va && va.value() == 0) {
            return b;
        }
        if (b instanceof Val vb && vb.value() == 0) {
            return a;
        }
        if (b instanceof Val) {
            return addE(b, a);
        }
        if (a instanceof Val va && b instanceof Add ab && ab.left() instanceof Val vm) {
            return addE(new Val(modP((long) va.value() + vm.value())), ab.right());
        }
        if (b instanceof Add ab && ab.left() instanceof Val vn) {
            return addE(vn, addE(a, ab.right()));
        }
        if (a instanceof Add aa) {
            return addE(aa.left(), addE(aa.right(), b));
        }
        return new Add(a, b);
    }

    private static Expr mulE(Expr a, Expr b) {
        if (a instanceof Val va && b instanceof Val vb) {
            return new Val(modP((long) va.value() * vb.value()));
        }
        if ((a instanceof Val va && va.value() == 0) || (b instanceof Val vb && vb.value() == 0)) {
            return new Val(0);
        }
        if (a instanceof Val va && va.value() == 1) {
            return b;
        }
        if (b instanceof Val vb && vb.value() == 1) {
            return a;
        }
        if (b instanceof Val) {
            return mulE(b, a);
        }
        if (a instanceof Val va && b instanceof Mul mb && mb.left() instanceof Val vm) {
            return mulE(new Val(modP((long) va.value() * vm.value())), mb.right());
        }
        if (b instanceof Mul mb && mb.left() instanceof Val vn) {
            return mulE(vn, mulE(a, mb.right()));
        }
        if (a instanceof Mul ma) {
            return mulE(ma.left(), mulE(ma.right(), b));
        }
        return new Mul(a, b);
    }

    private static Expr powE(Expr a, Expr b) {
        if (a instanceof Val va && b instanceof Val vb) {
            return new Val(pown(va.value(), vb.value()));
        }
        if (b instanceof Val vb && vb.value() == 0) {
            return new Val(1);
        }
        if (b instanceof Val vb && vb.value() == 1) {
            return a;
        }
        if (a instanceof Val va && va.value() == 0) {
            return new Val(0);
        }
        return new Pow(a, b);
    }

    private static Expr lnE(Expr a) {
        if (a instanceof Val va && va.value() == 1) {
            return new Val(0);
        }
        return new Ln(a);
    }

    private static Expr deriv(int x, Expr e) {
        if (e instanceof Val) {
            return new Val(0);
        }
        if (e instanceof Var v) {
            return new Val(x == v.id() ? 1 : 0);
        }
        if (e instanceof Add add) {
            return addE(deriv(x, add.left()), deriv(x, add.right()));
        }
        if (e instanceof Mul mul) {
            return addE(
                mulE(mul.left(), deriv(x, mul.right())),
                mulE(mul.right(), deriv(x, mul.left()))
            );
        }
        if (e instanceof Pow pow) {
            Expr f = pow.base();
            Expr g = pow.exp();
            return mulE(
                powE(f, g),
                addE(
                    mulE(mulE(g, deriv(x, f)), powE(f, new Val(-1))),
                    mulE(lnE(f), deriv(x, g))
                )
            );
        }
        Ln ln = (Ln) e;
        Expr f = ln.inner();
        return mulE(deriv(x, f), powE(f, new Val(-1)));
    }

    private static int countNodes(Expr e) {
        if (e instanceof Val || e instanceof Var) {
            return 1;
        }
        if (e instanceof Add add) {
            return 1 + countNodes(add.left()) + countNodes(add.right());
        }
        if (e instanceof Mul mul) {
            return 1 + countNodes(mul.left()) + countNodes(mul.right());
        }
        if (e instanceof Pow pow) {
            return 1 + countNodes(pow.base()) + countNodes(pow.exp());
        }
        return 1 + countNodes(((Ln) e).inner());
    }

    private static int nest(int i, Expr e, int acc) {
        if (i <= 0) {
            return acc;
        }
        Expr next = deriv(1, e);
        int c = countNodes(next);
        return nest(i - 1, next, modP((long) acc * 31 + c));
    }

    public static Function<Object, Object> makeAction(int size) {
        return countObj -> {
            int count = (Integer) countObj;
            Expr init = new Pow(new Var(1), new Var(1));
            return nest(count, init, 0);
        };
    }
}

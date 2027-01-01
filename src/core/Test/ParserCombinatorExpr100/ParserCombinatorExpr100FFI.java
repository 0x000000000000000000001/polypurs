package ffi.Test.ParserCombinatorExpr100;

import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation (AST + recursive-descent combinators); fixtures prepared once.
public final class ParserCombinatorExpr100FFIFfi {
    private ParserCombinatorExpr100FFIFfi() {}

    private sealed interface Expr permits Lit, Add, Sub, Mul {}
    private record Lit(int v) implements Expr {}
    private record Add(Expr l, Expr r) implements Expr {}
    private record Sub(Expr l, Expr r) implements Expr {}
    private record Mul(Expr l, Expr r) implements Expr {}

    private record ParseRes(boolean ok, int pos, Expr expr) {}

    private static int evalExpr(Expr e) {
        if (e instanceof Lit lit) {
            return lit.v();
        }
        if (e instanceof Add add) {
            return evalExpr(add.l()) + evalExpr(add.r());
        }
        if (e instanceof Sub sub) {
            return evalExpr(sub.l()) - evalExpr(sub.r());
        }
        Mul mul = (Mul) e;
        return evalExpr(mul.l()) * evalExpr(mul.r());
    }

    private static ParseRes parseAtom(String s, int i) {
        int len = s.length();
        if (i < len && s.charAt(i) == '(') {
            ParseRes inner = parseExpr(s, i + 1);
            if (inner.ok() && inner.pos() < len && s.charAt(inner.pos()) == ')') {
                return new ParseRes(true, inner.pos() + 1, inner.expr());
            }
            return new ParseRes(false, i, null);
        }
        int j = i;
        int v = 0;
        while (j < len) {
            int d = s.charAt(j) - '0';
            if (d < 0 || d > 9) {
                break;
            }
            v = v * 10 + d;
            j++;
        }
        return j > i ? new ParseRes(true, j, new Lit(v)) : new ParseRes(false, i, null);
    }

    private static ParseRes parseTerm(String s, int i) {
        ParseRes lhs = parseAtom(s, i);
        if (!lhs.ok()) {
            return lhs;
        }
        int len = s.length();
        while (lhs.pos() < len && s.charAt(lhs.pos()) == '*') {
            ParseRes rhs = parseAtom(s, lhs.pos() + 1);
            if (!rhs.ok()) {
                break;
            }
            lhs = new ParseRes(true, rhs.pos(), new Mul(lhs.expr(), rhs.expr()));
        }
        return lhs;
    }

    private static ParseRes parseExpr(String s, int i) {
        ParseRes lhs = parseTerm(s, i);
        if (!lhs.ok()) {
            return lhs;
        }
        int len = s.length();
        while (lhs.pos() < len) {
            char ch = s.charAt(lhs.pos());
            if (ch != '+' && ch != '-') {
                break;
            }
            ParseRes rhs = parseTerm(s, lhs.pos() + 1);
            if (!rhs.ok()) {
                break;
            }
            Expr node = ch == '+' ? new Add(lhs.expr(), rhs.expr()) : new Sub(lhs.expr(), rhs.expr());
            lhs = new ParseRes(true, rhs.pos(), node);
        }
        return lhs;
    }

    private static String mkExpr(int i) {
        int a = (i * 7 + 3) % 40 + 1;
        int b = (i * 11 + 5) % 30 + 1;
        int c = (i * 13 + 2) % 15 + 1;
        int d = (i * 5 + 1) % 12 + 1;
        return "(" + a + "+" + b + ")*" + c + "-(" + d + "*" + (c + 1) + "+" + a + ")+(" + b + "+" + d + ")*3";
    }

    public static Function<Object, Object> makeAction(int size) {
        final List<String> exprs = IntStream.range(0, Math.max(0, size))
            .mapToObj(ParserCombinatorExpr100FFIFfi::mkExpr)
            .toList();
        return arg -> {
            int count = ((Integer) arg).intValue();
            List<String> slice = count == exprs.size() ? exprs : exprs.subList(0, count);
            int acc = 0;
            for (String s : slice) {
                ParseRes r = parseExpr(s, 0);
                if (r.ok()) {
                    acc = (((acc + evalExpr(r.expr()) + 1000003) % 1000003) + 1000003) % 1000003;
                } else {
                    acc -= 1;
                }
            }
            return acc;
        };
    }
}

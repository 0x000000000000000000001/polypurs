package ffi.Test.DslExprEval500;

import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class DslExprEval500FFIFfi {
    private static final int MOD = 1_000_003;

    private DslExprEval500FFIFfi() {}

    private sealed interface Expr permits Lit, Var, Add, Sub, Mul, Let, IfPos {}

    private record Lit(int value) implements Expr {}

    private record Var(String name) implements Expr {}

    private record Add(Expr left, Expr right) implements Expr {}

    private record Sub(Expr left, Expr right) implements Expr {}

    private record Mul(Expr left, Expr right) implements Expr {}

    private record Let(String name, Expr rhs, Expr body) implements Expr {}

    private record IfPos(Expr cond, Expr thenBranch, Expr elseBranch) implements Expr {}

    private sealed interface EnvMap permits EmptyEnv, EnvNode {}

    private record EmptyEnv() implements EnvMap {}

    private record EnvNode(String key, int value, EnvMap left, EnvMap right) implements EnvMap {}

    private record ParseResult<T>(T value, int pos) {}

    private static final EnvMap EMPTY_ENV = new EmptyEnv();

    private static int modP(long x) {
        return Math.floorMod(x, MOD);
    }

    private static int envLookup(EnvMap env, String key) {
        if (env instanceof EnvNode node) {
            int cmp = key.compareTo(node.key());
            if (cmp < 0) {
                return envLookup(node.left(), key);
            }
            if (cmp > 0) {
                return envLookup(node.right(), key);
            }
            return node.value();
        }
        return 0;
    }

    private static EnvMap envInsert(EnvMap env, String key, int val) {
        if (env instanceof EnvNode node) {
            int cmp = key.compareTo(node.key());
            if (cmp < 0) {
                return new EnvNode(node.key(), node.value(), envInsert(node.left(), key, val), node.right());
            }
            if (cmp > 0) {
                return new EnvNode(node.key(), node.value(), node.left(), envInsert(node.right(), key, val));
            }
            return new EnvNode(key, val, node.left(), node.right());
        }
        return new EnvNode(key, val, EMPTY_ENV, EMPTY_ENV);
    }

    private static int skipWs(String s, int i) {
        if (i < s.length() && s.charAt(i) == ' ') {
            return skipWs(s, i + 1);
        }
        return i;
    }

    private static boolean isDigit(char c) {
        return c >= '0' && c <= '9';
    }

    private static boolean isAlpha(char c) {
        return c >= 'a' && c <= 'z';
    }

    private static ParseResult<Integer> parseNum(String s, int i, int acc) {
        if (i < s.length() && isDigit(s.charAt(i))) {
            return parseNum(s, i + 1, acc * 10 + (s.charAt(i) - '0'));
        }
        return new ParseResult<>(acc, i);
    }

    private static ParseResult<String> parseIdent(String s, int start, int i) {
        if (i < s.length() && (isAlpha(s.charAt(i)) || isDigit(s.charAt(i)))) {
            return parseIdent(s, start, i + 1);
        }
        return new ParseResult<>(s.substring(start, i), i);
    }

    private static ParseResult<Expr> parseExpr(String s, int i0) {
        int i = skipWs(s, i0);
        if (s.startsWith("let ", i)) {
            int nstart = skipWs(s, i + 4);
            ParseResult<String> nameRes = parseIdent(s, nstart, nstart);
            int iEq = skipWs(s, nameRes.pos());
            ParseResult<Expr> rhsRes = parseExpr(s, iEq + 1);
            int iIn = skipWs(s, rhsRes.pos());
            ParseResult<Expr> bodyRes = parseExpr(s, iIn + 3);
            return new ParseResult<>(new Let(nameRes.value(), rhsRes.value(), bodyRes.value()), bodyRes.pos());
        }
        if (s.startsWith("if ", i)) {
            ParseResult<Expr> condRes = parseExpr(s, i + 3);
            int iQ = skipWs(s, condRes.pos());
            ParseResult<Expr> thenRes = parseExpr(s, iQ + 1);
            int iC = skipWs(s, thenRes.pos());
            ParseResult<Expr> elseRes = parseExpr(s, iC + 1);
            return new ParseResult<>(
                new IfPos(condRes.value(), thenRes.value(), elseRes.value()),
                elseRes.pos()
            );
        }
        return parseAdd(s, i);
    }

    private static ParseResult<Expr> parseAdd(String s, int i0) {
        ParseResult<Expr> lhs = parseMul(s, i0);
        return parseAddGo(s, lhs.value(), lhs.pos());
    }

    private static ParseResult<Expr> parseAddGo(String s, Expr acc, int i) {
        int j = skipWs(s, i);
        if (j < s.length() && s.charAt(j) == '+') {
            ParseResult<Expr> rhs = parseMul(s, j + 1);
            return parseAddGo(s, new Add(acc, rhs.value()), rhs.pos());
        }
        if (j < s.length() && s.charAt(j) == '-') {
            ParseResult<Expr> rhs = parseMul(s, j + 1);
            return parseAddGo(s, new Sub(acc, rhs.value()), rhs.pos());
        }
        return new ParseResult<>(acc, j);
    }

    private static ParseResult<Expr> parseMul(String s, int i0) {
        ParseResult<Expr> lhs = parseAtom(s, i0);
        return parseMulGo(s, lhs.value(), lhs.pos());
    }

    private static ParseResult<Expr> parseMulGo(String s, Expr acc, int i) {
        int j = skipWs(s, i);
        if (j < s.length() && s.charAt(j) == '*') {
            ParseResult<Expr> rhs = parseAtom(s, j + 1);
            return parseMulGo(s, new Mul(acc, rhs.value()), rhs.pos());
        }
        return new ParseResult<>(acc, j);
    }

    private static ParseResult<Expr> parseAtom(String s, int i0) {
        int i = skipWs(s, i0);
        if (i >= s.length()) {
            return new ParseResult<>(new Lit(0), i);
        }
        char c = s.charAt(i);
        if (c == '(') {
            ParseResult<Expr> inner = parseExpr(s, i + 1);
            int i2 = skipWs(s, inner.pos());
            return new ParseResult<>(inner.value(), i2 + 1);
        }
        if (isDigit(c)) {
            ParseResult<Integer> num = parseNum(s, i, 0);
            return new ParseResult<>(new Lit(num.value()), num.pos());
        }
        if (isAlpha(c)) {
            ParseResult<String> ident = parseIdent(s, i, i);
            return new ParseResult<>(new Var(ident.value()), ident.pos());
        }
        return new ParseResult<>(new Lit(0), i);
    }

    private static int eval(EnvMap env, Expr expr) {
        if (expr instanceof Lit lit) {
            return lit.value();
        }
        if (expr instanceof Var v) {
            return envLookup(env, v.name());
        }
        if (expr instanceof Add add) {
            return modP((long) eval(env, add.left()) + eval(env, add.right()));
        }
        if (expr instanceof Sub sub) {
            return modP((long) eval(env, sub.left()) - eval(env, sub.right()) + MOD);
        }
        if (expr instanceof Mul mul) {
            return modP((long) eval(env, mul.left()) * eval(env, mul.right()));
        }
        if (expr instanceof Let letExpr) {
            int v = eval(env, letExpr.rhs());
            return eval(envInsert(env, letExpr.name(), v), letExpr.body());
        }
        IfPos ifPos = (IfPos) expr;
        return eval(env, ifPos.cond()) > 0
            ? eval(env, ifPos.thenBranch())
            : eval(env, ifPos.elseBranch());
    }

    private static List<String> buildPrograms(int size) {
        int n = Math.max(0, size);
        return IntStream.range(0, n)
            .mapToObj(i -> {
                int a = Math.floorMod(i * 7 + 3, 41) + 1;
                int b = Math.floorMod(i * 11 + 5, 29) + 1;
                int c = Math.floorMod(i * 13 + 2, 19) + 1;
                return "let x = " + a + " * " + b + " + " + c
                    + " in let y = x - " + b + " * 3 in if y ? (x + y) * " + c + " : x * 2 + " + a;
            })
            .toList();
    }

    public static Function<Object, Object> makeAction(int size) {
        final List<String> progs = buildPrograms(size);
        return countObj -> {
            int count = (Integer) countObj;
            int k = Math.min(Math.max(0, count), progs.size());
            long acc = 0;
            for (int i = 0; i < k; i++) {
                ParseResult<Expr> parsed = parseExpr(progs.get(i), 0);
                acc = modP(acc * 31 + eval(EMPTY_ENV, parsed.value()));
            }
            return (int) acc;
        };
    }
}

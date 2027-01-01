package ffi.Test.DslRegexDeriv500;

import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class DslRegexDeriv500FFIFfi {
    private static final int MOD = 1_000_003;

    private DslRegexDeriv500FFIFfi() {}

    private sealed interface Regex permits Empty, Eps, Lit, Alt, Seq, Star {}

    private record Empty() implements Regex {}

    private record Eps() implements Regex {}

    private record Lit(char ch) implements Regex {}

    private record Alt(Regex left, Regex right) implements Regex {}

    private record Seq(Regex left, Regex right) implements Regex {}

    private record Star(Regex inner) implements Regex {}

    private static final Regex EMPTY = new Empty();
    private static final Regex EPS = new Eps();

    private static boolean nullable(Regex r) {
        if (r instanceof Empty || r instanceof Lit) {
            return false;
        }
        if (r instanceof Eps || r instanceof Star) {
            return true;
        }
        if (r instanceof Alt alt) {
            return nullable(alt.left()) || nullable(alt.right());
        }
        Seq seq = (Seq) r;
        return nullable(seq.left()) && nullable(seq.right());
    }

    private static Regex mkAlt(Regex a, Regex b) {
        if (a instanceof Empty) {
            return b;
        }
        if (b instanceof Empty) {
            return a;
        }
        if (a == b || a.equals(b)) {
            return a;
        }
        return new Alt(a, b);
    }

    private static Regex mkSeq(Regex a, Regex b) {
        if (a instanceof Empty || b instanceof Empty) {
            return EMPTY;
        }
        if (a instanceof Eps) {
            return b;
        }
        if (b instanceof Eps) {
            return a;
        }
        return new Seq(a, b);
    }

    private static Regex deriv(char c, Regex r) {
        if (r instanceof Empty || r instanceof Eps) {
            return EMPTY;
        }
        if (r instanceof Lit lit) {
            return lit.ch() == c ? EPS : EMPTY;
        }
        if (r instanceof Alt alt) {
            return mkAlt(deriv(c, alt.left()), deriv(c, alt.right()));
        }
        if (r instanceof Seq seq) {
            Regex da = mkSeq(deriv(c, seq.left()), seq.right());
            return nullable(seq.left()) ? mkAlt(da, deriv(c, seq.right())) : da;
        }
        Star star = (Star) r;
        return mkSeq(deriv(c, star.inner()), r);
    }

    private static boolean matchesGo(Regex r, String s, int i, int n) {
        if (r instanceof Empty) {
            return false;
        }
        if (i >= n) {
            return nullable(r);
        }
        return matchesGo(deriv(s.charAt(i), r), s, i + 1, n);
    }

    private static boolean matches(Regex pattern, String s) {
        return matchesGo(pattern, s, 0, s.length());
    }

    private static Regex buildPattern() {
        Regex ab = new Star(new Alt(new Lit('a'), new Lit('b')));
        return new Seq(
            ab,
            new Seq(new Lit('a'), new Seq(new Lit('b'), new Seq(new Lit('b'), ab)))
        );
    }

    private static List<String> buildSamples(int size) {
        String[] bodies = new String[] {
            "aababbaaba",
            "bbbaabaaab",
            "abababbbaa",
            "aaaaaaaaab",
            "bababababb"
        };
        int n = Math.max(0, size);
        return IntStream.range(0, n)
            .mapToObj(i -> {
                String body = bodies[i % 5];
                return (i & 1) == 0 ? body + "ab" : "ba" + body;
            })
            .toList();
    }

    public static Function<Object, Object> makeAction(int size) {
        final Regex pattern = buildPattern();
        final List<String> samples = buildSamples(size);
        return countObj -> {
            int count = (Integer) countObj;
            int k = Math.min(Math.max(0, count), samples.size());
            long acc = 0;
            for (int i = 0; i < k; i++) {
                long next = matches(pattern, samples.get(i)) ? acc * 3 + 1 : acc * 3;
                acc = Math.floorMod(next, MOD);
            }
            return (int) acc;
        };
    }
}

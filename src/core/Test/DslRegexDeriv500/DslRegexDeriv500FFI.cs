using System;
using System.Linq;

namespace Test.DslRegexDeriv500FFI;

public static class FFI
{
    private const int Mod = 1000003;

    private abstract record Regex;
    private sealed record Empty : Regex;
    private sealed record Eps : Regex;
    private sealed record Lit(char Ch) : Regex;
    private sealed record Alt(Regex Left, Regex Right) : Regex;
    private sealed record Seq(Regex Left, Regex Right) : Regex;
    private sealed record Star(Regex Inner) : Regex;

    private static readonly Regex EmptyRx = new Empty();
    private static readonly Regex EpsRx = new Eps();

    private static bool Nullable(Regex r) => r switch
    {
        Empty => false,
        Lit => false,
        Eps => true,
        Star => true,
        Alt(Regex a, Regex b) => Nullable(a) || Nullable(b),
        Seq(Regex a, Regex b) => Nullable(a) && Nullable(b),
        _ => false
    };

    private static Regex MkAlt(Regex a, Regex b)
    {
        if (a is Empty) return b;
        if (b is Empty) return a;
        return a.Equals(b) ? a : new Alt(a, b);
    }

    private static Regex MkSeq(Regex a, Regex b)
    {
        if (a is Empty || b is Empty) return EmptyRx;
        if (a is Eps) return b;
        if (b is Eps) return a;
        return new Seq(a, b);
    }

    private static Regex Deriv(char c, Regex r) => r switch
    {
        Empty => EmptyRx,
        Eps => EmptyRx,
        Lit l => l.Ch == c ? EpsRx : EmptyRx,
        Alt(Regex a, Regex b) => MkAlt(Deriv(c, a), Deriv(c, b)),
        Seq(Regex a, Regex b) =>
            Nullable(a)
                ? MkAlt(MkSeq(Deriv(c, a), b), Deriv(c, b))
                : MkSeq(Deriv(c, a), b),
        Star(Regex a) => MkSeq(Deriv(c, a), r),
        _ => EmptyRx
    };

    private static bool Matches(Regex pattern, string s)
    {
        static bool Go(Regex r, string str, int i)
        {
            if (r is Empty) return false;
            if (i >= str.Length) return Nullable(r);
            return Go(Deriv(str[i], r), str, i + 1);
        }
        return Go(pattern, s, 0);
    }

    private static Regex BuildPattern()
    {
        Regex ab = new Star(new Alt(new Lit('a'), new Lit('b')));
        return new Seq(
            ab,
            new Seq(
                new Lit('a'),
                new Seq(
                    new Lit('b'),
                    new Seq(new Lit('b'), ab))));
    }

    private static string[] BuildSamples(int n)
    {
        string[] bodies =
        {
            "aababbaaba",
            "bbbaabaaab",
            "abababbbaa",
            "aaaaaaaaab",
            "bababababb"
        };
        return Enumerable.Range(0, n).Select(i =>
        {
            string body = bodies[i % 5];
            return (i % 2 == 0) ? body + "ab" : "ba" + body;
        }).ToArray();
    }

    public static Func<object, object> MakeAction(int size)
    {
        int n = size > 0 ? size : 0;
        Regex pattern = BuildPattern();
        string[] samples = BuildSamples(n);

        return countObj =>
        {
            int count = (int)countObj;
            int k = count < 0 ? 0 : (count < samples.Length ? count : samples.Length);
            return samples.Take(k).Aggregate(0, (acc, s) =>
                (Matches(pattern, s) ? acc * 3 + 1 : acc * 3) % Mod);
        };
    }
}

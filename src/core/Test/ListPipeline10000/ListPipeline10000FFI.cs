// FP-style native implementation; preparation is outside the timed action.
using System;

namespace Test.ListPipeline10000FFI;

public static class FFI
{
    private sealed record Cons(int H, Cons T);

    private static Cons Rev(Cons xs)
    {
        Cons r = null;
        while (xs is not null)
        {
            r = new Cons(xs.H, r);
            xs = xs.T;
        }
        return r;
    }

    public static Func<object, object> MakeAction(int _size)
    {
        return countObj =>
        {
            int count = (int)countObj;
            Cons xs = null;
            for (int k = count; k > 0; k--)
            {
                xs = new Cons(k, xs);
            }
            Cons ev = null;
            for (Cons p = xs; p is not null; p = p.T)
            {
                if (p.H % 2 == 0) ev = new Cons(p.H, ev);
            }
            ev = Rev(ev);
            Cons mp = null;
            for (Cons p = ev; p is not null; p = p.T)
            {
                mp = new Cons((p.H * 3 + 1) % 1000003, mp);
            }
            Cons fwd = Rev(mp);
            int acc = 0;
            for (Cons a = fwd, b = mp; a is not null && b is not null; a = a.T, b = b.T)
            {
                acc = (acc + ((a.H + b.H) % 1000003)) % 1000003;
            }
            return acc;
        };
    }
}

// FP-style native implementation; preparation is outside the timed action.
using System;

namespace Test.LazyChain100FFI;

public static class FFI
{
    private static Func<T> Defer<T>(Func<T> fn)
    {
        bool done = false;
        T val = default;
        return () =>
        {
            if (!done)
            {
                val = fn();
                done = true;
            }
            return val;
        };
    }

    private static Func<TOut> MapLazy<TIn, TOut>(Func<TIn, TOut> f, Func<TIn> l) =>
        Defer(() => f(l()));

    private static Func<TOut> BindLazy<TIn, TOut>(Func<TIn> l, Func<TIn, Func<TOut>> f) =>
        Defer(() => f(l())());

    private static Func<TOut> ApLazy<TIn, TOut>(Func<Func<TIn, TOut>> lf, Func<TIn> lx) =>
        Defer(() => lf()(lx()));

    private static Func<int> BuildChain(int k, Func<int> l)
    {
        if (k == 0) return l;
        int kLocal = k;
        Func<int> mapped = MapLazy<int, int>(x => (x + kLocal) % 1000003, l);
        Func<int> bound = BindLazy<int, int>(mapped, x => Defer(() => (x * 2 + 1) % 1000003));
        Func<int> applied = ApLazy<int, int>(
            MapLazy<int, Func<int, int>>(a => b => (a + b) % 1000003, bound),
            Defer(() => kLocal));
        return BuildChain(k - 1, applied);
    }

    public static Func<object, object> MakeAction(int _size)
    {
        return countObj =>
        {
            int count = (int)countObj;
            int acc = 0;
            for (int r = 10; r > 0; r--)
            {
                int r0 = r;
                acc = unchecked(acc + BuildChain(count, Defer(() => r0))());
            }
            return acc;
        };
    }
}

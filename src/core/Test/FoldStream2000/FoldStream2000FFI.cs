using System;
using System.Collections.Generic;
using System.Linq;

namespace Test.FoldStream2000FFI;

public static class FFI
{
    private readonly record struct WeightedState(int Idx, int Acc);
    private readonly record struct MinMaxState(bool Empty, int Lo, int Hi);

    private sealed class Fold<TState, TIn, TOut>
    {
        private readonly Func<TState, TIn, TState> _step;
        private readonly TState _init;
        private readonly Func<TState, TOut> _extract;

        public Fold(Func<TState, TIn, TState> step, TState init, Func<TState, TOut> extract)
        {
            _step = step;
            _init = init;
            _extract = extract;
        }

        public TOut Run(IEnumerable<TIn> stream)
        {
            TState finalState = stream.Aggregate(_init, _step);
            return _extract(finalState);
        }

        public Fold<(TState, TState2), TIn, TOut3> ZipWith<TState2, TOut2, TOut3>(
            Fold<TState2, TIn, TOut2> other,
            Func<TOut, TOut2, TOut3> combine) =>
            new Fold<(TState, TState2), TIn, TOut3>(
                (st, a) => (_step(st.Item1, a), other._step(st.Item2, a)),
                (_init, other._init),
                st => combine(_extract(st.Item1), other._extract(st.Item2)));
    }

    private static int Mod(int a, int b)
    {
        int r = a % b;
        return r < 0 ? r + b : r;
    }

    private static IEnumerable<int> MapMaybe(IEnumerable<int> source, Func<int, int?> f)
    {
        foreach (int item in source)
        {
            int? res = f(item);
            if (res.HasValue) yield return res.Value;
        }
    }

    private static IEnumerable<int> MkStream(int len, int seed) =>
        MapMaybe(
            Enumerable.Range(0, len)
                .Select(k => Mod(k * 13 + seed + 7, 1009))
                .Where(v => Mod(v, 3) != 0),
            v => Mod(v, 7) == 0 ? null : Mod(v * 5 + 11, 10007));

    public static Func<object, object> MakeAction(int size)
    {
        var sumFold = new Fold<int, int, int>(
            (s, a) => Mod(s + a, 1000003),
            0,
            s => s);

        var countFold = new Fold<int, int, int>(
            (c, _) => c + 1,
            0,
            c => c);

        var weightedFold = new Fold<WeightedState, int, int>(
            (st, a) => new WeightedState(st.Idx + 1, Mod(st.Acc + a * (Mod(st.Idx, 17) + 1), 1000003)),
            new WeightedState(0, 0),
            st => st.Acc);

        var minMaxSpanFold = new Fold<MinMaxState, int, int>(
            (st, a) => st.Empty
                ? new MinMaxState(false, a, a)
                : new MinMaxState(false, a < st.Lo ? a : st.Lo, a > st.Hi ? a : st.Hi),
            new MinMaxState(true, 0, 0),
            st => st.Hi - st.Lo);

        var combinedFold = sumFold
            .ZipWith(countFold, (s, c) => (s, c))
            .ZipWith(weightedFold, (sc, w) => (sc.s, sc.c, w))
            .ZipWith(minMaxSpanFold, (scw, span) => Mod(scw.s + scw.c * 17 + scw.w * 3 + span, 1000003));

        return countObj =>
        {
            int count = (int)countObj;
            int len = count > 0 ? count : 0;
            return Enumerable.Range(0, 40).Aggregate(0, (acc, _) =>
            {
                int res = combinedFold.Run(MkStream(len, acc));
                return Mod(acc + res, 1000003);
            });
        };
    }
}

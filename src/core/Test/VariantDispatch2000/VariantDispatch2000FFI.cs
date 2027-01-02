using System;
using System.Linq;

namespace Test.VariantDispatch2000FFI;

public static class FFI
{
    private readonly record struct State(int Total, int Energy, int Count);

    private readonly struct Handlers<TRes>
    {
        public readonly Func<int, int, TRes> Add;
        public readonly Func<int, int, TRes> Mul;
        public readonly Func<int, int, TRes> Clamp;
        public readonly Func<int, TRes> Shift;
        public readonly Func<int, int, TRes> Pair;
        public readonly Func<int?, TRes> MaybeBoost;

        public Handlers(
            Func<int, int, TRes> add,
            Func<int, int, TRes> mul,
            Func<int, int, TRes> clamp,
            Func<int, TRes> shift,
            Func<int, int, TRes> pair,
            Func<int?, TRes> maybeBoost)
        {
            Add = add;
            Mul = mul;
            Clamp = clamp;
            Shift = shift;
            Pair = pair;
            MaybeBoost = maybeBoost;
        }
    }

    private abstract record OpenEvent
    {
        public abstract TRes Match<TRes>(Handlers<TRes> h);
    }

    private sealed record EvAdd(int Amount, int Weight) : OpenEvent
    {
        public override TRes Match<TRes>(Handlers<TRes> h) => h.Add(Amount, Weight);
    }

    private sealed record EvMul(int Factor, int Offset) : OpenEvent
    {
        public override TRes Match<TRes>(Handlers<TRes> h) => h.Mul(Factor, Offset);
    }

    private sealed record EvClamp(int Lo, int Hi) : OpenEvent
    {
        public override TRes Match<TRes>(Handlers<TRes> h) => h.Clamp(Lo, Hi);
    }

    private sealed record EvShift(int K) : OpenEvent
    {
        public override TRes Match<TRes>(Handlers<TRes> h) => h.Shift(K);
    }

    private sealed record EvPair(int A, int B) : OpenEvent
    {
        public override TRes Match<TRes>(Handlers<TRes> h) => h.Pair(A, B);
    }

    private sealed record EvMaybeBoost(int? Boost) : OpenEvent
    {
        public override TRes Match<TRes>(Handlers<TRes> h) => h.MaybeBoost(Boost);
    }

    private static int Mod(int a, int b)
    {
        int r = a % b;
        return r < 0 ? r + b : r;
    }

    private static State ApplyEvent(State st, OpenEvent ev) =>
        ev.Match(new Handlers<State>(
            add: (amount, weight) => st with
            {
                Total = Mod(st.Total + amount * weight, 1000003),
                Count = st.Count + 1,
            },
            mul: (factor, offset) => st with
            {
                Total = Mod(st.Total * factor + offset, 1000003),
                Energy = Mod(st.Energy + offset, 1009),
            },
            clamp: (lo, hi) =>
            {
                int clamped = st.Total < lo ? lo : (st.Total > hi ? hi : st.Total);
                return st with { Total = clamped, Count = st.Count + 1 };
            },
            shift: k => st with
            {
                Total = Mod(st.Total + k * 7 + st.Energy, 1000003),
                Energy = Mod(st.Energy + k, 1009),
            },
            pair: (a, b) => new State(
                Mod(st.Total + a * 3 + b * 5, 1000003),
                Mod(st.Energy + a + b, 1009),
                st.Count + 1),
            maybeBoost: m => m.HasValue
                ? st with
                {
                    Total = Mod(st.Total + m.Value * 11, 1000003),
                    Energy = Mod(st.Energy + m.Value, 1009),
                }
                : st with { Count = st.Count + 1 }));

    private static readonly Handlers<int> ScoreHandlers = new Handlers<int>(
        add: (amount, weight) => Mod(amount + weight * 3, 997),
        mul: (factor, offset) => Mod(factor * 13 + offset, 997),
        clamp: (lo, hi) => Mod(hi - lo + 7, 997),
        shift: k => Mod(k * 19 + 5, 997),
        pair: (a, b) => Mod(a * 7 + b * 11, 997),
        maybeBoost: m => m.HasValue ? Mod(m.Value * 23 + 1, 997) : 13);

    private static int ScoreEvent(OpenEvent ev) => ev.Match(ScoreHandlers);

    private static OpenEvent MkStepEvent(int i, int seed) => Mod(i, 6) switch
    {
        0 => new EvAdd(Mod(i * 7 + seed, 97) + 1, Mod(i, 5) + 1),
        1 => new EvMul(Mod(i, 7) + 2, Mod(i * 3 + 11, 89)),
        2 => new EvClamp(100, 500000),
        3 => new EvShift(Mod(i * 11 + 3, 43)),
        4 => new EvPair(Mod(i * 5 + 2, 61), Mod(seed + i, 59)),
        _ => Mod(i, 12) == 5 ? new EvMaybeBoost(null) : new EvMaybeBoost(Mod(i * 3 + 7, 37)),
    };

    private static OpenEvent[] MkTable() => new OpenEvent[]
    {
        new EvAdd(17, 3),
        new EvMul(3, 19),
        new EvShift(11),
        new EvPair(23, 29),
        new EvMaybeBoost(13),
        new EvClamp(50, 400000),
        new EvMaybeBoost(null),
        new EvAdd(31, 2),
    };

    public static Func<object, object> MakeAction(int size)
    {
        OpenEvent[] table = MkTable();
        State initState = new State(42, 7, 0);

        return countObj =>
        {
            int count = (int)countObj;
            int n = count > 0 ? count : 0;
            var (st, acc) = Enumerable.Range(0, n).Aggregate((St: initState, Acc: 0), (cur, i) =>
            {
                OpenEvent ev1 = MkStepEvent(i, cur.St.Total);
                OpenEvent ev2 = table[i & 7];
                State st1 = ApplyEvent(cur.St, ev1);
                State st2 = ApplyEvent(st1, ev2);
                int s1 = ScoreEvent(ev1);
                int s2 = ScoreEvent(ev2);
                return (st2, Mod(cur.Acc + s1 + s2 * 3, 1000003));
            });
            return Mod(acc + st.Total + st.Energy * 3 + st.Count * 7, 1000003);
        };
    }
}

using System;
using System.Linq;

namespace Test.RowToListCodec2000FFI;

public static class FFI
{
    private readonly record struct Maybe<T>(bool HasValue, T Value)
    {
        public static Maybe<T> Nothing => new Maybe<T>(false, default);
        public static Maybe<T> Just(T value) => new Maybe<T>(true, value);
    }

    private interface IFieldCodec<T>
    {
        int HashField(T value);
        T StepField(T value, int d);
    }

    private readonly struct IntCodec : IFieldCodec<int>
    {
        public int HashField(int value) => Mod(value * 31 + 17, 1000003);
        public int StepField(int value, int d) => Mod(value + d + 3, 1000003);
    }

    private readonly struct BoolCodec : IFieldCodec<bool>
    {
        public int HashField(bool value) => value ? 1231 : 1237;
        public bool StepField(bool value, int d) => Mod(d, 2) == 1 ? !value : value;
    }

    private readonly struct MaybeIntCodec : IFieldCodec<Maybe<int>>
    {
        private static readonly IntCodec Inner = new IntCodec();

        public int HashField(Maybe<int> value) =>
            !value.HasValue ? 7 : Mod(Inner.HashField(value.Value) * 3 + 11, 1000003);

        public Maybe<int> StepField(Maybe<int> value, int d)
        {
            if (!value.HasValue) return Maybe<int>.Just(Mod(d, 97));
            if (Mod(value.Value + d, 7) == 0) return Maybe<int>.Nothing;
            return Maybe<int>.Just(Mod(value.Value + d + 5, 251));
        }
    }

    private readonly record struct Flags(bool Active, int Priority, Maybe<int> Bonus);
    private readonly record struct Metrics(int Score, int Delta, int Cap);
    private readonly record struct Payload(int Id, Flags Flags, Metrics Metrics, int Tag);

    private readonly struct FlagsCodec : IFieldCodec<Flags>
    {
        private static readonly BoolCodec BoolC = new BoolCodec();
        private static readonly IntCodec IntC = new IntCodec();
        private static readonly MaybeIntCodec MaybeIntC = new MaybeIntCodec();

        public int HashField(Flags f)
        {
            int h = Combine(17, "priority", IntC.HashField(f.Priority));
            h = Combine(h, "bonus", MaybeIntC.HashField(f.Bonus));
            return Combine(h, "active", BoolC.HashField(f.Active));
        }

        public Flags StepField(Flags f, int d) => new Flags(
            BoolC.StepField(f.Active, d),
            IntC.StepField(f.Priority, d),
            MaybeIntC.StepField(f.Bonus, d));
    }

    private readonly struct MetricsCodec : IFieldCodec<Metrics>
    {
        private static readonly IntCodec IntC = new IntCodec();

        public int HashField(Metrics m)
        {
            int h = Combine(17, "score", IntC.HashField(m.Score));
            h = Combine(h, "delta", IntC.HashField(m.Delta));
            return Combine(h, "cap", IntC.HashField(m.Cap));
        }

        public Metrics StepField(Metrics m, int d) => new Metrics(
            IntC.StepField(m.Score, d),
            IntC.StepField(m.Delta, d),
            IntC.StepField(m.Cap, d));
    }

    private readonly struct PayloadCodec : IFieldCodec<Payload>
    {
        private static readonly IntCodec IntC = new IntCodec();
        private static readonly FlagsCodec FlagsC = new FlagsCodec();
        private static readonly MetricsCodec MetricsC = new MetricsCodec();

        public int HashField(Payload p)
        {
            int h = Combine(17, "tag", IntC.HashField(p.Tag));
            h = Combine(h, "metrics", MetricsC.HashField(p.Metrics));
            h = Combine(h, "id", IntC.HashField(p.Id));
            return Combine(h, "flags", FlagsC.HashField(p.Flags));
        }

        public Payload StepField(Payload p, int d) => new Payload(
            IntC.StepField(p.Id, d),
            FlagsC.StepField(p.Flags, d),
            MetricsC.StepField(p.Metrics, d),
            IntC.StepField(p.Tag, d));
    }

    private static int Mod(int a, int b)
    {
        int r = a % b;
        return r < 0 ? r + b : r;
    }

    private static int Combine(int hTail, string key, int fieldHash)
    {
        int hHead = Mod(key.Length * 131 + fieldHash, 1000003);
        return Mod(hTail * 37 + hHead, 1000003);
    }

    public static Func<object, object> MakeAction(int size)
    {
        Payload initPayload = new Payload(
            11,
            new Flags(true, 5, Maybe<int>.Just(19)),
            new Metrics(42, 9, 500),
            3);
        PayloadCodec codec = new PayloadCodec();

        return countObj =>
        {
            int count = (int)countObj;
            int n = count > 0 ? count : 0;
            var (_, acc) = Enumerable.Range(0, n).Aggregate((Cur: initPayload, Acc: 0), (st, i) =>
            {
                int d = Mod(i * 5 + 1, 53);
                Payload next = codec.StepField(st.Cur, d);
                int same = st.Cur == next ? 1 : 0;
                int h = codec.HashField(next);
                return (next, Mod(st.Acc + h + same, 1000003));
            });
            return acc;
        };
    }
}

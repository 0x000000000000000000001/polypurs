using System;

namespace Test.VariantDispatch2000FFICheatcode;

public static class FFI
{
    private const byte TagAdd = 0;
    private const byte TagMul = 1;
    private const byte TagClamp = 2;
    private const byte TagShift = 3;
    private const byte TagPair = 4;
    private const byte TagMaybeBoost = 5;

    private readonly struct Event
    {
        public readonly byte Tag;
        public readonly int A;
        public readonly int B;
        public readonly bool Present;

        public Event(byte tag, int a, int b, bool present)
        {
            Tag = tag;
            A = a;
            B = b;
            Present = present;
        }
    }

    private struct State
    {
        public int Total;
        public int Energy;
        public int Count;
    }

    private static void ApplyEvent(ref State st, in Event ev)
    {
        switch (ev.Tag)
        {
            case TagAdd:
                st.Total = (st.Total + ev.A * ev.B) % 1000003;
                st.Count++;
                break;
            case TagMul:
                st.Total = (st.Total * ev.A + ev.B) % 1000003;
                st.Energy = (st.Energy + ev.B) % 1009;
                break;
            case TagClamp:
                if (st.Total < ev.A) st.Total = ev.A;
                else if (st.Total > ev.B) st.Total = ev.B;
                st.Count++;
                break;
            case TagShift:
                st.Total = (st.Total + ev.A * 7 + st.Energy) % 1000003;
                st.Energy = (st.Energy + ev.A) % 1009;
                break;
            case TagPair:
                st.Total = (st.Total + ev.A * 3 + ev.B * 5) % 1000003;
                st.Energy = (st.Energy + ev.A + ev.B) % 1009;
                st.Count++;
                break;
            default:
                if (ev.Present)
                {
                    st.Total = (st.Total + ev.A * 11) % 1000003;
                    st.Energy = (st.Energy + ev.A) % 1009;
                }
                else
                {
                    st.Count++;
                }
                break;
        }
    }

    private static int ScoreEvent(in Event ev) => ev.Tag switch
    {
        TagAdd => (ev.A + ev.B * 3) % 997,
        TagMul => (ev.A * 13 + ev.B) % 997,
        TagClamp => (ev.B - ev.A + 7) % 997,
        TagShift => (ev.A * 19 + 5) % 997,
        TagPair => (ev.A * 7 + ev.B * 11) % 997,
        _ => ev.Present ? (ev.A * 23 + 1) % 997 : 13,
    };

    private static Event MkStepEvent(int i, int seed) => (i % 6) switch
    {
        0 => new Event(TagAdd, ((i * 7 + seed) % 97) + 1, (i % 5) + 1, false),
        1 => new Event(TagMul, (i % 7) + 2, (i * 3 + 11) % 89, false),
        2 => new Event(TagClamp, 100, 500000, false),
        3 => new Event(TagShift, (i * 11 + 3) % 43, 0, false),
        4 => new Event(TagPair, (i * 5 + 2) % 61, (seed + i) % 59, false),
        _ => (i % 12 == 5)
            ? new Event(TagMaybeBoost, 0, 0, false)
            : new Event(TagMaybeBoost, (i * 3 + 7) % 37, 0, true),
    };

    private static Event[] MkTable() => new Event[]
    {
        new Event(TagAdd, 17, 3, false),
        new Event(TagMul, 3, 19, false),
        new Event(TagShift, 11, 0, false),
        new Event(TagPair, 23, 29, false),
        new Event(TagMaybeBoost, 13, 0, true),
        new Event(TagClamp, 50, 400000, false),
        new Event(TagMaybeBoost, 0, 0, false),
        new Event(TagAdd, 31, 2, false),
    };

    public static Func<object, object> MakeAction(int size)
    {
        Event[] table = MkTable();
        State init = new State { Total = 42, Energy = 7, Count = 0 };

        return countObj =>
        {
            int count = (int)countObj;
            int n = count > 0 ? count : 0;
            State st = init;
            int acc = 0;

            for (int i = 0; i < n; i++)
            {
                Event ev1 = MkStepEvent(i, st.Total);
                Event ev2 = table[i & 7];
                ApplyEvent(ref st, in ev1);
                ApplyEvent(ref st, in ev2);
                int s1 = ScoreEvent(in ev1);
                int s2 = ScoreEvent(in ev2);
                acc = (acc + s1 + s2 * 3) % 1000003;
            }
            return (acc + st.Total + st.Energy * 3 + st.Count * 7) % 1000003;
        };
    }
}

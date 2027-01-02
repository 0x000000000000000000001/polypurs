using System;

namespace Test.RowToListCodec2000FFICheatcode;

public static class FFI
{
    private struct Payload
    {
        public int Id;
        public bool Active;
        public int Priority;
        public bool HasBonus;
        public int Bonus;
        public int Score;
        public int Delta;
        public int Cap;
        public int Tag;
    }

    private static int HashInt(int x) => (x * 31 + 17) % 1000003;

    private static int HashPayload(in Payload p)
    {
        int hf = 17;
        hf = (hf * 37 + (8 * 131 + HashInt(p.Priority)) % 1000003) % 1000003;
        int hBonus = p.HasBonus ? (HashInt(p.Bonus) * 3 + 11) % 1000003 : 7;
        hf = (hf * 37 + (5 * 131 + hBonus) % 1000003) % 1000003;
        hf = (hf * 37 + (6 * 131 + (p.Active ? 1231 : 1237)) % 1000003) % 1000003;

        int hm = 17;
        hm = (hm * 37 + (5 * 131 + HashInt(p.Score)) % 1000003) % 1000003;
        hm = (hm * 37 + (5 * 131 + HashInt(p.Delta)) % 1000003) % 1000003;
        hm = (hm * 37 + (3 * 131 + HashInt(p.Cap)) % 1000003) % 1000003;

        int hp = 17;
        hp = (hp * 37 + (3 * 131 + HashInt(p.Tag)) % 1000003) % 1000003;
        hp = (hp * 37 + (7 * 131 + hm) % 1000003) % 1000003;
        hp = (hp * 37 + (2 * 131 + HashInt(p.Id)) % 1000003) % 1000003;
        hp = (hp * 37 + (5 * 131 + hf) % 1000003) % 1000003;
        return hp;
    }

    private static bool EqPayload(in Payload a, in Payload b) =>
        a.Active == b.Active
        && a.Priority == b.Priority
        && a.HasBonus == b.HasBonus
        && (!a.HasBonus || a.Bonus == b.Bonus)
        && a.Id == b.Id
        && a.Cap == b.Cap
        && a.Delta == b.Delta
        && a.Score == b.Score
        && a.Tag == b.Tag;

    public static Func<object, object> MakeAction(int size)
    {
        Payload init = new Payload
        {
            Id = 11,
            Active = true,
            Priority = 5,
            HasBonus = true,
            Bonus = 19,
            Score = 42,
            Delta = 9,
            Cap = 500,
            Tag = 3,
        };

        return countObj =>
        {
            int count = (int)countObj;
            int n = count > 0 ? count : 0;
            Payload cur = init;
            int acc = 0;

            for (int i = 0; i < n; i++)
            {
                int d = (i * 5 + 1) % 53;
                Payload next;
                next.Id = (cur.Id + d + 3) % 1000003;
                next.Tag = (cur.Tag + d + 3) % 1000003;
                next.Active = (d & 1) == 1 ? !cur.Active : cur.Active;
                next.Priority = (cur.Priority + d + 3) % 1000003;
                if (!cur.HasBonus)
                {
                    next.HasBonus = true;
                    next.Bonus = d % 97;
                }
                else if ((cur.Bonus + d) % 7 == 0)
                {
                    next.HasBonus = false;
                    next.Bonus = 0;
                }
                else
                {
                    next.HasBonus = true;
                    next.Bonus = (cur.Bonus + d + 5) % 251;
                }
                next.Score = (cur.Score + d + 3) % 1000003;
                next.Delta = (cur.Delta + d + 3) % 1000003;
                next.Cap = (cur.Cap + d + 3) % 1000003;

                int same = EqPayload(in cur, in next) ? 1 : 0;
                int h = HashPayload(in next);
                acc = (acc + h + same) % 1000003;
                cur = next;
            }
            return acc;
        };
    }
}

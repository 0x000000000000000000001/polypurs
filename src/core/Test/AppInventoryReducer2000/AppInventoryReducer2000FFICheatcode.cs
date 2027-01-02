using System;

namespace Test.AppInventoryReducer2000FFICheatcode;

public static class FFI
{
    private const byte ActAdd = 0;
    private const byte ActRestock = 1;
    private const byte ActSell = 2;
    private const byte ActReserve = 3;
    private const byte ActRelease = 4;
    private const byte ActReprice = 5;
    private const byte ActMove = 6;
    private const byte ActRename = 7;
    private const byte ActDisc = 8;
    private const byte ActAudit = 9;

    private readonly struct InvAct
    {
        public readonly byte Tag;
        public readonly int A;
        public readonly int B;
        public readonly int C;
        public readonly int D;
        public readonly string S;

        public InvAct(byte tag, int a, int b, int c, int d, string s)
        {
            Tag = tag;
            A = a;
            B = b;
            C = c;
            D = d;
            S = s;
        }
    }

    private struct InvItem
    {
        public bool Used;
        public int Sku;
        public int Qty;
        public int Reserved;
        public int Price;
        public int Bin;
        public int Cat;
        public string Name;
    }

    private static uint HashInt(int k)
    {
        uint x = unchecked((uint)k);
        x = unchecked(((x >> 16) ^ x) * 0x45d9f3bu);
        return (x >> 16) ^ x;
    }

    private static int FindSlot(InvItem[] ht, int mask, int sku)
    {
        int s = (int)(HashInt(sku) & (uint)mask);
        while (ht[s].Used && ht[s].Sku != sku)
        {
            s = (s + 1) & mask;
        }
        return s;
    }

    private static InvItem[] Grow(InvItem[] old)
    {
        int newCap = old.Length * 2;
        int mask = newCap - 1;
        var next = new InvItem[newCap];
        for (int i = 0; i < old.Length; i++)
        {
            if (old[i].Used)
            {
                int slot = FindSlot(next, mask, old[i].Sku);
                next[slot] = old[i];
            }
        }
        return next;
    }

    private static InvAct[] BuildActions(int n)
    {
        var acts = new InvAct[n];
        for (int i = 0; i < n; i++)
        {
            if (i < 64)
            {
                acts[i] = new InvAct(ActAdd, i, 100 + (i * 37) % 900, i % 6, i % 16, "sku_" + i);
            }
            else
            {
                int sku = (i * 23 + 7) % 64;
                switch (i % 10)
                {
                    case 0: acts[i] = new InvAct(ActRestock, sku, 1 + i % 12, 0, 0, null); break;
                    case 1: acts[i] = new InvAct(ActSell, sku, 1 + i % 7, 0, 0, null); break;
                    case 2: acts[i] = new InvAct(ActReserve, sku, 1 + i % 5, 0, 0, null); break;
                    case 3: acts[i] = new InvAct(ActRelease, sku, 1 + i % 4, 0, 0, null); break;
                    case 4: acts[i] = new InvAct(ActReprice, sku, 120 + (i * 19) % 800, 0, 0, null); break;
                    case 5: acts[i] = new InvAct(ActMove, sku, (i * 5) % 16, 0, 0, null); break;
                    case 6: acts[i] = new InvAct(ActRename, sku, 0, 0, 0, "rn_" + (i % 31)); break;
                    case 7: acts[i] = new InvAct(ActSell, sku, 2, 0, 0, null); break;
                    case 8:
                        acts[i] = i % 40 == 8
                            ? new InvAct(ActDisc, i % 6, 5, 0, 0, null)
                            : new InvAct(ActRestock, sku, 3, 0, 0, null);
                        break;
                    default: acts[i] = new InvAct(ActAudit, i % 97, 0, 0, 0, null); break;
                }
            }
        }
        return acts;
    }

    public static Func<object, object> MakeAction(int size)
    {
        int n = size > 0 ? size : 0;
        InvAct[] acts = BuildActions(n);

        return countObj =>
        {
            int count = (int)countObj;
            int k = count < 0 ? 0 : (count < acts.Length ? count : acts.Length);
            var ht = new InvItem[256];
            int mask = 255;
            int itemCount = 0;
            int rev = 0;
            int aud = 0;

            for (int i = 0; i < k; i++)
            {
                ref readonly InvAct act = ref acts[i];
                switch (act.Tag)
                {
                    case ActAdd:
                    {
                        if ((itemCount + 1) * 2 >= ht.Length)
                        {
                            ht = Grow(ht);
                            mask = ht.Length - 1;
                        }
                        int slot = FindSlot(ht, mask, act.A);
                        if (!ht[slot].Used) itemCount++;
                        ht[slot] = new InvItem
                        {
                            Used = true,
                            Sku = act.A,
                            Qty = 10,
                            Reserved = 0,
                            Price = act.B,
                            Bin = act.D,
                            Cat = act.C,
                            Name = act.S,
                        };
                        break;
                    }
                    case ActRestock:
                    {
                        int slot = FindSlot(ht, mask, act.A);
                        if (ht[slot].Used) ht[slot].Qty += act.B;
                        break;
                    }
                    case ActSell:
                    {
                        int slot = FindSlot(ht, mask, act.A);
                        if (ht[slot].Used)
                        {
                            int avail = ht[slot].Qty - ht[slot].Reserved;
                            int sold = avail < act.B ? avail : act.B;
                            if (sold > 0)
                            {
                                ht[slot].Qty -= sold;
                                rev = (rev + sold * ht[slot].Price) % 1000003;
                            }
                        }
                        break;
                    }
                    case ActReserve:
                    {
                        int slot = FindSlot(ht, mask, act.A);
                        if (ht[slot].Used)
                        {
                            int av = ht[slot].Qty - ht[slot].Reserved;
                            ht[slot].Reserved += av < act.B ? av : act.B;
                        }
                        break;
                    }
                    case ActRelease:
                    {
                        int slot = FindSlot(ht, mask, act.A);
                        if (ht[slot].Used)
                        {
                            int rel = ht[slot].Reserved < act.B ? ht[slot].Reserved : act.B;
                            ht[slot].Reserved -= rel;
                        }
                        break;
                    }
                    case ActReprice:
                    {
                        int slot = FindSlot(ht, mask, act.A);
                        if (ht[slot].Used) ht[slot].Price = act.B;
                        break;
                    }
                    case ActMove:
                    {
                        int slot = FindSlot(ht, mask, act.A);
                        if (ht[slot].Used) ht[slot].Bin = act.B;
                        break;
                    }
                    case ActRename:
                    {
                        int slot = FindSlot(ht, mask, act.A);
                        if (ht[slot].Used) ht[slot].Name = act.S;
                        break;
                    }
                    case ActDisc:
                    {
                        for (int s = 0; s < ht.Length; s++)
                        {
                            if (ht[s].Used && ht[s].Cat == act.A)
                            {
                                int np = (ht[s].Price * (100 - act.B)) / 100;
                                ht[s].Price = np > 10 ? np : 10;
                            }
                        }
                        break;
                    }
                    default:
                        aud = (aud + act.A + itemCount) % 1000003;
                        break;
                }
            }

            var list = new InvItem[itemCount];
            int idx = 0;
            for (int s = 0; s < ht.Length; s++)
            {
                if (ht[s].Used) list[idx++] = ht[s];
            }
            Array.Sort(list, static (a, b) => a.Sku.CompareTo(b.Sku));

            int sh = 0;
            for (int i = 0; i < list.Length; i++)
            {
                ref readonly InvItem it = ref list[i];
                sh = (sh * 7 + it.Qty * 3 + it.Reserved + it.Price + it.Bin) % 1000003;
            }
            return (rev + aud * 13 + sh) % 1000003;
        };
    }
}

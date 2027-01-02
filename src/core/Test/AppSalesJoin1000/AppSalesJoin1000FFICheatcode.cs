using System;

namespace Test.AppSalesJoin1000FFICheatcode;

public static class FFI
{
    private readonly struct SProd
    {
        public readonly int Id;
        public readonly int Cat;
        public readonly int Price;
        public readonly int Cost;

        public SProd(int id, int cat, int price, int cost)
        {
            Id = id;
            Cat = cat;
            Price = price;
            Cost = cost;
        }
    }

    private readonly struct SSale
    {
        public readonly int ProdId;
        public readonly int Region;
        public readonly int Qty;

        public SSale(int prodId, int region, int qty)
        {
            ProdId = prodId;
            Region = region;
            Qty = qty;
        }
    }

    private struct SGrp
    {
        public bool Used;
        public int Region;
        public int Cat;
        public int Rev;
        public int Prof;
        public int Units;
    }

    private static uint HashInt(int k)
    {
        uint x = unchecked((uint)k);
        x = unchecked(((x >> 16) ^ x) * 0x45d9f3bu);
        return (x >> 16) ^ x;
    }

    private static SProd[] BuildProducts(int n)
    {
        var prods = new SProd[n];
        for (int i = 0; i < n; i++)
        {
            int c = 20 + (i * 19 + 5) % 180;
            prods[i] = new SProd(i, i % 10, c + 10 + (i * 13) % 90, c);
        }
        return prods;
    }

    private static SSale[] BuildSales(int n)
    {
        var sales = new SSale[n];
        for (int i = 0; i < n; i++)
        {
            sales[i] = new SSale((i * 37 + 11) % 120, (i * 7 + 3) % 8, 1 + (i * 5) % 12);
        }
        return sales;
    }

    public static Func<object, object> MakeAction(int size)
    {
        int n = size > 0 ? size : 0;
        SProd[] prods = BuildProducts(100);
        SSale[] sales = BuildSales(n);

        return countObj =>
        {
            int count = (int)countObj;
            int k = count < 0 ? 0 : (count < sales.Length ? count : sales.Length);

            var pHt = new int[256];
            Array.Fill(pHt, -1);
            for (int i = 0; i < prods.Length; i++)
            {
                int s = (int)(HashInt(prods[i].Id) & 255u);
                while (pHt[s] != -1) s = (s + 1) & 255;
                pHt[s] = i;
            }

            var gHt = new SGrp[256];
            int grpCount = 0;

            for (int i = 0; i < k; i++)
            {
                SSale sa = sales[i];
                int ps = (int)(HashInt(sa.ProdId) & 255u);
                int pi = -1;
                while (pHt[ps] != -1)
                {
                    int idx = pHt[ps];
                    if (prods[idx].Id == sa.ProdId)
                    {
                        pi = idx;
                        break;
                    }
                    ps = (ps + 1) & 255;
                }
                if (pi < 0) continue;

                SProd p = prods[pi];
                int gs = (int)(HashInt(sa.Region * 1000 + p.Cat) & 255u);
                while (gHt[gs].Used && (gHt[gs].Region != sa.Region || gHt[gs].Cat != p.Cat))
                {
                    gs = (gs + 1) & 255;
                }
                if (!gHt[gs].Used)
                {
                    grpCount++;
                    gHt[gs] = new SGrp
                    {
                        Used = true,
                        Region = sa.Region,
                        Cat = p.Cat,
                        Rev = 0,
                        Prof = 0,
                        Units = 0,
                    };
                }
                gHt[gs].Rev += sa.Qty * p.Price;
                gHt[gs].Prof += sa.Qty * (p.Price - p.Cost);
                gHt[gs].Units += sa.Qty;
            }

            var list = new SGrp[grpCount];
            int li = 0;
            for (int i = 0; i < gHt.Length; i++)
            {
                if (gHt[i].Used) list[li++] = gHt[i];
            }

            Array.Sort(list, static (a, b) =>
            {
                int c = b.Prof.CompareTo(a.Prof);
                if (c != 0) return c;
                c = a.Region.CompareTo(b.Region);
                if (c != 0) return c;
                return a.Cat.CompareTo(b.Cat);
            });

            int acc = 0;
            for (int i = 0; i < list.Length; i++)
            {
                ref readonly SGrp g = ref list[i];
                acc = (acc * 31 + g.Rev + g.Prof * 3 + g.Units) % 1000003;
            }
            return acc;
        };
    }
}

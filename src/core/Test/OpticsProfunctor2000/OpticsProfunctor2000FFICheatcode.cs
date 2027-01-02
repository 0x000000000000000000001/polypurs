using System;

namespace Test.OpticsProfunctor2000FFICheatcode;

public static class FFI
{
    private const byte DiscNone = 0;
    private const byte DiscFlat = 2;
    private const byte DiscPercent = 3;

    private struct LineItem
    {
        public int Sku;
        public int Qty;
        public int Base;
        public int Tax;
        public byte DiscTag;
        public int DiscVal;
    }

    private struct OrderInit
    {
        public int Id;
        public int Region;
        public int Priority;
        public bool HasPrimary;
        public LineItem PrimaryItem;
        public LineItem[] Items;
    }

    private static LineItem MkItem(int i)
    {
        int m = i % 3;
        byte tag = m == 0 ? DiscFlat : (m == 1 ? DiscPercent : DiscNone);
        int val = m == 0 ? 10 + i : (m == 1 ? 5 + i : 0);
        return new LineItem
        {
            Sku = 100 + i,
            Qty = (i % 5) + 1,
            Base = 50 + i * 17,
            Tax = (i * 7 + 3) % 41,
            DiscTag = tag,
            DiscVal = val,
        };
    }

    private static OrderInit MkInitialOrder()
    {
        var items = new LineItem[6];
        for (int j = 0; j < 6; j++) items[j] = MkItem(j + 1);
        return new OrderInit
        {
            Id = 42,
            Region = 7,
            Priority = 3,
            HasPrimary = true,
            PrimaryItem = MkItem(0),
            Items = items,
        };
    }

    public static Func<object, object> MakeAction(int size)
    {
        OrderInit init = MkInitialOrder();

        return countObj =>
        {
            int count = (int)countObj;
            int n = count > 0 ? count : 0;

            int region = init.Region;
            int priority = init.Priority;
            bool hasPrimary = init.HasPrimary;
            LineItem primary = init.PrimaryItem;
            var items = new LineItem[6];
            Array.Copy(init.Items, items, 6);
            var tmpTax = new int[6];

            int acc = 0;
            for (int i = 0; i < n; i++)
            {
                priority = (priority + i * 3 + 1) % 1009;
                region = (priority + i) % 97;

                if (hasPrimary)
                {
                    primary.Base = (primary.Base + region + 7) % 1000003;
                    if (primary.DiscTag == DiscFlat)
                    {
                        primary.DiscVal = (primary.DiscVal + 5) % 251;
                    }
                }

                int flatVal = hasPrimary && primary.DiscTag == DiscFlat ? primary.DiscVal : 0;

                for (int j = 0; j < 6; j++)
                {
                    items[j].Base = (items[j].Base + flatVal + 1) % 1000003;
                }

                bool ok = true;
                bool checkFail = (i & 15) == 15;
                for (int j = 0; j < 6; j++)
                {
                    int t = items[j].Tax;
                    if (checkFail && (t % 5 == 0))
                    {
                        ok = false;
                        break;
                    }
                    tmpTax[j] = (t + 1) % 503;
                }
                if (ok)
                {
                    for (int j = 0; j < 6; j++)
                    {
                        items[j].Tax = tmpTax[j];
                    }
                }

                int baseSum = 0;
                int qtySum = 0;
                for (int j = 0; j < 6; j++)
                {
                    baseSum += items[j].Base;
                    qtySum += items[j].Qty;
                }
                int pBase = hasPrimary ? primary.Base : 0;
                acc = (acc + baseSum + qtySum * 3 + pBase + priority + flatVal) % 1000003;
            }
            return acc;
        };
    }
}

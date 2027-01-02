using System;
using System.Linq;

namespace Test.OpticsProfunctor2000FFI;

public static class FFI
{
    private readonly record struct Maybe<T>(bool HasValue, T Value)
    {
        public static Maybe<T> Nothing => new Maybe<T>(false, default);
        public static Maybe<T> Just(T value) => new Maybe<T>(true, value);
    }

    private readonly record struct Either<TL, TR>(bool IsRight, TL LeftVal, TR RightVal)
    {
        public static Either<TL, TR> Left(TL value) => new Either<TL, TR>(false, value, default);
        public static Either<TL, TR> Right(TR value) => new Either<TL, TR>(true, default, value);
    }

    private abstract record Discount;
    private sealed record NoDiscount : Discount;
    private sealed record Flat(int Value) : Discount;
    private sealed record Percent(int Value) : Discount;

    private readonly record struct Price(int Base, int Tax, Maybe<Discount> Discount);
    private readonly record struct LineItem(int Sku, int Qty, Price Price);
    private readonly record struct Meta(int Region, int Priority);
    private sealed record Order(int Id, Meta Meta, Either<int, LineItem> Primary, LineItem[] Items);

    private readonly struct Lens<TS, TA>
    {
        private readonly Func<TS, TA> _get;
        private readonly Func<TS, TA, TS> _set;

        public Lens(Func<TS, TA> get, Func<TS, TA, TS> set)
        {
            _get = get;
            _set = set;
        }

        public TA View(TS s) => _get(s);
        public TS Set(TS s, TA a) => _set(s, a);
        public TS Over(TS s, Func<TA, TA> f) => _set(s, f(_get(s)));

        public Lens<TS, TB> Compose<TB>(Lens<TA, TB> other)
        {
            Func<TS, TA> get = _get;
            Func<TS, TA, TS> set = _set;
            return new Lens<TS, TB>(
                s => other.View(get(s)),
                (s, b) => set(s, other.Set(get(s), b)));
        }
    }

    private readonly struct Affine<TS, TA>
    {
        private readonly Func<TS, Maybe<TA>> _preview;
        private readonly Func<TS, Func<TA, TA>, TS> _over;

        public Affine(Func<TS, Maybe<TA>> preview, Func<TS, Func<TA, TA>, TS> over)
        {
            _preview = preview;
            _over = over;
        }

        public Maybe<TA> Preview(TS s) => _preview(s);
        public TS Over(TS s, Func<TA, TA> f) => _over(s, f);
    }

    private static int Mod(int a, int b)
    {
        int r = a % b;
        return r < 0 ? r + b : r;
    }

    private static readonly Lens<Order, Meta> _meta = new Lens<Order, Meta>(
        o => o.Meta,
        (o, m) => o with { Meta = m });

    private static readonly Lens<Meta, int> _priority = new Lens<Meta, int>(
        m => m.Priority,
        (m, p) => m with { Priority = p });

    private static readonly Lens<Meta, int> _region = new Lens<Meta, int>(
        m => m.Region,
        (m, r) => m with { Region = r });

    private static readonly Lens<Order, int> OrderPriority = _meta.Compose(_priority);
    private static readonly Lens<Order, int> OrderRegion = _meta.Compose(_region);

    private static readonly Affine<Order, int> PrimaryBase = new Affine<Order, int>(
        o => o.Primary.IsRight ? Maybe<int>.Just(o.Primary.RightVal.Price.Base) : Maybe<int>.Nothing,
        (o, f) =>
        {
            if (!o.Primary.IsRight) return o;
            LineItem it = o.Primary.RightVal;
            LineItem updated = it with { Price = it.Price with { Base = f(it.Price.Base) } };
            return o with { Primary = Either<int, LineItem>.Right(updated) };
        });

    private static readonly Affine<Order, int> PrimaryFlatDiscount = new Affine<Order, int>(
        o =>
        {
            if (o.Primary.IsRight &&
                o.Primary.RightVal.Price.Discount.HasValue &&
                o.Primary.RightVal.Price.Discount.Value is Flat fl)
            {
                return Maybe<int>.Just(fl.Value);
            }
            return Maybe<int>.Nothing;
        },
        (o, f) =>
        {
            if (o.Primary.IsRight &&
                o.Primary.RightVal.Price.Discount.HasValue &&
                o.Primary.RightVal.Price.Discount.Value is Flat fl)
            {
                LineItem it = o.Primary.RightVal;
                LineItem updated = it with
                {
                    Price = it.Price with { Discount = Maybe<Discount>.Just(new Flat(f(fl.Value))) },
                };
                return o with { Primary = Either<int, LineItem>.Right(updated) };
            }
            return o;
        });

    private static Order OverAllItemBases(Order o, Func<int, int> f) =>
        o with
        {
            Items = o.Items.Select(it => it with { Price = it.Price with { Base = f(it.Price.Base) } }).ToArray(),
        };

    private static Maybe<Order> TraverseAllItemTaxes(Order o, Func<int, Maybe<int>> f)
    {
        var next = new LineItem[o.Items.Length];
        for (int j = 0; j < o.Items.Length; j++)
        {
            LineItem it = o.Items[j];
            Maybe<int> res = f(it.Price.Tax);
            if (!res.HasValue) return Maybe<Order>.Nothing;
            next[j] = it with { Price = it.Price with { Tax = res.Value } };
        }
        return Maybe<Order>.Just(o with { Items = next });
    }

    private static int FoldSumItemBases(Order o) =>
        o.Items.Aggregate(0, (acc, it) => unchecked(acc + it.Price.Base));

    private static int FoldSumItemQtys(Order o) =>
        o.Items.Aggregate(0, (acc, it) => unchecked(acc + it.Qty));

    private static LineItem MkItem(int i)
    {
        Maybe<Discount> disc = Mod(i, 3) switch
        {
            0 => Maybe<Discount>.Just(new Flat(10 + i)),
            1 => Maybe<Discount>.Just(new Percent(5 + i)),
            _ => Maybe<Discount>.Nothing,
        };
        return new LineItem(
            100 + i,
            Mod(i, 5) + 1,
            new Price(50 + i * 17, Mod(i * 7 + 3, 41), disc));
    }

    private static Order MkInitialOrder(int count) =>
        new Order(
            42,
            new Meta(7, 3),
            Either<int, LineItem>.Right(MkItem(0)),
            Enumerable.Range(0, count).Select(i => MkItem(i + 1)).ToArray());

    public static Func<object, object> MakeAction(int size)
    {
        Order initOrder = MkInitialOrder(6);

        return countObj =>
        {
            int count = (int)countObj;
            int n = count > 0 ? count : 0;
            var (_, finalAcc) = Enumerable.Range(0, n).Aggregate((Ord: initOrder, Acc: 0), (st, i) =>
            {
                Order o1 = OrderPriority.Over(st.Ord, p => Mod(p + i * 3 + 1, 1009));
                int prio1 = OrderPriority.View(o1);
                Order o2 = OrderRegion.Set(o1, Mod(prio1 + i, 97));
                int reg2 = OrderRegion.View(o2);
                Order o3 = PrimaryBase.Over(o2, b => Mod(b + reg2 + 7, 1000003));
                Order o4 = PrimaryFlatDiscount.Over(o3, d => Mod(d + 5, 251));
                Maybe<int> flatOpt = PrimaryFlatDiscount.Preview(o4);
                int flatVal = flatOpt.HasValue ? flatOpt.Value : 0;
                Order o5 = OverAllItemBases(o4, b => Mod(b + flatVal + 1, 1000003));
                Maybe<Order> o6Opt = TraverseAllItemTaxes(o5, t =>
                    Mod(i, 16) == 15 && Mod(t, 5) == 0
                        ? Maybe<int>.Nothing
                        : Maybe<int>.Just(Mod(t + 1, 503)));
                Order o6 = o6Opt.HasValue ? o6Opt.Value : o5;
                int baseSum = FoldSumItemBases(o6);
                int qtySum = FoldSumItemQtys(o6);
                Maybe<int> pBaseOpt = PrimaryBase.Preview(o6);
                int pBase = pBaseOpt.HasValue ? pBaseOpt.Value : 0;
                int prio = OrderPriority.View(o6);
                int nextAcc = Mod(st.Acc + baseSum + qtySum * 3 + pBase + prio + flatVal, 1000003);
                return (o6, nextAcc);
            });
            return finalAcc;
        };
    }
}

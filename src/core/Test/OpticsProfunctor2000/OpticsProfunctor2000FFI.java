package ffi.Test.OpticsProfunctor2000;

import java.util.ArrayList;
import java.util.List;
import java.util.Optional;
import java.util.function.BiFunction;
import java.util.function.Function;
import java.util.function.IntFunction;
import java.util.function.IntUnaryOperator;
import java.util.function.UnaryOperator;
import java.util.stream.IntStream;

// FP-style native Java implementation (composed lenses, affines, traversals); fixtures are prepared once in makeAction.
public final class OpticsProfunctor2000FFIFfi {
    private OpticsProfunctor2000FFIFfi() {}

    private sealed interface Discount permits NoDiscount, Flat, Percent {}

    private record NoDiscount() implements Discount {}
    private record Flat(int amount) implements Discount {}
    private record Percent(int pct) implements Discount {}

    private record Price(int base, int tax, Optional<Discount> discount) {}
    private record LineItem(int sku, int qty, Price price) {}
    private record Meta(int region, int priority) {}

    private sealed interface Either<L, R> permits Left, Right {}
    private record Left<L, R>(L value) implements Either<L, R> {}
    private record Right<L, R>(R value) implements Either<L, R> {}

    private record Order(int id, Meta meta, Either<Integer, LineItem> primary, List<LineItem> items) {}

    private record Lens<S, A>(Function<S, A> get, BiFunction<S, A, S> set) {
        A view(S s) {
            return get.apply(s);
        }

        S setVal(S s, A a) {
            return set.apply(s, a);
        }

        S over(S s, UnaryOperator<A> f) {
            return set.apply(s, f.apply(get.apply(s)));
        }

        <B> Lens<S, B> compose(Lens<A, B> inner) {
            return new Lens<>(
                s -> inner.get.apply(this.get.apply(s)),
                (s, b) -> this.set.apply(s, inner.set.apply(this.get.apply(s), b))
            );
        }
    }

    private record Affine<S, A>(Function<S, Optional<A>> preview, BiFunction<S, UnaryOperator<A>, S> overFn) {
        Optional<A> previewVal(S s) {
            return preview.apply(s);
        }

        S over(S s, UnaryOperator<A> f) {
            return overFn.apply(s, f);
        }
    }

    private static final Lens<Order, Meta> META_LENS = new Lens<>(
        Order::meta,
        (o, m) -> new Order(o.id(), m, o.primary(), o.items())
    );

    private static final Lens<Meta, Integer> PRIORITY_LENS = new Lens<>(
        Meta::priority,
        (m, p) -> new Meta(m.region(), p)
    );

    private static final Lens<Meta, Integer> REGION_LENS = new Lens<>(
        Meta::region,
        (m, r) -> new Meta(r, m.priority())
    );

    private static final Lens<Order, Integer> ORDER_PRIORITY = META_LENS.compose(PRIORITY_LENS);
    private static final Lens<Order, Integer> ORDER_REGION = META_LENS.compose(REGION_LENS);

    private static final Affine<Order, Integer> PRIMARY_BASE = new Affine<>(
        o -> (o.primary() instanceof Right<Integer, LineItem> r)
            ? Optional.of(r.value().price().base())
            : Optional.empty(),
        (o, f) -> {
            if (o.primary() instanceof Right<Integer, LineItem> r) {
                LineItem it = r.value();
                Price p = it.price();
                LineItem nextIt = new LineItem(
                    it.sku(),
                    it.qty(),
                    new Price(f.apply(p.base()).intValue(), p.tax(), p.discount())
                );
                return new Order(o.id(), o.meta(), new Right<>(nextIt), o.items());
            }
            return o;
        }
    );

    private static final Affine<Order, Integer> PRIMARY_FLAT = new Affine<>(
        o -> {
            if (o.primary() instanceof Right<Integer, LineItem> r
                && r.value().price().discount().isPresent()
                && r.value().price().discount().get() instanceof Flat fl) {
                return Optional.of(fl.amount());
            }
            return Optional.empty();
        },
        (o, f) -> {
            if (o.primary() instanceof Right<Integer, LineItem> r
                && r.value().price().discount().isPresent()
                && r.value().price().discount().get() instanceof Flat fl) {
                LineItem it = r.value();
                Price p = it.price();
                LineItem nextIt = new LineItem(
                    it.sku(),
                    it.qty(),
                    new Price(p.base(), p.tax(), Optional.of(new Flat(f.apply(fl.amount()).intValue())))
                );
                return new Order(o.id(), o.meta(), new Right<>(nextIt), o.items());
            }
            return o;
        }
    );

    private static int psMod(int a, int b) {
        return Math.floorMod(a, b);
    }

    private static LineItem mkItem(int i) {
        Optional<Discount> discount = switch (psMod(i, 3)) {
            case 0 -> Optional.of(new Flat(10 + i));
            case 1 -> Optional.of(new Percent(5 + i));
            default -> Optional.empty();
        };
        return new LineItem(
            100 + i,
            psMod(i, 5) + 1,
            new Price(50 + i * 17, psMod(i * 7 + 3, 41), discount)
        );
    }

    private static Order mkInitialOrder(int count) {
        List<LineItem> items = IntStream.range(0, count)
            .mapToObj(i -> mkItem(i + 1))
            .toList();
        return new Order(42, new Meta(7, 3), new Right<>(mkItem(0)), items);
    }

    private static Order overAllItemBases(Order o, IntUnaryOperator f) {
        List<LineItem> nextItems = o.items().stream()
            .map(it -> new LineItem(
                it.sku(),
                it.qty(),
                new Price(f.applyAsInt(it.price().base()), it.price().tax(), it.price().discount())
            ))
            .toList();
        return new Order(o.id(), o.meta(), o.primary(), nextItems);
    }

    private static Optional<Order> traverseAllItemTaxes(Order o, IntFunction<Optional<Integer>> f) {
        List<LineItem> src = o.items();
        List<LineItem> nextItems = new ArrayList<>(src.size());
        for (LineItem it : src) {
            Optional<Integer> nextTax = f.apply(it.price().tax());
            if (nextTax.isEmpty()) {
                return Optional.empty();
            }
            nextItems.add(new LineItem(
                it.sku(),
                it.qty(),
                new Price(it.price().base(), nextTax.get().intValue(), it.price().discount())
            ));
        }
        return Optional.of(new Order(o.id(), o.meta(), o.primary(), List.copyOf(nextItems)));
    }

    private static int foldSumItemBases(Order o) {
        int acc = 0;
        for (LineItem it : o.items()) {
            acc += it.price().base();
        }
        return acc;
    }

    private static int foldSumItemQtys(Order o) {
        int acc = 0;
        for (LineItem it : o.items()) {
            acc += it.qty();
        }
        return acc;
    }

    public static Function<Object, Object> makeAction(int size) {
        final Order init = mkInitialOrder(6);
        return arg -> {
            int n = ((Integer) arg).intValue();
            Order ord = init;
            int acc = 0;
            for (int i = 0; i < n; i++) {
                final int idx = i;
                Order o1 = ORDER_PRIORITY.over(ord, p -> psMod(p.intValue() + idx * 3 + 1, 1009));
                int prio1 = ORDER_PRIORITY.view(o1).intValue();
                Order o2 = ORDER_REGION.setVal(o1, psMod(prio1 + idx, 97));
                int reg2 = ORDER_REGION.view(o2).intValue();
                Order o3 = PRIMARY_BASE.over(o2, b -> psMod(b.intValue() + reg2 + 7, 1_000_003));
                Order o4 = PRIMARY_FLAT.over(o3, d -> psMod(d.intValue() + 5, 251));
                int flatVal = PRIMARY_FLAT.previewVal(o4).orElse(0).intValue();
                Order o5 = overAllItemBases(o4, b -> psMod(b + flatVal + 1, 1_000_003));
                Order o6 = traverseAllItemTaxes(o5, t -> {
                    if (psMod(idx, 16) == 15 && psMod(t, 5) == 0) {
                        return Optional.empty();
                    }
                    return Optional.of(psMod(t + 1, 503));
                }).orElse(o5);
                int baseSum = foldSumItemBases(o6);
                int qtySum = foldSumItemQtys(o6);
                int pBase = PRIMARY_BASE.previewVal(o6).orElse(0).intValue();
                int prio = ORDER_PRIORITY.view(o6).intValue();
                acc = psMod(acc + baseSum + qtySum * 3 + pBase + prio + flatVal, 1_000_003);
                ord = o6;
            }
            return acc;
        };
    }
}

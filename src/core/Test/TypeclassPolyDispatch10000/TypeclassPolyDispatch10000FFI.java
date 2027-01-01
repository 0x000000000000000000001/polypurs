package ffi.Test.TypeclassPolyDispatch10000;

import java.util.List;
import java.util.function.Function;
import java.util.function.ToIntFunction;
import java.util.stream.IntStream;

// FP-style native Java implementation (polymorphic typeclass dictionary dispatch); fixtures prepared once.
public final class TypeclassPolyDispatch10000FFIFfi {
    private TypeclassPolyDispatch10000FFIFfi() {}

    private record WrapInt(int v) {}
    private record PairSum(int x, int y) {}

    private interface OrdSemiring<A> {
        boolean ge(A a, A b);
        A add(A a, A b);
        A mul(A a, A b);
        A zero();
        A one();
    }

    private static <A> int polyStep(OrdSemiring<A> dict, ToIntFunction<A> toInt, A threshold, List<A> xs) {
        A acc = dict.zero();
        for (A x : xs) {
            if (dict.ge(x, threshold)) {
                acc = dict.add(acc, x);
            } else {
                acc = dict.add(dict.mul(acc, dict.one()), x);
            }
        }
        return toInt.applyAsInt(acc) % 1000003;
    }

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final List<Integer> ints = IntStream.range(0, n)
            .mapToObj(i -> (i * 13 + 5) % 97)
            .toList();
        final List<Double> nums = IntStream.range(0, n)
            .mapToObj(i -> ((i % 2 == 0) ? 1.5 : 0.5) + ((i % 5 == 0) ? 2.0 : 0.25))
            .toList();
        final List<WrapInt> wraps = ints.stream().map(WrapInt::new).toList();
        final List<PairSum> pairs = IntStream.range(0, n)
            .mapToObj(i -> new PairSum(i % 53, (i * 7) % 41))
            .toList();

        final OrdSemiring<Integer> intDict = new OrdSemiring<>() {
            @Override public boolean ge(Integer a, Integer b) { return a >= b; }
            @Override public Integer add(Integer a, Integer b) { return a + b; }
            @Override public Integer mul(Integer a, Integer b) { return a * b; }
            @Override public Integer zero() { return 0; }
            @Override public Integer one() { return 1; }
        };
        final OrdSemiring<Double> numDict = new OrdSemiring<>() {
            @Override public boolean ge(Double a, Double b) { return a >= b; }
            @Override public Double add(Double a, Double b) { return a + b; }
            @Override public Double mul(Double a, Double b) { return a * b; }
            @Override public Double zero() { return 0.0; }
            @Override public Double one() { return 1.0; }
        };
        final OrdSemiring<WrapInt> wrapDict = new OrdSemiring<>() {
            @Override public boolean ge(WrapInt a, WrapInt b) { return a.v() >= b.v(); }
            @Override public WrapInt add(WrapInt a, WrapInt b) { return new WrapInt(a.v() + b.v()); }
            @Override public WrapInt mul(WrapInt a, WrapInt b) { return new WrapInt(a.v() * b.v()); }
            @Override public WrapInt zero() { return new WrapInt(0); }
            @Override public WrapInt one() { return new WrapInt(1); }
        };
        final OrdSemiring<PairSum> pairDict = new OrdSemiring<>() {
            @Override public boolean ge(PairSum a, PairSum b) {
                return a.x() != b.x() ? a.x() > b.x() : a.y() >= b.y();
            }
            @Override public PairSum add(PairSum a, PairSum b) {
                return new PairSum((a.x() + b.x()) % 1000003, (a.y() + b.y()) % 1000003);
            }
            @Override public PairSum mul(PairSum a, PairSum b) {
                return new PairSum((a.x() * b.x()) % 1000003, (a.y() * b.y()) % 1000003);
            }
            @Override public PairSum zero() { return new PairSum(0, 0); }
            @Override public PairSum one() { return new PairSum(1, 1); }
        };

        return arg -> {
            int count = ((Integer) arg).intValue();
            int s1 = polyStep(intDict, x -> x, 40, ints.subList(0, count));
            int s2 = polyStep(numDict, x -> (int) Math.floor(x), 1.0, nums.subList(0, count));
            int s3 = polyStep(wrapDict, WrapInt::v, new WrapInt(40), wraps.subList(0, count));
            int s4 = polyStep(pairDict, p -> p.x() + p.y(), new PairSum(20, 10), pairs.subList(0, count));
            return (s1 + s2 + s3 + s4) % 1000003;
        };
    }
}

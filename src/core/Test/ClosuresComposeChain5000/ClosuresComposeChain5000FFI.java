package ffi.Test.ClosuresComposeChain5000;

import java.util.List;
import java.util.function.Function;
import java.util.function.IntUnaryOperator;
import java.util.stream.IntStream;

// FP-style native Java implementation (composed closure pipeline); fixtures prepared once.
public final class ClosuresComposeChain5000FFIFfi {
    private ClosuresComposeChain5000FFIFfi() {}

    private record Stage(int a, int b, int c) {}

    private static IntUnaryOperator makeStage(Stage cfg) {
        return x -> ((x * cfg.a() + cfg.b()) ^ cfg.c()) & 1048575;
    }

    public static Function<Object, Object> makeAction(int size) {
        final List<Stage> stages = IntStream.range(0, Math.max(0, size))
            .mapToObj(i -> new Stage((i * 7 + 3) % 19 + 1, (i * 13 + 5) % 97, (i * 29 + 11) % 251))
            .toList();
        return arg -> {
            int count = ((Integer) arg).intValue();
            List<Stage> slice = count == stages.size() ? stages : stages.subList(0, count);
            IntUnaryOperator pipeline = IntUnaryOperator.identity();
            for (Stage cfg : slice) {
                pipeline = pipeline.andThen(makeStage(cfg));
            }
            int acc = 7;
            for (int k = 10; k > 0; k--) {
                acc = (acc + pipeline.applyAsInt(acc + k)) % 1000003;
            }
            return acc;
        };
    }
}

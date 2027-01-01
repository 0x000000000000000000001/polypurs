package ffi.Test.RecordBuilderRowOps1000;

import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class RecordBuilderRowOps1000FFICheatcodeFfi {
    private RecordBuilderRowOps1000FFICheatcodeFfi() {}

    private record BuiltRec(int a, String b, int count, int extra, String tag) {}

    public static Function<Object, Object> makeAction(int size) {
        final int baseA = 10;
        final String baseB = "alpha";
        final int baseC = 99;
        return arg -> {
            int count = ((Integer) arg).intValue();
            int acc = 0;
            for (int i = 0; i < count; i++) {
                int extra = i * 3 + 1;
                BuiltRec built = new BuiltRec(baseA + i, baseB, baseC, extra, "v1");
                BuiltRec exp = new BuiltRec(baseA + i, baseB, baseC, extra, "v1");
                int eq = (built.a() == exp.a()
                    && built.b().equals(exp.b())
                    && built.count() == exp.count()
                    && built.extra() == exp.extra()
                    && built.tag().equals(exp.tag())) ? 1 : 0;
                acc = (acc + built.a() + built.extra() + eq) % 1000003;
            }
            return acc;
        };
    }
}

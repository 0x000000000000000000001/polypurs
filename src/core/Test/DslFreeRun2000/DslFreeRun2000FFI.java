package ffi.Test.DslFreeRun2000;

import java.util.function.Function;
import java.util.function.IntFunction;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class DslFreeRun2000FFIFfi {
    private static final int MOD = 1_000_003;

    private DslFreeRun2000FFIFfi() {}

    private sealed interface Cmd permits GetState, PutState, EmitVal {}

    private record GetState(IntFunction<Free> cont) implements Cmd {}

    private record PutState(int state, Free next) implements Cmd {}

    private record EmitVal(int value, Free next) implements Cmd {}

    private sealed interface Free permits Pure, Impure, Bind {}

    private record Pure(int value) implements Free {}

    private record Impure(Cmd cmd) implements Free {}

    private record Bind(Free sub, IntFunction<Free> cont) implements Free {}

    private sealed interface ContStack permits DoneK, PushK {}

    private record DoneK() implements ContStack {}

    private record PushK(IntFunction<Free> cont, ContStack rest) implements ContStack {}

    private static final ContStack DONE_K = new DoneK();

    private static Free bindFree(Free m, IntFunction<Free> k) {
        return new Bind(m, k);
    }

    private static Free getState() {
        return new Impure(new GetState(Pure::new));
    }

    private static Free putState(int s) {
        return new Impure(new PutState(s, new Pure(s)));
    }

    private static Free emitVal(int v) {
        return new Impure(new EmitVal(v, new Pure(v)));
    }

    private static Free stepProgram(int x) {
        return bindFree(getState(), s -> {
            int sNext = Math.floorMod((long) s + (long) x * 3 + 7, MOD);
            return bindFree(putState(sNext), ignored ->
                Math.floorMod(x, 4) == 0 ? emitVal(sNext) : new Pure(sNext)
            );
        });
    }

    private static Free buildChain(int n) {
        Free acc = new Pure(0);
        for (int i = 0; i < n; i++) {
            final int idx = i;
            acc = bindFree(acc, ignored -> stepProgram(idx));
        }
        return acc;
    }

    private static int runFree(int st0, int emitted0, Free prog0) {
        int st = st0;
        long em = emitted0;
        Free prog = prog0;
        ContStack stk = DONE_K;
        while (true) {
            if (prog instanceof Pure pure) {
                if (stk instanceof DoneK) {
                    return Math.floorMod((long) st * 7 + em, MOD);
                }
                PushK top = (PushK) stk;
                prog = top.cont().apply(pure.value());
                stk = top.rest();
            } else if (prog instanceof Bind bind) {
                stk = new PushK(bind.cont(), stk);
                prog = bind.sub();
            } else {
                Cmd cmd = ((Impure) prog).cmd();
                if (cmd instanceof GetState get) {
                    prog = get.cont().apply(st);
                } else if (cmd instanceof PutState put) {
                    st = put.state();
                    prog = put.next();
                } else {
                    EmitVal emit = (EmitVal) cmd;
                    em = Math.floorMod(em * 31 + emit.value(), MOD);
                    prog = emit.next();
                }
            }
        }
    }

    public static Function<Object, Object> makeAction(int size) {
        return countObj -> {
            int n = Math.max(0, (Integer) countObj);
            Free prog = buildChain(n);
            return runFree(17, 0, prog);
        };
    }
}

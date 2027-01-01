package ffi.Test.LazyEvaluation;

public final class LazyEvaluationFFICheatcodeFfi {
    private LazyEvaluationFFICheatcodeFfi() {}

    public static int runLazyEvaluationFFICheatcode(int count) {
        int result = 0;
        for (int i = 0; i < count; i++) {
            for (int depth = 0; depth < 1000; depth++) result++;
        }
        return result;
    }
}

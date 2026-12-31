package ffi.Bench;

public final class ExtendedFfi {
    private static volatile String extendedResult;

    public static void consumeResult(String expected, String result) {
        extendedResult = result;
        if (!expected.equals(result)) {
            throw new IllegalStateException("Unstable extended benchmark result");
        }
    }
}

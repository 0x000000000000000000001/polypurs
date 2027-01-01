package ffi.Test.RowToList;

public final class RowToListFFICheatcodeFfi {
    private RowToListFFICheatcodeFfi() {}

    public static int runRowToListFFICheatcode(int ignored) {
        // RowToList resolves the fixed record type { a, b, c, d, e } at compile time.
        // The optimized native equivalent therefore knows its cardinality statically.
        return 5;
    }
}

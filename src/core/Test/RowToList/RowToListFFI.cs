namespace Test.RowToListFFI;

public static class FFI
{
    private sealed record RowNil;
    private sealed record RowCons<THead, TTail>(THead Head, TTail Tail);

    private delegate int RecordKeys<TRow>();

    private static RecordKeys<RowNil> KeysNil() => () => 0;

    private static RecordKeys<RowCons<THead, TTail>> KeysCons<THead, TTail>(RecordKeys<TTail> tail) =>
        () => 1 + tail();

    private static int Keys<TRow>(RecordKeys<TRow> dictionary, TRow record) => dictionary();

    public static int RunRowToListFFI(int ignored)
    {
        // The heterogeneous row type must agree with its recursive dictionary.
        var record = new RowCons<int, RowCons<string, RowCons<bool, RowCons<double, RowCons<string, RowNil>>>>>(
            1,
            new RowCons<string, RowCons<bool, RowCons<double, RowCons<string, RowNil>>>>(
                "two",
                new RowCons<bool, RowCons<double, RowCons<string, RowNil>>>(
                    true,
                    new RowCons<double, RowCons<string, RowNil>>(
                        4.0,
                        new RowCons<string, RowNil>("five", new RowNil())))));
        var dict = KeysCons<int, RowCons<string, RowCons<bool, RowCons<double, RowCons<string, RowNil>>>>>(
            KeysCons<string, RowCons<bool, RowCons<double, RowCons<string, RowNil>>>>(
                KeysCons<bool, RowCons<double, RowCons<string, RowNil>>>(
                    KeysCons<double, RowCons<string, RowNil>>(
                        KeysCons<string, RowNil>(KeysNil())))));
        return Keys(dict, record);
    }
}

namespace Test.RecordsFFI;

public static class FFI
{
    private sealed record Inner(int E, int F);
    private sealed record Middle(int C, Inner D);
    private sealed record DeepRecord(int A, Middle B);

    private static DeepRecord UpdateRec(int n, DeepRecord rec)
    {
        while (n > 0)
        {
            rec = rec with
            {
                A = rec.A + 1,
                B = rec.B with
                {
                    C = rec.B.C + 2,
                    D = rec.B.D with
                    {
                        E = rec.B.D.E + 3,
                        F = rec.B.D.F + (n % 5),
                    },
                },
            };
            n--;
        }
        return rec;
    }

    public static int RunRecordsFFI(int n) =>
        UpdateRec(n, new DeepRecord(0, new Middle(0, new Inner(0, 0)))).B.D.F;
}

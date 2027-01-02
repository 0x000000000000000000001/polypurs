namespace Test.RecordsFFICheatcode;

public static class FFI
{
    private sealed class Inner
    {
        public int E;
        public int F;
    }

    private sealed class Middle
    {
        public int C;
        public readonly Inner D = new Inner();
    }

    private sealed class DeepRecord
    {
        public int A;
        public readonly Middle B = new Middle();
    }

    public static int RunRecordsFFICheatcode(int n)
    {
        var rec = new DeepRecord();
        while (n > 0)
        {
            rec.A++;
            rec.B.C += 2;
            rec.B.D.E += 3;
            rec.B.D.F += n % 5;
            n--;
        }
        return rec.B.D.F;
    }
}

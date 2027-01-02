using System;

namespace Test.RecordSetSmall1000FFICheatcode;

public static class FFI
{
    private struct Small
    {
        public int A;
        public int B;
    }

    private static int Sum(Small r) => r.A + r.B;

    public static Func<object, object> MakeAction(int size)
    {
        Small fixture = new Small { A = 1, B = 2 };
        return countObj =>
        {
            int count = (int)countObj;
            Small result = fixture;
            for (int i = 0; i < count; i++) result.B++;
            return Sum(result) + Sum(fixture);
        };
    }
}

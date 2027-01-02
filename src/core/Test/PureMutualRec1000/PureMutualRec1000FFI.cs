using System;

namespace Test.PureMutualRec1000FFI;

public static class FFI
{
    private static int StepA(int n, int acc) =>
        n == 0 ? acc : StepB(n - 1, (acc + n) % 1000003);

    private static int StepB(int n, int acc) =>
        n == 0 ? acc : StepC(n - 1, (acc + n * 2 + 1) % 1000003);

    private static int StepC(int n, int acc) =>
        n == 0 ? acc : StepA(n - 1, (acc + (n % 17) + 3) % 1000003);

    private static int RunRounds(int r, int depth, int total) =>
        r == 0 ? total : RunRounds(r - 1, depth, total + StepA(depth, r));

    public static Func<object, object> MakeAction(int size)
    {
        return countObj => RunRounds(10, (int)countObj, 0);
    }
}

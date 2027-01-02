// FP-style native implementation; preparation is outside the timed action.
using System;
using System.Linq;

namespace Test.FoldableFoldMEffect5000FFI;

public static class FFI
{
    private sealed class IntRef
    {
        public int V;
        public IntRef(int v) { V = v; }
    }

    public static Func<object, object> MakeAction(int size)
    {
        int[] xs = Enumerable.Range(0, size).Select(i => (i * 23 + 7) % 997).ToArray();
        return countObj =>
        {
            int count = (int)countObj;
            var cell = new IntRef(0);
            for (int i = 0; i < count; i++)
            {
                cell.V = (cell.V + i * 3) % 1000003;
            }
            Array.ForEach(xs, x => { cell.V = (cell.V + x) % 1000003; });
            int eRes = 0;
            foreach (int x in xs)
            {
                if (x < 0)
                {
                    eRes = -1;
                    break;
                }
                eRes = (eRes + x * 5) % 1000003;
            }
            int effRes = xs.Aggregate(0, (acc, x) => (acc + x + (cell.V % 17)) % 1000003);
            return (eRes + effRes + cell.V) % 1000003;
        };
    }
}

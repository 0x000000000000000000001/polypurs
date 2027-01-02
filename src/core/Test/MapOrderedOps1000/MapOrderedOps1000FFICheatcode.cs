// Imperative native implementation; preparation is outside the timed action.
using System;
using System.Collections.Generic;

namespace Test.MapOrderedOps1000FFICheatcode;

public static class FFI
{
    private static int MkKey(int i) => (i * 7919 + 104729) % 100003;

    public static Func<object, object> MakeAction(int size)
    {
        int[] keys = new int[size];
        int[] vals = new int[size];
        int[] queries = new int[size];
        int delCount = size >> 2;
        int[] deletes = new int[delCount];
        for (int i = 0; i < size; i++)
        {
            keys[i] = MkKey(i);
            vals[i] = i + 1;
            queries[i] = (i & 1) == 0 ? MkKey(i) : MkKey(i + size);
        }
        for (int i = 0; i < delCount; i++)
        {
            deletes[i] = MkKey(i * 4);
        }

        return countObj =>
        {
            _ = (int)countObj;
            var m = new Dictionary<int, int>(size);
            for (int i = 0; i < size; i++)
            {
                m[keys[i]] = vals[i];
            }
            int lsum = 0;
            for (int i = 0; i < size; i++)
            {
                if (m.TryGetValue(queries[i], out int v))
                {
                    lsum = unchecked(lsum + v);
                }
            }
            for (int i = 0; i < delCount; i++)
            {
                m.Remove(deletes[i]);
            }
            int rsum = 0;
            foreach (int v in m.Values)
            {
                rsum = unchecked(rsum + v);
            }
            return unchecked(lsum + rsum + m.Count);
        };
    }
}

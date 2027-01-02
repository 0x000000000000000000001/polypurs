using System;

namespace Test.ArrayZipUnzip10000FFICheatcode;

public static class FFI
{
    private readonly struct Pair
    {
        public readonly int Fst;
        public readonly int Snd;

        public Pair(int fst, int snd)
        {
            Fst = fst;
            Snd = snd;
        }
    }

    public static Func<object, object> MakeAction(int size)
    {
        int[] xs = new int[size];
        int[] ys = new int[size];
        for (int i = 0; i < size; i++)
        {
            xs[i] = i + 1;
            ys[i] = ((i + 1) % 500) + 1;
        }
        return countObj =>
        {
            int n = Math.Clamp((int)countObj, 0, xs.Length);
            Pair[] zipped = new Pair[n];
            for (int i = 0; i < n; i++) zipped[i] = new Pair(xs[i], ys[i]);
            int[] left = new int[n];
            int[] right = new int[n];
            for (int i = 0; i < n; i++)
            {
                left[i] = zipped[i].Fst;
                right[i] = zipped[i].Snd;
            }
            int total = 0;
            for (int i = 0; i < n; i++)
            {
                total += (1 + (i & 1)) * (left[i] + right[i]);
            }
            return total;
        };
    }
}

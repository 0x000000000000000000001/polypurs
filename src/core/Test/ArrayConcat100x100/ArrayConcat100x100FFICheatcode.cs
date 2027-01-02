using System;

namespace Test.ArrayConcat100x100FFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int size)
    {
        int[][] chunks = new int[size][];
        for (int i = 0; i < size; i++)
        {
            int[] chunk = new int[100];
            for (int j = 0; j < 100; j++) chunk[j] = i * 100 + j + 1;
            chunks[i] = chunk;
        }
        return countObj =>
        {
            int n = Math.Clamp((int)countObj, 0, chunks.Length);
            int totalLen = 0;
            for (int i = 0; i < n; i++) totalLen += chunks[i].Length;
            int[] flat = new int[totalLen];
            int pos = 0;
            for (int i = 0; i < n; i++)
            {
                int[] chunk = chunks[i];
                Array.Copy(chunk, 0, flat, pos, chunk.Length);
                pos += chunk.Length;
            }
            int total = 0;
            for (int i = 0; i < flat.Length; i++)
            {
                total += (1 + (i & 1)) * flat[i];
            }
            return total;
        };
    }
}

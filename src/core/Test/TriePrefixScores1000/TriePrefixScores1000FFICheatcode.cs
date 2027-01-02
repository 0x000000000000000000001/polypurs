using System;

namespace Test.TriePrefixScores1000FFICheatcode;

public static class FFI
{
    private const int ModVal = 1_000_003;

    public static Func<object, object> MakeAction(int size)
    {
        int n0 = size < 0 ? 0 : size;
        byte[] wordData = new byte[n0 * 8];
        byte[] wordLens = new byte[n0];
        for (int i = 0; i < n0; i++)
        {
            int len = 4 + (i % 5);
            wordLens[i] = (byte)len;
            int baseOff = i * 8;
            for (int j = 0; j < len; j++)
            {
                wordData[baseOff + j] = (byte)((i * (j + 3) + j * 5 + 1) % 8);
            }
        }

        return countObj =>
        {
            int count = (int)countObj;
            int n = count < 0 ? 0 : (count > n0 ? n0 : count);
            int cap = Math.Max(n * 5, 16);
            int[] children = new int[cap * 8];
            int[] counts = new int[cap];
            Array.Fill(children, -1, 0, 8);
            int nodeCount = 1;

            for (int i = 0; i < n; i++)
            {
                int len = wordLens[i];
                int baseOff = i * 8;
                int node = 0;
                for (int j = 0; j < len; j++)
                {
                    int ch = wordData[baseOff + j];
                    int slot = (node << 3) + ch;
                    int nxt = children[slot];
                    if (nxt == -1)
                    {
                        if (nodeCount >= cap)
                        {
                            int newCap = cap * 2;
                            Array.Resize(ref children, newCap * 8);
                            Array.Resize(ref counts, newCap);
                            cap = newCap;
                        }
                        int allocated = nodeCount++;
                        children[slot] = allocated;
                        int allocBase = allocated << 3;
                        children[allocBase] = -1;
                        children[allocBase + 1] = -1;
                        children[allocBase + 2] = -1;
                        children[allocBase + 3] = -1;
                        children[allocBase + 4] = -1;
                        children[allocBase + 5] = -1;
                        children[allocBase + 6] = -1;
                        children[allocBase + 7] = -1;
                        counts[allocated] = 1;
                        node = allocated;
                    }
                    else
                    {
                        counts[nxt]++;
                        node = nxt;
                    }
                }
            }

            int acc = 0;
            for (int i = 0; i < n; i++)
            {
                int len = wordLens[i];
                int baseOff = i * 8;
                int node = 0;
                int s = 0;
                for (int j = 0; j < len; j++)
                {
                    int nxt = children[(node << 3) + wordData[baseOff + j]];
                    if (nxt == -1) break;
                    s += counts[nxt];
                    node = nxt;
                }
                acc = (acc * 7 + s) % ModVal;
            }
            return acc;
        };
    }
}

using System;

namespace Test.TextLz77Rle1000FFICheatcode;

public static class FFI
{
    private readonly struct Tok
    {
        public readonly bool IsMatch;
        public readonly short A;
        public readonly short B;

        public Tok(bool isMatch, short a, short b)
        {
            IsMatch = isMatch;
            A = a;
            B = b;
        }
    }

    private static int[] MkInput(int n)
    {
        var input = new int[n];
        for (int i = 0; i < n; i++)
        {
            int blk = i % 32;
            input[i] = blk < 16 ? 65 + (blk % 6) : 65 + (i * 7 + blk) % 12;
        }
        return input;
    }

    public static Func<object, object> MakeAction(int size)
    {
        int n = size > 0 ? size : 0;
        int[] input = MkInput(n);

        return countObj =>
        {
            int count = (int)countObj;
            int k = count < 0 ? 0 : (count < input.Length ? count : input.Length);
            var toks = new Tok[k];
            int tokCount = 0;
            int pos = 0;
            while (pos < k)
            {
                int start = pos > 64 ? pos - 64 : 0;
                int bestDist = 0;
                int bestLen = 0;
                for (int cur = start; cur < pos; cur++)
                {
                    int l = 0;
                    while (l < 18 && pos + l < k && input[cur + l] == input[pos + l])
                    {
                        l++;
                    }
                    if (l > bestLen)
                    {
                        bestLen = l;
                        bestDist = pos - cur;
                    }
                }
                if (bestLen >= 3)
                {
                    toks[tokCount++] = new Tok(true, (short)bestDist, (short)bestLen);
                    pos += bestLen;
                }
                else
                {
                    toks[tokCount++] = new Tok(false, (short)input[pos], 0);
                    pos++;
                }
            }

            var outBuf = new int[k];
            int outLen = 0;
            for (int i = 0; i < tokCount; i++)
            {
                Tok tok = toks[i];
                if (!tok.IsMatch)
                {
                    outBuf[outLen++] = tok.A;
                }
                else
                {
                    int dist = tok.A;
                    int len = tok.B;
                    for (int j = 0; j < len; j++)
                    {
                        outBuf[outLen] = outBuf[outLen - dist];
                        outLen++;
                    }
                }
            }

            int ck = 0;
            for (int i = 0; i < outLen; i++)
            {
                ck = (ck * 31 + outBuf[i]) % 1000003;
            }
            return (tokCount * 17 + ck) % 1000003;
        };
    }
}

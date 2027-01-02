using System;
using System.Collections.Generic;
using System.Linq;

namespace Test.TextLz77Rle1000FFI;

public static class FFI
{
    private abstract record Token;
    private sealed record Literal(int ByteVal) : Token;
    private sealed record Match(int Dist, int Len) : Token;

    private sealed class IntList
    {
        public readonly int Head;
        public readonly IntList Tail;

        public IntList(int head, IntList tail)
        {
            Head = head;
            Tail = tail;
        }
    }

    private static int Mod(int a, int b)
    {
        int r = a % b;
        return r < 0 ? r + b : r;
    }

    private static int NthFromHead(IntList list, int idx)
    {
        IntList cur = list;
        while (cur != null)
        {
            if (idx == 0) return cur.Head;
            idx--;
            cur = cur.Tail;
        }
        return 0;
    }

    private static int[] ReverseToArray(IntList list)
    {
        int count = 0;
        IntList rev = null;
        for (IntList cur = list; cur != null; cur = cur.Tail)
        {
            rev = new IntList(cur.Head, rev);
            count++;
        }
        var result = new int[count];
        int i = 0;
        for (IntList cur = rev; cur != null; cur = cur.Tail)
        {
            result[i++] = cur.Head;
        }
        return result;
    }

    private static int MatchLen(int[] input, int n, int p1, int p2) =>
        Enumerable.Range(0, 18)
            .TakeWhile(acc => p2 + acc < n && input[p1 + acc] == input[p2 + acc])
            .Count();

    private static (int Dist, int Len) FindBest(int[] input, int n, int pos)
    {
        int winStart = pos > 64 ? pos - 64 : 0;
        return Enumerable.Range(winStart, pos - winStart)
            .Aggregate((Dist: 0, Len: 0), (best, cur) =>
            {
                int l = MatchLen(input, n, cur, pos);
                return l > best.Len ? (pos - cur, l) : best;
            });
    }

    private static List<Token> Compress(int[] input, int n)
    {
        List<Token> Go(int pos, List<Token> acc)
        {
            if (pos >= n) return acc;
            var (dist, len) = FindBest(input, n, pos);
            if (len >= 3)
            {
                acc.Add(new Match(dist, len));
                return Go(pos + len, acc);
            }
            acc.Add(new Literal(input[pos]));
            return Go(pos + 1, acc);
        }
        return Go(0, new List<Token>());
    }

    private static int[] Decompress(List<Token> tokens)
    {
        IntList revList = tokens.Aggregate((IntList)null, (list, tok) => tok switch
        {
            Literal lit => new IntList(lit.ByteVal, list),
            Match m => Enumerable.Range(0, m.Len).Aggregate(list, (acc, _) =>
            {
                int v = NthFromHead(acc, m.Dist - 1);
                return new IntList(v, acc);
            }),
            _ => list,
        });
        return ReverseToArray(revList);
    }

    private static int Checksum(int[] xs) =>
        xs.Aggregate(0, (acc, v) => Mod(acc * 31 + v, 1000003));

    private static int[] MkInput(int n) =>
        Enumerable.Range(0, n).Select(i =>
        {
            int blk = Mod(i, 32);
            return blk < 16 ? 65 + Mod(blk, 6) : 65 + Mod(i * 7 + blk, 12);
        }).ToArray();

    public static Func<object, object> MakeAction(int size)
    {
        int n = size > 0 ? size : 0;
        int[] input = MkInput(n);

        return countObj =>
        {
            int count = (int)countObj;
            int k = count < 0 ? 0 : (count < input.Length ? count : input.Length);
            List<Token> toks = Compress(input, k);
            int[] rt = Decompress(toks);
            return Mod(toks.Count * 17 + Checksum(rt), 1000003);
        };
    }
}

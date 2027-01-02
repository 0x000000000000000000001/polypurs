using System;
using System.Collections.Generic;

namespace Test.AppSpreadsheetEval200FFICheatcode;

public static class FFI
{
    private const byte OpConst = 0;
    private const byte OpRef = 1;
    private const byte OpAdd = 2;
    private const byte OpMul = 3;
    private const byte OpSumRange = 4;
    private const byte OpIfPos = 5;

    private readonly struct FNode
    {
        public readonly byte Op;
        public readonly int A;
        public readonly int B;
        public readonly int C;

        public FNode(byte op, int a, int b, int c)
        {
            Op = op;
            A = a;
            B = b;
            C = c;
        }
    }

    private static int AddNode(List<FNode> pool, byte op, int a, int b = 0, int c = 0)
    {
        int idx = pool.Count;
        pool.Add(new FNode(op, a, b, c));
        return idx;
    }

    private static (FNode[] Pool, int[] Roots) BuildSheet(int n)
    {
        var pool = new List<FNode>(n * 4);
        var roots = new int[n];
        for (int i = 0; i < n; i++)
        {
            if (i < 20)
            {
                roots[i] = AddNode(pool, OpConst, 3 + (i * 11 + 5) % 47);
            }
            else
            {
                switch (i % 5)
                {
                    case 0:
                    {
                        int r1 = AddNode(pool, OpRef, i - 1);
                        int r7 = AddNode(pool, OpRef, i - 7);
                        int c3 = AddNode(pool, OpConst, 3);
                        int mul = AddNode(pool, OpMul, r7, c3);
                        roots[i] = AddNode(pool, OpAdd, r1, mul);
                        break;
                    }
                    case 1:
                    {
                        int lo = i > 8 ? i - 8 : 0;
                        roots[i] = AddNode(pool, OpSumRange, lo, i - 1);
                        break;
                    }
                    case 2:
                    {
                        int rc = AddNode(pool, OpRef, i - 3);
                        int r2 = AddNode(pool, OpRef, i - 2);
                        int c11 = AddNode(pool, OpConst, 11);
                        int t = AddNode(pool, OpAdd, r2, c11);
                        int r5 = AddNode(pool, OpRef, i - 5);
                        int c2 = AddNode(pool, OpConst, 2);
                        int e = AddNode(pool, OpMul, r5, c2);
                        roots[i] = AddNode(pool, OpIfPos, rc, t, e);
                        break;
                    }
                    case 3:
                    {
                        int ra = AddNode(pool, OpRef, (i * 3) % i);
                        int r1 = AddNode(pool, OpRef, i - 1);
                        int c1 = AddNode(pool, OpConst, 1);
                        int add = AddNode(pool, OpAdd, r1, c1);
                        roots[i] = AddNode(pool, OpMul, ra, add);
                        break;
                    }
                    default:
                    {
                        int lo = i > 5 ? i - 5 : 0;
                        int sr = AddNode(pool, OpSumRange, lo, i - 1);
                        int r9 = AddNode(pool, OpRef, i - 9);
                        roots[i] = AddNode(pool, OpAdd, sr, r9);
                        break;
                    }
                }
            }
        }
        return (pool.ToArray(), roots);
    }

    private static int EvalNode(int nodeIdx, FNode[] pool, int[] roots, int cellCount, int[] vals, bool[] done)
    {
        ref readonly FNode f = ref pool[nodeIdx];
        switch (f.Op)
        {
            case OpConst:
                return f.A;
            case OpRef:
                return EvalCell(f.A, pool, roots, cellCount, vals, done);
            case OpAdd:
            {
                int va = EvalNode(f.A, pool, roots, cellCount, vals, done);
                int vb = EvalNode(f.B, pool, roots, cellCount, vals, done);
                return (va + vb) % 1000003;
            }
            case OpMul:
            {
                int va = EvalNode(f.A, pool, roots, cellCount, vals, done);
                int vb = EvalNode(f.B, pool, roots, cellCount, vals, done);
                return (va * vb) % 1000003;
            }
            case OpSumRange:
            {
                int acc = 0;
                for (int i = f.A; i <= f.B; i++)
                {
                    acc = (acc + EvalCell(i, pool, roots, cellCount, vals, done)) % 1000003;
                }
                return acc;
            }
            case OpIfPos:
            {
                int vc = EvalNode(f.A, pool, roots, cellCount, vals, done);
                return (vc & 1) == 0
                    ? EvalNode(f.B, pool, roots, cellCount, vals, done)
                    : EvalNode(f.C, pool, roots, cellCount, vals, done);
            }
            default:
                return 0;
        }
    }

    private static int EvalCell(int idx, FNode[] pool, int[] roots, int cellCount, int[] vals, bool[] done)
    {
        if (idx < 0 || idx >= cellCount) return 0;
        if (done[idx]) return vals[idx];
        int v = EvalNode(roots[idx], pool, roots, cellCount, vals, done);
        vals[idx] = v;
        done[idx] = true;
        return v;
    }

    public static Func<object, object> MakeAction(int size)
    {
        int n = size > 0 ? size : 0;
        var (pool, roots) = BuildSheet(n);

        return countObj =>
        {
            int count = (int)countObj;
            int k = count < 0 ? 0 : (count < roots.Length ? count : roots.Length);
            var vals = new int[k];
            var done = new bool[k];
            int acc = 0;
            for (int i = 0; i < k; i++)
            {
                int v = EvalCell(i, pool, roots, k, vals, done);
                acc = (acc * 7 + v) % 1000003;
            }
            return acc;
        };
    }
}

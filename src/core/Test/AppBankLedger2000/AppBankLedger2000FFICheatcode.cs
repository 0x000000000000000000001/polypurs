using System;
using System.Collections.Generic;
using System.Runtime.InteropServices;

namespace Test.AppBankLedger2000FFICheatcode;

public static class FFI
{
    private readonly struct BankTx
    {
        public readonly byte Kind;
        public readonly string Src;
        public readonly string Dst;
        public readonly int Amt;

        public BankTx(byte kind, string src, string dst, int amt)
        {
            Kind = kind;
            Src = src;
            Dst = dst;
            Amt = amt;
        }
    }

    private readonly struct AcctBal
    {
        public readonly string Key;
        public readonly int Bal;

        public AcctBal(string key, int bal)
        {
            Key = key;
            Bal = bal;
        }
    }

    private static BankTx[] BuildTxs(int n)
    {
        var names = new string[64];
        for (int i = 0; i < 64; i++) names[i] = "acct_" + i;

        var txs = new BankTx[n];
        for (int i = 0; i < n; i++)
        {
            if (i < 64)
            {
                txs[i] = new BankTx(0, names[i], null, 500 + (i * 37) % 500);
            }
            else
            {
                int m = i % 5;
                if (m == 0)
                {
                    txs[i] = new BankTx(0, names[(i * 7) % 64], null, 50 + (i * 13) % 200);
                }
                else if (m == 1)
                {
                    txs[i] = new BankTx(1, names[(i * 11) % 64], null, 30 + (i * 17) % 300);
                }
                else
                {
                    txs[i] = new BankTx(2, names[(i * 13 + 3) % 64], names[(i * 29 + 7) % 64], 20 + (i * 19) % 180);
                }
            }
        }
        return txs;
    }

    public static Func<object, object> MakeAction(int size)
    {
        int n = size > 0 ? size : 0;
        BankTx[] txs = BuildTxs(n);

        return countObj =>
        {
            int count = (int)countObj;
            int k = count < 0 ? 0 : (count < txs.Length ? count : txs.Length);
            var balances = new Dictionary<string, int>(128, StringComparer.Ordinal);
            int rejected = 0;
            int fees = 0;

            for (int i = 0; i < k; i++)
            {
                ref readonly BankTx tx = ref txs[i];
                if (tx.Kind == 0)
                {
                    ref int bal = ref CollectionsMarshal.GetValueRefOrAddDefault(balances, tx.Src, out _);
                    bal += tx.Amt;
                }
                else if (tx.Kind == 1)
                {
                    ref int bal = ref CollectionsMarshal.GetValueRefOrNullRef(balances, tx.Src);
                    if (System.Runtime.CompilerServices.Unsafe.IsNullRef(ref bal))
                    {
                        if (0 < tx.Amt)
                        {
                            rejected++;
                        }
                        else
                        {
                            balances[tx.Src] = -tx.Amt;
                        }
                    }
                    else if (bal < tx.Amt)
                    {
                        rejected++;
                    }
                    else
                    {
                        bal -= tx.Amt;
                    }
                }
                else
                {
                    int fee = tx.Amt / 50;
                    if (fee < 1) fee = 1;
                    int needed = tx.Amt + fee;
                    if (string.Equals(tx.Src, tx.Dst, StringComparison.Ordinal) ||
                        !balances.TryGetValue(tx.Src, out int curSrc) ||
                        curSrc < needed)
                    {
                        rejected++;
                    }
                    else
                    {
                        balances[tx.Src] = curSrc - needed;
                        ref int dstBal = ref CollectionsMarshal.GetValueRefOrAddDefault(balances, tx.Dst, out _);
                        dstBal += tx.Amt;
                        fees = (fees + fee) % 1000003;
                    }
                }
            }

            var list = new AcctBal[balances.Count];
            int idx = 0;
            foreach (var kv in balances)
            {
                list[idx++] = new AcctBal(kv.Key, kv.Value);
            }
            Array.Sort(list, static (a, b) => string.CompareOrdinal(a.Key, b.Key));

            int balSum = 0;
            for (int i = 0; i < list.Length; i++)
            {
                balSum = (balSum * 3 + list[i].Bal) % 1000003;
            }
            return (balSum + fees * 7 + rejected * 19) % 1000003;
        };
    }
}

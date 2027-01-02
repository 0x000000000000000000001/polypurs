using System;

namespace Test.MtlTaglessAppM2000FFICheatcode;

public static class FFI
{
    private readonly struct Config
    {
        public readonly int Mul;
        public readonly int Bias;
        public readonly int Limit;

        public Config(int mul, int bias, int limit)
        {
            Mul = mul;
            Bias = bias;
            Limit = limit;
        }
    }

    private readonly struct AccountState
    {
        public readonly int Balance;
        public readonly int FeeAcc;
        public readonly int TxCount;
        public readonly int Streak;

        public AccountState(int balance, int feeAcc, int txCount, int streak)
        {
            Balance = balance;
            FeeAcc = feeAcc;
            TxCount = txCount;
            Streak = streak;
        }
    }

    public static Func<object, object> MakeAction(int size)
    {
        Config cfg = new Config(17, 31, 650);
        AccountState st0 = new AccountState(100, 0, 0, 1);

        return countObj =>
        {
            int count = (int)countObj;
            int n = count > 0 ? count : 0;

            int mul = cfg.Mul;
            int bias = cfg.Bias;
            int limit = cfg.Limit;

            int balance = st0.Balance;
            int feeAcc = st0.FeeAcc;
            int txCount = st0.TxCount;
            int streak = st0.Streak;

            for (int i = 0; i < n; i++)
            {
                int amount = (i * mul + bias + txCount * 7) % 1009;
                int fee = (amount + streak * 3) % 41;
                if (amount > limit && (i % 5 == 0))
                {
                    int code = (amount - limit) % 251;
                    feeAcc = (feeAcc + code + 1) % 1000003;
                    streak = 0;
                }
                else
                {
                    balance = (balance + amount) % 1000003;
                    feeAcc = (feeAcc + fee) % 1000003;
                    txCount++;
                    if (i % 3 == 0)
                    {
                        int bonus = (streak * mul + fee + bias) % 97;
                        balance = (balance + bonus) % 1000003;
                        streak++;
                    }
                }
            }

            return (balance + feeAcc * 3 + txCount * 7 + streak * 13) % 1000003;
        };
    }
}

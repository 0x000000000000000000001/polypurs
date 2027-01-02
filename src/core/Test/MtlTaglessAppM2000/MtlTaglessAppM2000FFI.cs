using System;
using System.Linq;

namespace Test.MtlTaglessAppM2000FFI;

public static class FFI
{
    private readonly record struct Config(int Mul, int Bias, int Limit);
    private readonly record struct AccountState(int Balance, int FeeAcc, int TxCount, int Streak);
    private readonly record struct Unit;

    private readonly record struct AppRes<TA>(bool IsOk, TA Value, AccountState State, int Error)
    {
        public static AppRes<TA> Ok(TA value, AccountState state) => new AppRes<TA>(true, value, state, 0);
        public static AppRes<TA> Err(int error) => new AppRes<TA>(false, default, default, error);
    }

    private delegate AppRes<TA> AppM<TA>(Config cfg, AccountState st);

    private static int Mod(int a, int b)
    {
        int r = a % b;
        return r < 0 ? r + b : r;
    }

    private static AppM<TA> Pure<TA>(TA a) => (_, st) => AppRes<TA>.Ok(a, st);

    private static AppM<TB> Bind<TA, TB>(AppM<TA> m, Func<TA, AppM<TB>> f) =>
        (cfg, st) =>
        {
            AppRes<TA> res = m(cfg, st);
            return res.IsOk ? f(res.Value)(cfg, res.State) : AppRes<TB>.Err(res.Error);
        };

    private static AppM<Config> GetConfig() => (cfg, st) => AppRes<Config>.Ok(cfg, st);
    private static AppM<AccountState> GetState() => (_, st) => AppRes<AccountState>.Ok(st, st);
    private static AppM<Unit> PutState(AccountState next) => (_, _) => AppRes<Unit>.Ok(default, next);
    private static AppM<Unit> ModifyState(Func<AccountState, AccountState> f) => (_, st) => AppRes<Unit>.Ok(default, f(st));
    private static AppM<Unit> FailWith(int code) => (_, _) => AppRes<Unit>.Err(code);

    private static AppM<TA> CatchFail<TA>(AppM<TA> act, Func<int, AppM<TA>> handler) =>
        (cfg, st) =>
        {
            AppRes<TA> res = act(cfg, st);
            return res.IsOk ? res : handler(res.Error)(cfg, st);
        };

    private static AppM<Unit> ApplyBonus(int delta) =>
        Bind(GetConfig(), cfg =>
            Bind(GetState(), st =>
            {
                int bonus = Mod(st.Streak * cfg.Mul + delta + cfg.Bias, 97);
                return PutState(st with
                {
                    Balance = Mod(st.Balance + bonus, 1000003),
                    Streak = st.Streak + 1,
                });
            }));

    private static AppM<Unit> StepTx(int i) =>
        Bind(GetConfig(), cfg =>
            Bind(GetState(), st =>
            {
                int amount = Mod(i * cfg.Mul + cfg.Bias + st.TxCount * 7, 1009);
                int fee = Mod(amount + st.Streak * 3, 41);
                return Bind(
                    ModifyState(s => s with
                    {
                        Balance = Mod(s.Balance + amount, 1000003),
                        FeeAcc = Mod(s.FeeAcc + fee, 1000003),
                        TxCount = s.TxCount + 1,
                    }),
                    _ =>
                    {
                        if (amount > cfg.Limit && Mod(i, 5) == 0)
                        {
                            return FailWith(Mod(amount - cfg.Limit, 251));
                        }
                        if (Mod(i, 3) == 0)
                        {
                            return ApplyBonus(fee);
                        }
                        return Pure(default(Unit));
                    });
            }));

    public static Func<object, object> MakeAction(int size)
    {
        Config cfg0 = new Config(17, 31, 650);
        AccountState st0 = new AccountState(100, 0, 0, 1);

        return countObj =>
        {
            int count = (int)countObj;
            int n = count > 0 ? count : 0;
            AppRes<Unit> res = Enumerable.Range(0, n).Aggregate(AppRes<Unit>.Ok(default, st0), (acc, i) =>
            {
                if (!acc.IsOk) return acc;
                AppM<Unit> act = CatchFail(StepTx(i), code =>
                    ModifyState(s => s with
                    {
                        FeeAcc = Mod(s.FeeAcc + code + 1, 1000003),
                        Streak = 0,
                    }));
                return act(cfg0, acc.State);
            });
            if (!res.IsOk) return res.Error;
            AccountState fin = res.State;
            return Mod(fin.Balance + fin.FeeAcc * 3 + fin.TxCount * 7 + fin.Streak * 13, 1000003);
        };
    }
}

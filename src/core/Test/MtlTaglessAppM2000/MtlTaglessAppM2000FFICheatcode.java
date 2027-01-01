package ffi.Test.MtlTaglessAppM2000;

import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class MtlTaglessAppM2000FFICheatcodeFfi {
    private MtlTaglessAppM2000FFICheatcodeFfi() {}

    private static int psMod(long a, int b) {
        int r = (int) (a % b);
        return r < 0 ? r + b : r;
    }

    public static Function<Object, Object> makeAction(int size) {
        final int mul = 17;
        final int bias = 31;
        final int limit = 650;
        final int initBalance = 100;
        final int initFeeAcc = 0;
        final int initTxCount = 0;
        final int initStreak = 1;

        return arg -> {
            int n = ((Integer) arg).intValue();
            int balance = initBalance;
            int feeAcc = initFeeAcc;
            int txCount = initTxCount;
            int streak = initStreak;

            for (int i = 0; i < n; i++) {
                int amount = psMod((long) i * mul + bias + (long) txCount * 7L, 1009);
                int fee = psMod((long) amount + (long) streak * 3L, 41);
                if (amount > limit && (i % 5 == 0)) {
                    int code = psMod(amount - limit, 251);
                    feeAcc = psMod((long) feeAcc + code + 1L, 1_000_003);
                    streak = 0;
                } else {
                    balance = psMod((long) balance + amount, 1_000_003);
                    feeAcc = psMod((long) feeAcc + fee, 1_000_003);
                    txCount++;
                    if (i % 3 == 0) {
                        int bonus = psMod((long) streak * mul + fee + bias, 97);
                        balance = psMod((long) balance + bonus, 1_000_003);
                        streak++;
                    }
                }
            }
            return psMod(
                (long) balance + (long) feeAcc * 3L + (long) txCount * 7L + (long) streak * 13L,
                1_000_003
            );
        };
    }
}

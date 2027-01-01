package ffi.Test.MtlTaglessAppM2000;

import java.util.function.Function;
import java.util.function.IntFunction;
import java.util.function.UnaryOperator;

// FP-style native Java implementation (monadic Reader/State/Except AppM combinators); fixtures are prepared once in makeAction.
public final class MtlTaglessAppM2000FFIFfi {
    private MtlTaglessAppM2000FFIFfi() {}

    private record Config(int mul, int bias, int limit) {}
    private record AccountState(int balance, int feeAcc, int txCount, int streak) {}

    private sealed interface AppRes<A> permits Ok, Err {}
    private record Ok<A>(A value, AccountState state) implements AppRes<A> {}
    private record Err<A>(int code) implements AppRes<A> {}

    @FunctionalInterface
    private interface AppM<A> {
        AppRes<A> run(Config cfg, AccountState st);
    }

    private static int psMod(int a, int b) {
        return Math.floorMod(a, b);
    }

    private static <A> AppM<A> pureM(A a) {
        return (cfg, st) -> new Ok<>(a, st);
    }

    private static <A, B> AppM<B> bindM(AppM<A> m, Function<A, AppM<B>> f) {
        return (cfg, st) -> {
            AppRes<A> r = m.run(cfg, st);
            if (r instanceof Ok<A> ok) {
                return f.apply(ok.value()).run(cfg, ok.state());
            }
            Err<A> err = (Err<A>) r;
            return new Err<>(err.code());
        };
    }

    private static AppM<Config> getConfig() {
        return (cfg, st) -> new Ok<>(cfg, st);
    }

    private static AppM<AccountState> getState() {
        return (cfg, st) -> new Ok<>(st, st);
    }

    private static AppM<Void> putState(AccountState next) {
        return (cfg, st) -> new Ok<>(null, next);
    }

    private static AppM<Void> modifyState(UnaryOperator<AccountState> f) {
        return (cfg, st) -> new Ok<>(null, f.apply(st));
    }

    private static AppM<Void> failWith(int code) {
        return (cfg, st) -> new Err<>(code);
    }

    private static <A> AppM<A> catchFail(AppM<A> m, IntFunction<AppM<A>> handler) {
        return (cfg, st) -> {
            AppRes<A> r = m.run(cfg, st);
            if (r instanceof Ok<A>) {
                return r;
            }
            Err<A> err = (Err<A>) r;
            return handler.apply(err.code()).run(cfg, st);
        };
    }

    private static AppM<Void> applyBonus(int delta) {
        return bindM(getConfig(), cfg ->
            bindM(getState(), st -> {
                int bonus = psMod(st.streak() * cfg.mul() + delta + cfg.bias(), 97);
                return putState(new AccountState(
                    psMod(st.balance() + bonus, 1_000_003),
                    st.feeAcc(),
                    st.txCount(),
                    st.streak() + 1
                ));
            })
        );
    }

    private static AppM<Void> stepTx(int i) {
        return bindM(getConfig(), cfg ->
            bindM(getState(), st -> {
                int amount = psMod(i * cfg.mul() + cfg.bias() + st.txCount() * 7, 1009);
                int fee = psMod(amount + st.streak() * 3, 41);
                return bindM(
                    modifyState(s -> new AccountState(
                        psMod(s.balance() + amount, 1_000_003),
                        psMod(s.feeAcc() + fee, 1_000_003),
                        s.txCount() + 1,
                        s.streak()
                    )),
                    unused -> (cfg2, st2) -> {
                        if (amount > cfg2.limit() && psMod(i, 5) == 0) {
                            return failWith(psMod(amount - cfg2.limit(), 251)).run(cfg2, st2);
                        }
                        if (psMod(i, 3) == 0) {
                            return applyBonus(fee).run(cfg2, st2);
                        }
                        return pureM((Void) null).run(cfg2, st2);
                    }
                );
            })
        );
    }

    public static Function<Object, Object> makeAction(int size) {
        final Config cfg0 = new Config(17, 31, 650);
        final AccountState st0 = new AccountState(100, 0, 0, 1);
        return arg -> {
            int n = ((Integer) arg).intValue();
            AccountState st = st0;
            for (int i = 0; i < n; i++) {
                AppM<Void> act = catchFail(stepTx(i), code ->
                    modifyState(s -> new AccountState(
                        s.balance(),
                        psMod(s.feeAcc() + code + 1, 1_000_003),
                        s.txCount(),
                        0
                    ))
                );
                AppRes<Void> r = act.run(cfg0, st);
                if (r instanceof Err<Void> err) {
                    return err.code();
                }
                st = ((Ok<Void>) r).state();
            }
            return psMod(
                st.balance() + st.feeAcc() * 3 + st.txCount() * 7 + st.streak() * 13,
                1_000_003
            );
        };
    }
}

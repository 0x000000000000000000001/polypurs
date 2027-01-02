using System;

namespace Test.StateMonadFFI;

public static class FFI
{
    private readonly struct UnitValue { }

    private sealed record StateResult<S, A>(A Value, S State);

    private delegate StateResult<S, A> State<S, A>(S initial);

    private static State<S, B> BindState<S, A, B>(State<S, A> action, Func<A, State<S, B>> next) =>
        initial =>
        {
            StateResult<S, A> first = action(initial);
            return next(first.Value)(first.State);
        };

    private static State<S, A> PureState<S, A>(A value) =>
        initial => new StateResult<S, A>(value, initial);

    private static State<S, S> GetState<S>() =>
        initial => new StateResult<S, S>(initial, initial);

    private static State<S, UnitValue> PutState<S>(S value) =>
        _ => new StateResult<S, UnitValue>(default, value);

    private static State<S, UnitValue> ModifyState<S>(Func<S, S> update) =>
        BindState(GetState<S>(), current => PutState(update(current)));

    private static State<int, UnitValue> ChainModifications(int depth) =>
        depth == 0
            ? PureState<int, UnitValue>(default)
            : BindState(ModifyState<int>(x => x + 1), _ => ChainModifications(depth - 1));

    public static int RunStateMonadFFI(int depth)
    {
        // The shared FFI wrapper supplies depth 60; keep the PureScript test's 20 repetitions.
        int result = 0;
        for (int i = 0; i < 20; i++)
        {
            result += ChainModifications(depth)(0).State;
        }
        return result;
    }
}

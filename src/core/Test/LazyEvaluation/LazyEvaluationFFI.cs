using System;

namespace Test.LazyEvaluationFFI;

public static class FFI
{
    private delegate T LazyThunk<T>();

    private static LazyThunk<T> Defer<T>(Func<T> thunk) => () => thunk();

    private static T Force<T>(LazyThunk<T> value) => value();

    private static LazyThunk<int> BuildThunks(int depth, LazyThunk<int> initial)
    {
        LazyThunk<int> current = initial;
        for (int i = 0; i < depth; i++)
        {
            LazyThunk<int> previous = current;
            current = Defer(() => Force(previous) + 1);
        }
        return current;
    }

    public static int RunLazyEvaluationFFI(int count)
    {
        int result = 0;
        for (int i = 0; i < count; i++)
        {
            result += Force(BuildThunks(1000, Defer(() => 0)));
        }
        return result;
    }
}

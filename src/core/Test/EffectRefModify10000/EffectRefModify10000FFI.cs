using System;

namespace Test.EffectRefModify10000FFI;

public static class FFI
{
    private sealed class RefBox<T>
    {
        public T Value;
        public RefBox(T value) { Value = value; }
    }

    private static RefBox<T> NewRef<T>(T value) => new RefBox<T>(value);
    private static void ModifyRef<T>(Func<T, T> f, RefBox<T> cell) => cell.Value = f(cell.Value);
    private static T ReadRef<T>(RefBox<T> cell) => cell.Value;

    public static Func<object, object> MakeAction(int size)
    {
        return countObj =>
        {
            int count = (int)countObj;
            RefBox<int> cell = NewRef(0);
            for (int i = 0; i < count; i++)
            {
                ModifyRef(value => value + 1, cell);
            }
            return ReadRef(cell);
        };
    }
}

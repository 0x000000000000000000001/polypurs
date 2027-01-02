using System;

namespace Test.EffectRefWrite10000FFI;

public static class FFI
{
    private sealed class RefBox<T>
    {
        public T Value;
        public RefBox(T value) { Value = value; }
    }

    private static RefBox<T> NewRef<T>(T value) => new RefBox<T>(value);
    private static void WriteRef<T>(T value, RefBox<T> cell) => cell.Value = value;
    private static T ReadRef<T>(RefBox<T> cell) => cell.Value;

    public static Func<object, object> MakeAction(int size)
    {
        return countObj =>
        {
            int count = (int)countObj;
            RefBox<int> cell = NewRef(0);
            for (int i = 1; i <= count; i++)
            {
                WriteRef(i, cell);
            }
            return ReadRef(cell);
        };
    }
}

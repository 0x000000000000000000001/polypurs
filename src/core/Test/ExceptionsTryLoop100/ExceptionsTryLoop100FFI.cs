// FP-style native implementation; preparation is outside the timed action.
using System;

namespace Test.ExceptionsTryLoop100FFI;

public static class FFI
{
    private sealed record TryResult<T>(bool Ok, T Value, Exception Error);

    private static TryResult<T> TryEffect<T>(Func<T> fn)
    {
        try
        {
            return new TryResult<T>(true, fn(), null);
        }
        catch (Exception e)
        {
            return new TryResult<T>(false, default, e);
        }
    }

    public static Func<object, object> MakeAction(int _size)
    {
        return countObj =>
        {
            int count = (int)countObj;
            int acc = 0;
            for (int i = 1; i <= count; i++)
            {
                int cur = acc;
                int step = i;
                TryResult<int> res = TryEffect(() => unchecked(cur + step));
                if (res.Ok)
                {
                    acc = res.Value;
                }
            }
            return acc;
        };
    }
}

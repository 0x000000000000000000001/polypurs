// FP-style native implementation; preparation is outside the timed action.
using System;

namespace Test.ExceptionsThrowCatchLoop100FFI;

public static class FFI
{
    private static T CatchEffect<T>(Func<Exception, T> handler, Func<T> action)
    {
        try
        {
            return action();
        }
        catch (Exception e)
        {
            return handler(e);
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
                int len = CatchEffect(e => e.Message.Length, () => throw new Exception("boom"));
                acc = unchecked(acc + i + len);
            }
            return acc;
        };
    }
}

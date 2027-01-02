// Imperative native implementation; preparation is outside the timed action.
using System;

namespace Test.ExceptionsTryLoop100FFICheatcode;

public static class FFI
{
    public static Func<object, object> MakeAction(int _size)
    {
        return countObj =>
        {
            int count = (int)countObj;
            int acc = 0;
            for (int i = 1; i <= count; i++)
            {
                try
                {
                    acc = unchecked(acc + i);
                }
                catch (Exception)
                {
                }
            }
            return acc;
        };
    }
}

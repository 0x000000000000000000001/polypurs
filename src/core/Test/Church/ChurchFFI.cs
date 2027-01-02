using System;

namespace Test.ChurchFFI;

public static class FFI
{
    private delegate Func<T, T> Church<T>(Func<T, T> f);

    private static Church<T> Zero<T>() => _ => x => x;

    private static Church<T> Succ<T>(Church<T> prev) =>
        f => x => f(prev(f)(x));

    private static Church<int> FromInt(int n) =>
        n == 0 ? Zero<int>() : Succ(FromInt(n - 1));

    private static Church<T> Mul<T>(Church<T> m, Church<T> n) =>
        f => x => m(n(f))(x);

    private static Church<int> Square(int n) =>
        Mul(FromInt(n), FromInt(n));

    public static int RunChurchFFI(int n)
    {
        Church<int> fourthPower = Mul(Square(n), Square(n));
        Church<int> fifthPower = Mul(fourthPower, FromInt(n));
        return fifthPower(x => x + 1)(0);
    }
}

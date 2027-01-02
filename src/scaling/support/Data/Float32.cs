using System;

namespace Data.Float32;

public static class FFI
{
    public static float FromNumber(double x) => (float)x;

    public static double ToNumber(float x) => (double)x;

    public static float FromInt(int n) => (float)n;

    public static float Add(float a, float b) => a + b;

    public static float Sub(float a, float b) => a - b;

    public static float Mul(float a, float b) => a * b;

    public static float Div(float a, float b) => a / b;

    public static float Negate(float x) => -x;

    public static bool Eq(float a, float b) => a == b;

    public static bool NotEq(float a, float b) => a != b;

    public static bool Lt(float a, float b) => a < b;

    public static bool Lte(float a, float b) => a <= b;

    public static bool Gt(float a, float b) => a > b;

    public static bool Gte(float a, float b) => a >= b;

    public static float Sqrt(float x) => MathF.Sqrt(x);

    public static float Abs(float x) => MathF.Abs(x);

    public static float Min(float a, float b) => MathF.Min(a, b);

    public static float Max(float a, float b) => MathF.Max(a, b);

    public static float Clamp(float x, float lo, float hi) => MathF.Min(MathF.Max(x, lo), hi);

    public static float Floor(float x) => MathF.Floor(x);

    public static float Ceil(float x) => MathF.Ceiling(x);

    public static float Round(float x)
    {
        if (float.IsNaN(x) || float.IsInfinity(x) || x == 0.0f) return x;
        return (float)Math.Floor((double)x + 0.5d);
    }

    public static float Sin(float x) => MathF.Sin(x);

    public static float Cos(float x) => MathF.Cos(x);

    public static int FloorToInt(float x)
    {
        if (!float.IsFinite(x)) return 0;
        double f = Math.Floor((double)x);
        if (f >= int.MinValue && f <= int.MaxValue) return (int)f;
        if (Math.Abs(f) >= 9223372036854775808.0) return 0;
        return unchecked((int)(long)f);
    }
}

package ffi.Data;

public final class Float32Ffi {
    public static float fromNumber(double x) {
        return (float) x;
    }

    public static double toNumber(float x) {
        return (double) x;
    }

    public static float fromInt(int n) {
        return (float) n;
    }

    public static float add(float a, float b) {
        return a + b;
    }

    public static float sub(float a, float b) {
        return a - b;
    }

    public static float mul(float a, float b) {
        return a * b;
    }

    public static float div(float a, float b) {
        return a / b;
    }

    public static float negate(float x) {
        return -x;
    }

    public static boolean eq(float a, float b) {
        return a == b;
    }

    public static boolean notEq(float a, float b) {
        return a != b;
    }

    public static boolean lt(float a, float b) {
        return a < b;
    }

    public static boolean lte(float a, float b) {
        return a <= b;
    }

    public static boolean gt(float a, float b) {
        return a > b;
    }

    public static boolean gte(float a, float b) {
        return a >= b;
    }

    public static float sqrt(float x) {
        return (float) Math.sqrt(x);
    }

    public static float abs(float x) {
        return Math.abs(x);
    }

    public static float min(float a, float b) {
        return Math.min(a, b);
    }

    public static float max(float a, float b) {
        return Math.max(a, b);
    }

    public static float clamp(float x, float lo, float hi) {
        return Math.min(Math.max(x, lo), hi);
    }

    public static float floor(float x) {
        return (float) Math.floor(x);
    }

    public static float ceil(float x) {
        return (float) Math.ceil(x);
    }

    public static float round(float x) {
        if (Float.isNaN(x) || Float.isInfinite(x) || x == 0.0f) return x;
        return (float) Math.floor(x + 0.5d);
    }

    public static float sin(float x) {
        return (float) Math.sin(x);
    }

    public static float cos(float x) {
        return (float) Math.cos(x);
    }

    public static int floorToInt(float x) {
        return (int) Math.floor(x);
    }
}

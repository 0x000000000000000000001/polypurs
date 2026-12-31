package ffi.Sfpurs.ExpressionLanguage;

import java.util.Arrays;

public final class AstFfi {
    public static String rtrimDots(String s) {
        int end = s.length();
        while (end > 0 && s.charAt(end - 1) == '.') {
            end--;
        }
        return end == s.length() ? s : s.substring(0, end);
    }

    public static Object[] arrSnoc(String s, Object[] a) {
        Object[] out = Arrays.copyOf(a, a.length + 1);
        out[a.length] = s;
        return out;
    }
}

package ffi.Sfpurs.ExpressionLanguage;

import java.math.BigDecimal;
import java.nio.charset.StandardCharsets;

public final class BytesFfi {
    private static String longStr = "";
    private static byte[] longBuf = null;
    private static String shortStr = "";
    private static byte[] shortBuf = null;

    private static boolean isPureAscii(String s) {
        int len = s.length();
        for (int i = 0; i < len; i++) {
            if (s.charAt(i) > 0x7f) {
                return false;
            }
        }
        return true;
    }

    private static byte[] getBuf(String s) {
        if (s == longStr) return longBuf;
        if (s == shortStr) return shortBuf;
        byte[] buf = isPureAscii(s) ? null : s.getBytes(StandardCharsets.UTF_8);
        if (s.length() >= 16) {
            longStr = s;
            longBuf = buf;
        } else {
            shortStr = s;
            shortBuf = buf;
        }
        return buf;
    }

    public static int byteLength(String s) {
        byte[] buf = getBuf(s);
        return buf == null ? s.length() : buf.length;
    }

    public static int byteAt(int i, String s) {
        byte[] buf = getBuf(s);
        if (buf == null) {
            return (i >= 0 && i < s.length()) ? s.charAt(i) : -1;
        }
        return (i >= 0 && i < buf.length) ? (buf[i] & 0xff) : -1;
    }

    public static String byteSlice(int start, int end, String s) {
        byte[] buf = getBuf(s);
        if (buf == null) {
            int a = Math.max(0, start);
            int b = Math.min(s.length(), end);
            return b <= a ? "" : s.substring(a, b);
        }
        int a = Math.max(0, start);
        int b = Math.min(buf.length, end);
        return b <= a ? "" : new String(buf, a, b - a, StandardCharsets.UTF_8);
    }

    public static int indexOfFrom(String needle, int from, String s) {
        byte[] buf = getBuf(s);
        if (buf == null) {
            if (from < 0 || from > s.length()) return -1;
            return s.indexOf(needle, from);
        }
        if (from < 0 || from > buf.length) return -1;
        byte[] nb = needle.getBytes(StandardCharsets.UTF_8);
        if (nb.length == 0) return from;
        int limit = buf.length - nb.length;
        outer:
        for (int i = from; i <= limit; i++) {
            for (int j = 0; j < nb.length; j++) {
                if (buf[i + j] != nb[j]) continue outer;
            }
            return i;
        }
        return -1;
    }

    public static String normalizeWs(String s) {
        int len = s.length();
        int first = -1;
        for (int i = 0; i < len; i++) {
            char c = s.charAt(i);
            if (c == '\r' || c == '\n' || c == '\t' || c == '\u000b' || c == '\f') {
                first = i;
                break;
            }
        }
        if (first < 0) return s;
        char[] out = s.toCharArray();
        for (int i = first; i < len; i++) {
            char c = out[i];
            if (c == '\r' || c == '\n' || c == '\t' || c == '\u000b' || c == '\f') {
                out[i] = ' ';
            }
        }
        return new String(out);
    }

    public static String joinStrings(Object[] parts) {
        if (parts.length == 0) return "";
        if (parts.length == 1) return String.valueOf(parts[0]);
        int total = 0;
        for (Object p : parts) {
            total += ((String) p).length();
        }
        StringBuilder sb = new StringBuilder(total);
        for (Object p : parts) {
            sb.append((String) p);
        }
        return sb.toString();
    }

    public static double parseFloatRaw(String s) {
        return Double.parseDouble(s);
    }

    public static String formatPhpFloat(double n) {
        if (Double.isNaN(n)) return "NAN";
        if (Double.isInfinite(n)) return n > 0 ? "INF" : "-INF";
        if (n == 0.0) return "0.0";
        double abs = Math.abs(n);
        if (abs < 1e-4 || abs >= 1e14) {
            String raw = Double.toString(n).toUpperCase();
            int eIdx = raw.indexOf('E');
            if (eIdx < 0) {
                BigDecimal bd = BigDecimal.valueOf(n);
                int scale = bd.scale();
                int prec = bd.precision();
                int exp = prec - scale - 1;
                String unscaled = bd.unscaledValue().abs().toString();
                while (unscaled.length() > 1 && unscaled.endsWith("0")) {
                    unscaled = unscaled.substring(0, unscaled.length() - 1);
                }
                String sign = n < 0 ? "-" : "";
                String mant = unscaled.length() == 1
                    ? unscaled + ".0"
                    : unscaled.charAt(0) + "." + unscaled.substring(1);
                String expSign = exp >= 0 ? "+" : "-";
                return sign + mant + "E" + expSign + Math.abs(exp);
            }
            String mant = raw.substring(0, eIdx);
            String expPart = raw.substring(eIdx + 1);
            if (!mant.contains(".")) mant = mant + ".0";
            char sign = expPart.charAt(0);
            String digits = (sign == '+' || sign == '-') ? expPart.substring(1) : expPart;
            char outSign = (sign == '-') ? '-' : '+';
            int start = 0;
            while (start < digits.length() - 1 && digits.charAt(start) == '0') start++;
            return mant + "E" + outSign + digits.substring(start);
        }
        String plain = BigDecimal.valueOf(n).stripTrailingZeros().toPlainString();
        return plain.contains(".") ? plain : plain + ".0";
    }

    public static int parseInt64(String s) {
        try {
            return (int) Long.parseLong(s);
        } catch (NumberFormatException e) {
            return (int) Double.parseDouble(s);
        }
    }

    public static boolean isInt64String(String s) {
        if (s == null || s.isEmpty()) return false;
        int start = s.charAt(0) == '-' ? 1 : 0;
        if (start == s.length()) return false;
        for (int i = start; i < s.length(); i++) {
            char c = s.charAt(i);
            if (c < '0' || c > '9') return false;
        }
        try {
            Long.parseLong(s);
            return true;
        } catch (NumberFormatException e) {
            return false;
        }
    }

    public static String byteToCharStr(int b) {
        return String.valueOf((char) (b & 0xff));
    }
}

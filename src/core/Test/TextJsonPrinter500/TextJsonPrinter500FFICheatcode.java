package ffi.Test.TextJsonPrinter500;

import java.nio.charset.StandardCharsets;
import java.util.Arrays;
import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class TextJsonPrinter500FFICheatcodeFfi {
    private TextJsonPrinter500FFICheatcodeFfi() {}

    private static final byte[] P_ID = "{\"id\":".getBytes(StandardCharsets.US_ASCII);
    private static final byte[] P_NAME = ",\"name\":".getBytes(StandardCharsets.US_ASCII);
    private static final byte[] P_ACTIVE = ",\"active\":".getBytes(StandardCharsets.US_ASCII);
    private static final byte[] P_TRUE = "true".getBytes(StandardCharsets.US_ASCII);
    private static final byte[] P_FALSE = "false".getBytes(StandardCharsets.US_ASCII);
    private static final byte[] P_TAGS = ",\"tags\":[".getBytes(StandardCharsets.US_ASCII);
    private static final byte[] P_NULL = "null".getBytes(StandardCharsets.US_ASCII);
    private static final byte[] P_STD = "std".getBytes(StandardCharsets.US_ASCII);
    private static final byte[] P_END = "]}".getBytes(StandardCharsets.US_ASCII);

    private static final class ByteBuf {
        byte[] data;
        int len;

        ByteBuf(int cap) {
            this.data = new byte[cap];
            this.len = 0;
        }

        void ensure(int extra) {
            int need = len + extra;
            if (need > data.length) {
                int nextCap = data.length * 2;
                if (nextCap < need) {
                    nextCap = need;
                }
                data = Arrays.copyOf(data, nextCap);
            }
        }

        void pushByte(byte b) {
            ensure(1);
            data[len++] = b;
        }

        void pushBytes(byte[] src) {
            int slen = src.length;
            ensure(slen);
            System.arraycopy(src, 0, data, len, slen);
            len += slen;
        }

        void pushInt(int v) {
            ensure(12);
            if (v == 0) {
                data[len++] = '0';
                return;
            }
            if (v < 0) {
                data[len++] = '-';
                v = -v;
            }
            int start = len;
            while (v > 0) {
                data[len++] = (byte) ('0' + (v % 10));
                v /= 10;
            }
            int l = start;
            int r = len - 1;
            while (l < r) {
                byte tmp = data[l];
                data[l] = data[r];
                data[r] = tmp;
                l++;
                r--;
            }
        }

        void pushEsc(byte[] s) {
            ensure(s.length * 2 + 2);
            data[len++] = '"';
            for (int i = 0, slen = s.length; i < slen; i++) {
                byte b = s[i];
                if (b == '"') {
                    data[len++] = '\\';
                    data[len++] = '"';
                } else if (b == '\\') {
                    data[len++] = '\\';
                    data[len++] = '\\';
                } else if (b == '\n') {
                    data[len++] = '\\';
                    data[len++] = 'n';
                } else {
                    data[len++] = b;
                }
            }
            data[len++] = '"';
        }
    }

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final byte[][] names = new byte[n][];
        for (int i = 0; i < n; i++) {
            String s = (i % 7 == 0) ? ("item_" + i + "\\\"ok") : ("item_" + i);
            names[i] = s.getBytes(StandardCharsets.US_ASCII);
        }
        return arg -> {
            int count = ((Integer) arg).intValue();
            int k = Math.min(Math.max(0, count), n);
            ByteBuf buf = new ByteBuf(Math.max(16384, k * 96));
            buf.pushByte((byte) '[');
            for (int i = 0; i < k; i++) {
                if (i > 0) {
                    buf.pushByte((byte) ',');
                }
                buf.pushBytes(P_ID);
                buf.pushInt(i);
                buf.pushBytes(P_NAME);
                buf.pushEsc(names[i]);
                buf.pushBytes(P_ACTIVE);
                buf.pushBytes((i % 2 == 0) ? P_TRUE : P_FALSE);
                buf.pushBytes(P_TAGS);
                buf.pushInt(i % 5);
                buf.pushByte((byte) ',');
                buf.pushInt((i * 3) % 11);
                buf.pushByte((byte) ',');
                if (i % 4 == 0) {
                    buf.pushBytes(P_NULL);
                } else {
                    buf.pushEsc(P_STD);
                }
                buf.pushBytes(P_END);
            }
            buf.pushByte((byte) ']');
            long h = 0L;
            byte[] data = buf.data;
            int totalLen = buf.len;
            for (int i = 0; i < totalLen; i++) {
                h = (h * 31L + (data[i] & 0xFF)) % 1_000_003L;
            }
            return (int) (((long) totalLen * 17L + h) % 1_000_003L);
        };
    }
}

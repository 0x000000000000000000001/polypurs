package ffi.Test.TextMarkdownRender200;

import java.nio.charset.StandardCharsets;
import java.util.Arrays;
import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class TextMarkdownRender200FFICheatcodeFfi {
    private TextMarkdownRender200FFICheatcodeFfi() {}

    private static final byte[] CODE_OPEN = "<code>".getBytes(StandardCharsets.US_ASCII);
    private static final byte[] CODE_CLOSE = "</code>".getBytes(StandardCharsets.US_ASCII);
    private static final byte[] STRONG_OPEN = "<strong>".getBytes(StandardCharsets.US_ASCII);
    private static final byte[] STRONG_CLOSE = "</strong>".getBytes(StandardCharsets.US_ASCII);
    private static final byte[] H3_OPEN = "<h3>".getBytes(StandardCharsets.US_ASCII);
    private static final byte[] H3_CLOSE = "</h3>".getBytes(StandardCharsets.US_ASCII);
    private static final byte[] H2_OPEN = "<h2>".getBytes(StandardCharsets.US_ASCII);
    private static final byte[] H2_CLOSE = "</h2>".getBytes(StandardCharsets.US_ASCII);
    private static final byte[] H1_OPEN = "<h1>".getBytes(StandardCharsets.US_ASCII);
    private static final byte[] H1_CLOSE = "</h1>".getBytes(StandardCharsets.US_ASCII);
    private static final byte[] LI_OPEN = "<li>".getBytes(StandardCharsets.US_ASCII);
    private static final byte[] LI_CLOSE = "</li>".getBytes(StandardCharsets.US_ASCII);
    private static final byte[] P_OPEN = "<p>".getBytes(StandardCharsets.US_ASCII);
    private static final byte[] P_CLOSE = "</p>".getBytes(StandardCharsets.US_ASCII);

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
                int cap = Math.max(data.length * 2, need);
                data = Arrays.copyOf(data, cap);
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

        void pushSlice(byte[] src, int off, int slen) {
            if (slen <= 0) {
                return;
            }
            ensure(slen);
            System.arraycopy(src, off, data, len, slen);
            len += slen;
        }
    }

    private static byte[] mkDocBytes(int n) {
        StringBuilder out = new StringBuilder(n * 48);
        for (int i = 0; i < n; i++) {
            if (i > 0) {
                out.append('\n');
            }
            switch (i % 5) {
                case 0 -> out.append("# Section ").append(i).append(" with `code_").append(i).append('`');
                case 1 -> out.append("## Sub **bold").append(i).append("** item");
                case 2 -> out.append("- bullet `k").append(i).append("` and **val").append(i).append("**");
                case 3 -> out.append("### Note ").append(i);
                default -> out.append("Plain text line ").append(i).append(" with `inline` and **emphasis** end.");
            }
        }
        return out.toString().getBytes(StandardCharsets.US_ASCII);
    }

    private static void renderInlines(ByteBuf buf, byte[] bytes, int start, int end) {
        int i = start;
        while (i < end) {
            byte b = bytes[i];
            if (b == '`') {
                int e = i + 1;
                while (e < end && bytes[e] != '`') {
                    e++;
                }
                buf.pushBytes(CODE_OPEN);
                buf.pushSlice(bytes, i + 1, e - (i + 1));
                buf.pushBytes(CODE_CLOSE);
                i = e + 1;
            } else if (b == '*' && i + 1 < end && bytes[i + 1] == '*') {
                int e = i + 2;
                while (e < end && bytes[e] != '*') {
                    e++;
                }
                buf.pushBytes(STRONG_OPEN);
                buf.pushSlice(bytes, i + 2, e - (i + 2));
                buf.pushBytes(STRONG_CLOSE);
                i = e + 2;
            } else {
                buf.pushByte(b);
                i++;
            }
        }
    }

    public static Function<Object, Object> makeAction(int size) {
        final byte[] bytes = mkDocBytes(Math.max(0, size));
        return arg -> {
            int maxLines = Math.max(0, ((Integer) arg).intValue());
            int n = bytes.length;
            ByteBuf buf = new ByteBuf(Math.max(16384, maxLines * 80));
            int p = 0;
            int lines = 0;
            while (p < n && lines < maxLines) {
                int ls = p;
                while (p < n && bytes[p] != '\n') {
                    p++;
                }
                int len = p - ls;
                if (lines > 0) {
                    buf.pushByte((byte) '\n');
                }
                lines++;
                if (len >= 3 && bytes[ls] == '#' && bytes[ls + 1] == '#' && bytes[ls + 2] == '#') {
                    buf.pushBytes(H3_OPEN);
                    if (len > 4) {
                        renderInlines(buf, bytes, ls + 4, p);
                    }
                    buf.pushBytes(H3_CLOSE);
                } else if (len >= 2 && bytes[ls] == '#' && bytes[ls + 1] == '#') {
                    buf.pushBytes(H2_OPEN);
                    if (len > 3) {
                        renderInlines(buf, bytes, ls + 3, p);
                    }
                    buf.pushBytes(H2_CLOSE);
                } else if (len >= 1 && bytes[ls] == '#') {
                    buf.pushBytes(H1_OPEN);
                    if (len > 2) {
                        renderInlines(buf, bytes, ls + 2, p);
                    }
                    buf.pushBytes(H1_CLOSE);
                } else if (len >= 2 && bytes[ls] == '-' && bytes[ls + 1] == ' ') {
                    buf.pushBytes(LI_OPEN);
                    renderInlines(buf, bytes, ls + 2, p);
                    buf.pushBytes(LI_CLOSE);
                } else {
                    buf.pushBytes(P_OPEN);
                    renderInlines(buf, bytes, ls, p);
                    buf.pushBytes(P_CLOSE);
                }
                if (p < n && bytes[p] == '\n') {
                    p++;
                }
            }
            long h = 0L;
            byte[] data = buf.data;
            int totalLen = buf.len;
            for (int i = 0; i < totalLen; i++) {
                h = (h * 31L + (data[i] & 0xFF)) % 1_000_003L;
            }
            return (int) (((long) totalLen * 13L + h) % 1_000_003L);
        };
    }
}

package ffi.Test.TextCsvReport500;

import java.nio.charset.StandardCharsets;
import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class TextCsvReport500FFICheatcodeFfi {
    private TextCsvReport500FFICheatcodeFfi() {}

    private static final byte[][] SORTED_CATS = {
        "books".getBytes(StandardCharsets.US_ASCII),
        "food".getBytes(StandardCharsets.US_ASCII),
        "games".getBytes(StandardCharsets.US_ASCII),
        "home".getBytes(StandardCharsets.US_ASCII),
        "music".getBytes(StandardCharsets.US_ASCII),
        "sport".getBytes(StandardCharsets.US_ASCII),
        "tech".getBytes(StandardCharsets.US_ASCII),
        "tools".getBytes(StandardCharsets.US_ASCII)
    };

    private static byte[] mkCsvBytes(int n) {
        String[] cats = {"books", "food", "tech", "home", "music", "games", "tools", "sport"};
        StringBuilder out = new StringBuilder(n * 40);
        for (int i = 0; i < n; i++) {
            if (i > 0) {
                out.append('\n');
            }
            int qty = 1 + (i * 3) % 9;
            int price = 100 + (i * 47 + 19) % 900;
            out.append(i).append(',').append(cats[i % 8]).append(',').append(qty).append(',').append(price);
            if (i % 5 == 0) {
                out.append(",\"item, ").append(i).append('"');
            } else {
                out.append(",item_").append(i);
            }
        }
        return out.toString().getBytes(StandardCharsets.US_ASCII);
    }

    private static boolean sliceEquals(byte[] buf, int start, int len, byte[] target) {
        if (len != target.length) {
            return false;
        }
        for (int i = 0; i < len; i++) {
            if (buf[start + i] != target[i]) {
                return false;
            }
        }
        return true;
    }

    public static Function<Object, Object> makeAction(int size) {
        final byte[] bytes = mkCsvBytes(Math.max(0, size));
        return arg -> {
            int maxLines = Math.max(0, ((Integer) arg).intValue());
            long[] cnt = new long[8];
            long[] tot = new long[8];
            long[] mx = new long[8];
            int n = bytes.length;
            int p = 0;
            int lines = 0;

            while (p < n && lines < maxLines) {
                lines++;
                // field 0: id
                while (p < n && bytes[p] != ',' && bytes[p] != '\n') {
                    p++;
                }
                if (p < n && bytes[p] == ',') {
                    p++;
                }
                // field 1: cat
                int cs = p;
                while (p < n && bytes[p] != ',' && bytes[p] != '\n') {
                    p++;
                }
                int clen = p - cs;
                if (p < n && bytes[p] == ',') {
                    p++;
                }
                // field 2: qty
                long qty = 0L;
                while (p < n) {
                    int d = bytes[p] - '0';
                    if (d < 0 || d > 9) {
                        break;
                    }
                    qty = qty * 10L + d;
                    p++;
                }
                while (p < n && bytes[p] != ',' && bytes[p] != '\n') {
                    p++;
                }
                if (p < n && bytes[p] == ',') {
                    p++;
                }
                // field 3: price
                long price = 0L;
                while (p < n) {
                    int d = bytes[p] - '0';
                    if (d < 0 || d > 9) {
                        break;
                    }
                    price = price * 10L + d;
                    p++;
                }
                while (p < n && bytes[p] != '\n') {
                    p++;
                }
                if (p < n && bytes[p] == '\n') {
                    p++;
                }
                for (int k = 0; k < 8; k++) {
                    if (sliceEquals(bytes, cs, clen, SORTED_CATS[k])) {
                        long amt = qty * price;
                        cnt[k]++;
                        tot[k] += amt;
                        if (amt > mx[k]) {
                            mx[k] = amt;
                        }
                        break;
                    }
                }
            }

            long acc = 0L;
            for (int k = 0; k < 8; k++) {
                if (cnt[k] > 0L) {
                    acc = (acc * 31L + cnt[k] * 7L + tot[k] + mx[k]) % 1_000_003L;
                }
            }
            return (int) acc;
        };
    }
}

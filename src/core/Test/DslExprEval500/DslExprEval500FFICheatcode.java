package ffi.Test.DslExprEval500;

import java.nio.charset.StandardCharsets;
import java.util.function.Function;

// Imperative native Java implementation; immutable fixtures are prepared once in makeAction.
public final class DslExprEval500FFICheatcodeFfi {
    private static final int MOD = 1_000_003;

    private DslExprEval500FFICheatcodeFfi() {}

    private static byte[][] buildPrograms(int size) {
        int n = Math.max(0, size);
        byte[][] out = new byte[n][];
        for (int i = 0; i < n; i++) {
            int a = (i * 7 + 3) % 41 + 1;
            int b = (i * 11 + 5) % 29 + 1;
            int c = (i * 13 + 2) % 19 + 1;
            String s = "let x = " + a + " * " + b + " + " + c
                + " in let y = x - " + b + " * 3 in if y ? (x + y) * " + c + " : x * 2 + " + a;
            out[i] = s.getBytes(StandardCharsets.US_ASCII);
        }
        return out;
    }

    private static final class ExprParser {
        byte[] s;
        int pos;
        final int[] envStart = new int[8];
        final int[] envLen = new int[8];
        final int[] envVal = new int[8];
        int nenv;

        int parseAndEval(byte[] src) {
            this.s = src;
            this.pos = 0;
            this.nenv = 0;
            return expr();
        }

        private void ws() {
            byte[] buf = this.s;
            int p = this.pos;
            int n = buf.length;
            while (p < n && buf[p] == ' ') {
                p++;
            }
            this.pos = p;
        }

        private boolean identEquals(int start, int len, int envIdx) {
            if (len != envLen[envIdx]) {
                return false;
            }
            byte[] buf = this.s;
            int es = envStart[envIdx];
            for (int j = 0; j < len; j++) {
                if (buf[start + j] != buf[es + j]) {
                    return false;
                }
            }
            return true;
        }

        private int atom() {
            ws();
            byte[] buf = this.s;
            int n = buf.length;
            if (pos >= n) {
                return 0;
            }
            byte c = buf[pos];
            if (c == '(') {
                pos++;
                int v = expr();
                ws();
                if (pos < n) {
                    pos++;
                }
                return v;
            }
            if (c >= '0' && c <= '9') {
                int v = 0;
                while (pos < n) {
                    byte d = buf[pos];
                    if (d < '0' || d > '9') {
                        break;
                    }
                    v = v * 10 + (d - '0');
                    pos++;
                }
                return v;
            }
            int start = pos;
            while (pos < n) {
                byte d = buf[pos];
                if ((d >= 'a' && d <= 'z') || (d >= '0' && d <= '9')) {
                    pos++;
                } else {
                    break;
                }
            }
            int len = pos - start;
            for (int i = nenv - 1; i >= 0; i--) {
                if (identEquals(start, len, i)) {
                    return envVal[i];
                }
            }
            return 0;
        }

        private int mul() {
            int lhs = atom();
            byte[] buf = this.s;
            int n = buf.length;
            while (true) {
                ws();
                if (pos < n && buf[pos] == '*') {
                    pos++;
                    int rhs = atom();
                    lhs = (int) (((long) lhs * rhs) % MOD);
                } else {
                    break;
                }
            }
            return lhs;
        }

        private int add() {
            int lhs = mul();
            byte[] buf = this.s;
            int n = buf.length;
            while (true) {
                ws();
                if (pos < n && buf[pos] == '+') {
                    pos++;
                    int rhs = mul();
                    lhs = (int) (((long) lhs + rhs) % MOD);
                } else if (pos < n && buf[pos] == '-') {
                    pos++;
                    int rhs = mul();
                    long diff = ((long) lhs - rhs + MOD) % MOD;
                    lhs = (int) (diff < 0 ? diff + MOD : diff);
                } else {
                    break;
                }
            }
            return lhs;
        }

        private int expr() {
            ws();
            byte[] buf = this.s;
            int n = buf.length;
            if (pos + 4 <= n
                && buf[pos] == 'l'
                && buf[pos + 1] == 'e'
                && buf[pos + 2] == 't'
                && buf[pos + 3] == ' ') {
                pos += 4;
                ws();
                int start = pos;
                while (pos < n) {
                    byte d = buf[pos];
                    if ((d >= 'a' && d <= 'z') || (d >= '0' && d <= '9')) {
                        pos++;
                    } else {
                        break;
                    }
                }
                int len = pos - start;
                ws();
                pos++; // '='
                int rhs = expr();
                ws();
                pos += 3; // "in "
                int saved = nenv;
                envStart[nenv] = start;
                envLen[nenv] = len;
                envVal[nenv] = rhs;
                nenv++;
                int body = expr();
                nenv = saved;
                return body;
            }
            if (pos + 3 <= n
                && buf[pos] == 'i'
                && buf[pos + 1] == 'f'
                && buf[pos + 2] == ' ') {
                pos += 3;
                int cond = expr();
                ws();
                pos++; // '?'
                int tbr = expr();
                ws();
                pos++; // ':'
                int fbr = expr();
                return cond > 0 ? tbr : fbr;
            }
            return add();
        }
    }

    public static Function<Object, Object> makeAction(int size) {
        final byte[][] progs = buildPrograms(size);
        return countObj -> {
            int count = (Integer) countObj;
            int k = Math.min(Math.max(0, count), progs.length);
            ExprParser parser = new ExprParser();
            long total = 0;
            for (int i = 0; i < k; i++) {
                total = (total * 31 + parser.parseAndEval(progs[i])) % MOD;
            }
            return (int) total;
        };
    }
}

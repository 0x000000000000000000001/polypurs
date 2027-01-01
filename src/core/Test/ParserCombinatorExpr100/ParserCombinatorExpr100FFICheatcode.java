package ffi.Test.ParserCombinatorExpr100;

import java.util.function.Function;

// Imperative native Java implementation; expression fixtures are prepared once in makeAction.
public final class ParserCombinatorExpr100FFICheatcodeFfi {
    private ParserCombinatorExpr100FFICheatcodeFfi() {}

    private static final class DirectParser {
        String s;
        int pos;
        int len;

        int parse(String input) {
            this.s = input;
            this.pos = 0;
            this.len = input.length();
            return expr();
        }

        private int atom() {
            if (s.charAt(pos) == '(') {
                pos++;
                int v = expr();
                pos++;
                return v;
            }
            int v = 0;
            while (pos < len) {
                int d = s.charAt(pos) - '0';
                if (d < 0 || d > 9) {
                    break;
                }
                v = v * 10 + d;
                pos++;
            }
            return v;
        }

        private int term() {
            int v = atom();
            while (pos < len && s.charAt(pos) == '*') {
                pos++;
                v *= atom();
            }
            return v;
        }

        private int expr() {
            int v = term();
            while (pos < len) {
                char ch = s.charAt(pos);
                if (ch == '+') {
                    pos++;
                    v += term();
                } else if (ch == '-') {
                    pos++;
                    v -= term();
                } else {
                    break;
                }
            }
            return v;
        }
    }

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final String[] exprs = new String[n];
        for (int i = 0; i < n; i++) {
            int a = (i * 7 + 3) % 40 + 1;
            int b = (i * 11 + 5) % 30 + 1;
            int c = (i * 13 + 2) % 15 + 1;
            int d = (i * 5 + 1) % 12 + 1;
            exprs[i] = "(" + a + "+" + b + ")*" + c + "-(" + d + "*" + (c + 1) + "+" + a + ")+(" + b + "+" + d + ")*3";
        }
        return arg -> {
            int count = ((Integer) arg).intValue();
            DirectParser parser = new DirectParser();
            int acc = 0;
            for (int i = 0; i < count; i++) {
                int val = parser.parse(exprs[i]);
                acc = (((acc + val + 1000003) % 1000003) + 1000003) % 1000003;
            }
            return acc;
        };
    }
}

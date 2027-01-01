package ffi.Test.TypeclassGeneric2000;

import java.util.function.Function;

// Imperative native Java implementation; fixtures are prepared once in makeAction.
public final class TypeclassGeneric2000FFICheatcodeFfi {
    private TypeclassGeneric2000FFICheatcodeFfi() {}

    private static final class Val {
        final int tag;
        final boolean b;
        final int a;
        final int c;
        final String s;

        Val(int tag, boolean b, int a, int c, String s) {
            this.tag = tag;
            this.b = b;
            this.a = a;
            this.c = c;
            this.s = s;
        }
    }

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final Val[] xs = new Val[n];
        for (int i = 0; i < n; i++) {
            int t = i % 6;
            if (t == 0) {
                xs[i] = new Val(0, false, 0, 0, "");
            } else if (t == 1) {
                xs[i] = new Val(1, (i & 1) == 0, 0, 0, "");
            } else if (t == 2) {
                xs[i] = new Val(2, false, i * 7, 0, "");
            } else if (t == 3) {
                xs[i] = new Val(3, false, 0, 0, "str_" + (i % 31));
            } else if (t == 4) {
                xs[i] = new Val(4, false, i, 0, "p_" + (i % 19));
            } else {
                xs[i] = new Val(5, false, i, i * 3, "n_" + (i % 23));
            }
        }
        return arg -> {
            int count = ((Integer) arg).intValue();
            StringBuilder sb = new StringBuilder(64);
            int acc = 0;
            for (int i = 0; i + 1 < count; i++) {
                Val x = xs[i];
                Val y = xs[i + 1];
                int c = x.tag - y.tag;
                if (c == 0) {
                    switch (x.tag) {
                        case 1 -> c = (x.b ? 1 : 0) - (y.b ? 1 : 0);
                        case 2 -> c = Integer.compare(x.a, y.a);
                        case 3 -> c = x.s.compareTo(y.s);
                        case 4 -> {
                            c = Integer.compare(x.a, y.a);
                            if (c == 0) {
                                c = x.s.compareTo(y.s);
                            }
                        }
                        case 5 -> {
                            c = Integer.compare(x.a, y.a);
                            if (c == 0) {
                                c = x.s.compareTo(y.s);
                            }
                            if (c == 0) {
                                c = Integer.compare(x.c, y.c);
                            }
                        }
                        default -> c = 0;
                    }
                }
                int eqBit = c == 0 ? 1 : 0;
                int cmpBit = c < 0 ? 2 : (c == 0 ? 3 : 5);
                int showLen = 0;
                if ((i & 3) == 0) {
                    sb.setLength(0);
                    switch (x.tag) {
                        case 0 -> showLen = 5;
                        case 1 -> showLen = x.b ? 12 : 13;
                        case 2 -> {
                            sb.append("(GInt ").append(x.a).append(')');
                            showLen = sb.length();
                        }
                        case 3 -> showLen = 9 + x.s.length();
                        case 4 -> {
                            sb.append("(GPair ").append(x.a).append(" \"").append(x.s).append("\")");
                            showLen = sb.length();
                        }
                        default -> {
                            sb.append("(GNode ").append(x.a).append(" \"").append(x.s).append("\" ").append(x.c).append(')');
                            showLen = sb.length();
                        }
                    }
                }
                acc = (acc + eqBit + cmpBit + showLen) % 1000003;
            }
            return acc;
        };
    }
}

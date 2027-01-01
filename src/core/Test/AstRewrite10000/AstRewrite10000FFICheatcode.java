package ffi.Test.AstRewrite10000;

import java.util.Arrays;
import java.util.function.Function;

// Imperative native Java implementation (flat primitive arena); fixture prepared once in makeAction.
public final class AstRewrite10000FFICheatcodeFfi {
    private AstRewrite10000FFICheatcodeFfi() {}

    private static final class Arena {
        byte[] tag;
        int[] a;
        int[] b;
        int[] c;
        int len;

        Arena(int cap) {
            int c0 = Math.max(16, cap);
            this.tag = new byte[c0];
            this.a = new int[c0];
            this.b = new int[c0];
            this.c = new int[c0];
            this.len = 0;
        }

        int reserve() {
            int id = len++;
            if (id >= tag.length) {
                int next = tag.length * 2;
                tag = Arrays.copyOf(tag, next);
                a = Arrays.copyOf(a, next);
                b = Arrays.copyOf(b, next);
                c = Arrays.copyOf(c, next);
            }
            return id;
        }

        int emit(byte t, int av, int bv, int cv) {
            int id = reserve();
            tag[id] = t;
            a[id] = av;
            b[id] = bv;
            c[id] = cv;
            return id;
        }
    }

    private static int build(int n, int seed, Arena out) {
        int id = out.reserve();
        if (n <= 1) {
            if (seed % 3 == 0) {
                out.tag[id] = 1;
                out.a[id] = seed % 31;
            } else {
                out.tag[id] = 0;
                out.a[id] = seed % 7;
            }
            out.b[id] = -1;
            out.c[id] = -1;
            return id;
        }
        if (n == 2) {
            int child = build(1, (seed + 1) % 100003, out);
            out.tag[id] = 2;
            out.a[id] = child;
            out.b[id] = -1;
            out.c[id] = -1;
            return id;
        }
        int r = seed % 4;
        if (r == 0) {
            int l = (n - 1) / 2;
            int left = build(l, (seed * 3 + 1) % 100003, out);
            int right = build(n - 1 - l, (seed * 5 + 2) % 100003, out);
            out.tag[id] = 3;
            out.a[id] = left;
            out.b[id] = right;
            out.c[id] = -1;
        } else if (r == 1) {
            int l = (n - 1) / 2;
            int left = build(l, (seed * 7 + 3) % 100003, out);
            int right = build(n - 1 - l, (seed * 11 + 4) % 100003, out);
            out.tag[id] = 4;
            out.a[id] = left;
            out.b[id] = right;
            out.c[id] = -1;
        } else if (r == 2) {
            int child = build(n - 1, (seed + 13) % 100003, out);
            out.tag[id] = 2;
            out.a[id] = child;
            out.b[id] = -1;
            out.c[id] = -1;
        } else {
            int a = (n - 1) / 3;
            int b = (n - 1 - a) / 2;
            int cond = build(a, (seed + 1) % 100003, out);
            int tr = build(b, (seed + 2) % 100003, out);
            int fr = build(n - 1 - a - b, (seed + 3) % 100003, out);
            out.tag[id] = 5;
            out.a[id] = cond;
            out.b[id] = tr;
            out.c[id] = fr;
        }
        return id;
    }

    private static int rewrite(Arena src, int id, Arena out) {
        byte t = src.tag[id];
        int sa = src.a[id];
        if (t == 0) {
            return out.emit((byte) 0, sa, -1, -1);
        }
        if (t == 1) {
            return out.emit((byte) 1, sa + 1, -1, -1);
        }
        if (t == 2) {
            int r = rewrite(src, sa, out);
            byte rt = out.tag[r];
            if (rt == 2) {
                return out.a[r];
            }
            if (rt == 0) {
                return out.emit((byte) 0, (10007 - out.a[r]) % 10007, -1, -1);
            }
            return out.emit((byte) 2, r, -1, -1);
        }
        if (t == 3) {
            int l = rewrite(src, sa, out);
            int r = rewrite(src, src.b[id], out);
            byte lt = out.tag[l];
            byte rt = out.tag[r];
            if (lt == 0 && rt == 0) {
                return out.emit((byte) 0, (out.a[l] + out.a[r]) % 10007, -1, -1);
            }
            if (rt == 0 && out.a[r] == 0) {
                return l;
            }
            if (lt == 0 && out.a[l] == 0) {
                return r;
            }
            return out.emit((byte) 3, l, r, -1);
        }
        if (t == 4) {
            int l = rewrite(src, sa, out);
            int r = rewrite(src, src.b[id], out);
            byte lt = out.tag[l];
            byte rt = out.tag[r];
            if (lt == 0 && rt == 0) {
                return out.emit((byte) 0, (out.a[l] * out.a[r]) % 10007, -1, -1);
            }
            if ((rt == 0 && out.a[r] == 0) || (lt == 0 && out.a[l] == 0)) {
                return out.emit((byte) 0, 0, -1, -1);
            }
            if (rt == 0 && out.a[r] == 1) {
                return l;
            }
            if (lt == 0 && out.a[l] == 1) {
                return r;
            }
            return out.emit((byte) 4, l, r, -1);
        }
        int c = rewrite(src, sa, out);
        if (out.tag[c] == 0) {
            return out.a[c] == 0 ? rewrite(src, src.c[id], out) : rewrite(src, src.b[id], out);
        }
        int tr = rewrite(src, src.b[id], out);
        int fr = rewrite(src, src.c[id], out);
        return out.emit((byte) 5, c, tr, fr);
    }

    private static int hash(Arena nodes, int id) {
        return switch (nodes.tag[id]) {
            case 0 -> (nodes.a[id] * 3 + 1) % 1000003;
            case 1 -> (nodes.a[id] * 5 + 2) % 1000003;
            case 2 -> (hash(nodes, nodes.a[id]) * 7 + 3) % 1000003;
            case 3 -> (hash(nodes, nodes.a[id]) * 11 + hash(nodes, nodes.b[id]) * 13 + 5) % 1000003;
            case 4 -> (hash(nodes, nodes.a[id]) * 17 + hash(nodes, nodes.b[id]) * 19 + 7) % 1000003;
            default -> (hash(nodes, nodes.a[id]) * 23 + hash(nodes, nodes.b[id]) * 29 + hash(nodes, nodes.c[id]) * 31 + 11) % 1000003;
        };
    }

    public static Function<Object, Object> makeAction(int size) {
        final Arena src = new Arena(Math.max(16, size));
        final int root = build(size, 17, src);
        return ignored -> {
            Arena out = new Arena(src.len);
            int rwRoot = rewrite(src, root, out);
            return hash(out, rwRoot);
        };
    }
}

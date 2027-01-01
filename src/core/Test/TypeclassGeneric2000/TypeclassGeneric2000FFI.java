package ffi.Test.TypeclassGeneric2000;

import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation (sealed ADT with generic Eq/Ord/Show); fixtures prepared once.
public final class TypeclassGeneric2000FFIFfi {
    private TypeclassGeneric2000FFIFfi() {}

    private sealed interface GVal extends Comparable<GVal> permits GNull, GBool, GInt, GStr, GPair, GNode {
        int tag();
        String show();

        @Override
        default int compareTo(GVal other) {
            int dt = Integer.compare(this.tag(), other.tag());
            if (dt != 0) {
                return dt;
            }
            if (this instanceof GNull) {
                return 0;
            }
            if (this instanceof GBool b) {
                return Boolean.compare(b.v(), ((GBool) other).v());
            }
            if (this instanceof GInt x) {
                return Integer.compare(x.v(), ((GInt) other).v());
            }
            if (this instanceof GStr s) {
                return s.v().compareTo(((GStr) other).v());
            }
            if (this instanceof GPair p) {
                GPair q = (GPair) other;
                int c = Integer.compare(p.a(), q.a());
                return c != 0 ? c : p.s().compareTo(q.s());
            }
            GNode n1 = (GNode) this;
            GNode n2 = (GNode) other;
            int c1 = Integer.compare(n1.a(), n2.a());
            if (c1 != 0) {
                return c1;
            }
            int c2 = n1.s().compareTo(n2.s());
            return c2 != 0 ? c2 : Integer.compare(n1.c(), n2.c());
        }
    }

    private record GNull() implements GVal {
        @Override public int tag() { return 0; }
        @Override public String show() { return "GNull"; }
    }

    private record GBool(boolean v) implements GVal {
        @Override public int tag() { return 1; }
        @Override public String show() { return "(GBool " + v + ")"; }
    }

    private record GInt(int v) implements GVal {
        @Override public int tag() { return 2; }
        @Override public String show() { return "(GInt " + v + ")"; }
    }

    private record GStr(String v) implements GVal {
        @Override public int tag() { return 3; }
        @Override public String show() { return "(GStr \"" + v + "\")"; }
    }

    private record GPair(int a, String s) implements GVal {
        @Override public int tag() { return 4; }
        @Override public String show() { return "(GPair " + a + " \"" + s + "\")"; }
    }

    private record GNode(int a, String s, int c) implements GVal {
        @Override public int tag() { return 5; }
        @Override public String show() { return "(GNode " + a + " \"" + s + "\" " + c + ")"; }
    }

    private static GVal mkVal(int i) {
        return switch (i % 6) {
            case 0 -> new GNull();
            case 1 -> new GBool((i % 2) == 0);
            case 2 -> new GInt(i * 7);
            case 3 -> new GStr("str_" + (i % 31));
            case 4 -> new GPair(i, "p_" + (i % 19));
            default -> new GNode(i, "n_" + (i % 23), i * 3);
        };
    }

    public static Function<Object, Object> makeAction(int size) {
        final List<GVal> xs = IntStream.range(0, Math.max(0, size))
            .mapToObj(TypeclassGeneric2000FFIFfi::mkVal)
            .toList();
        return arg -> {
            int count = ((Integer) arg).intValue();
            int acc = 0;
            for (int i = 0; i + 1 < count; i++) {
                GVal a = xs.get(i);
                GVal b = xs.get(i + 1);
                int eqBit = a.equals(b) ? 1 : 0;
                int cmp = a.compareTo(b);
                int cmpBit = cmp < 0 ? 2 : (cmp == 0 ? 3 : 5);
                int showLen = (i % 4 == 0) ? a.show().length() : 0;
                acc = (acc + eqBit + cmpBit + showLen) % 1000003;
            }
            return acc;
        };
    }
}

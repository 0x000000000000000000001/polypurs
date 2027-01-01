package ffi.Test.PureListCons100000;

import java.util.function.Function;

public final class PureListCons100000FFICheatcodeFfi {
    private PureListCons100000FFICheatcodeFfi() {}

    private static final class Node {
        final int head;
        final Node tail;

        Node(int head, Node tail) {
            this.head = head;
            this.tail = tail;
        }
    }

    public static Function<Object, Object> makeAction(int size) {
        return countObj -> {
            int count = Math.max(0, ((Number) countObj).intValue());
            Node list = null;
            for (int n = count; n > 0; n--) {
                list = new Node((n % 1000) + 1, list);
            }
            int total = 0;
            int idx = 0;
            for (Node cur = list; cur != null; cur = cur.tail) {
                total += (1 + (idx & 1)) * cur.head;
                idx++;
            }
            return total;
        };
    }
}

package ffi.Test.GraphWordLadderBfs;

import java.util.ArrayList;
import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class GraphWordLadderBfsFFIFfi {
    private static final long MOD = 1_000_003L;
    private static final char[] ALPHABET = {'a', 'b', 'c', 'd'};

    private GraphWordLadderBfsFFIFfi() {}

    private sealed interface RBMap permits RBLeaf, RBNode {}

    private record RBLeaf() implements RBMap {}

    private record RBNode(boolean red, RBMap left, String key, int val, RBMap right) implements RBMap {}

    private static final RBMap LEAF = new RBLeaf();

    private static RBMap balance(boolean red, RBMap l, String k, int v, RBMap r) {
        if (!red) {
            if (l instanceof RBNode ln && ln.red()) {
                if (ln.left() instanceof RBNode ll && ll.red()) {
                    return new RBNode(
                        true,
                        new RBNode(false, ll.left(), ll.key(), ll.val(), ll.right()),
                        ln.key(),
                        ln.val(),
                        new RBNode(false, ln.right(), k, v, r)
                    );
                }
                if (ln.right() instanceof RBNode lr && lr.red()) {
                    return new RBNode(
                        true,
                        new RBNode(false, ln.left(), ln.key(), ln.val(), lr.left()),
                        lr.key(),
                        lr.val(),
                        new RBNode(false, lr.right(), k, v, r)
                    );
                }
            }
            if (r instanceof RBNode rn && rn.red()) {
                if (rn.left() instanceof RBNode rl && rl.red()) {
                    return new RBNode(
                        true,
                        new RBNode(false, l, k, v, rl.left()),
                        rl.key(),
                        rl.val(),
                        new RBNode(false, rl.right(), rn.key(), rn.val(), rn.right())
                    );
                }
                if (rn.right() instanceof RBNode rr && rr.red()) {
                    return new RBNode(
                        true,
                        new RBNode(false, l, k, v, rn.left()),
                        rn.key(),
                        rn.val(),
                        new RBNode(false, rr.left(), rr.key(), rr.val(), rr.right())
                    );
                }
            }
        }
        return new RBNode(red, l, k, v, r);
    }

    private static RBMap ins(RBMap t, String k, int v) {
        if (t instanceof RBNode n) {
            int cmp = k.compareTo(n.key());
            if (cmp < 0) {
                return balance(n.red(), ins(n.left(), k, v), n.key(), n.val(), n.right());
            }
            if (cmp > 0) {
                return balance(n.red(), n.left(), n.key(), n.val(), ins(n.right(), k, v));
            }
            return new RBNode(n.red(), n.left(), k, v, n.right());
        }
        return new RBNode(true, LEAF, k, v, LEAF);
    }

    private static RBMap mapInsert(RBMap t, String k, int v) {
        RBMap res = ins(t, k, v);
        if (res instanceof RBNode n) {
            return new RBNode(false, n.left(), n.key(), n.val(), n.right());
        }
        return res;
    }

    private static boolean mapMember(RBMap t, String k) {
        RBMap cur = t;
        while (cur instanceof RBNode n) {
            int cmp = k.compareTo(n.key());
            if (cmp < 0) {
                cur = n.left();
            } else if (cmp > 0) {
                cur = n.right();
            } else {
                return true;
            }
        }
        return false;
    }

    private static long mapFoldChecksum(RBMap t, long acc) {
        if (!(t instanceof RBNode n)) {
            return acc;
        }
        long a1 = mapFoldChecksum(n.left(), acc);
        long a2 = Math.floorMod(a1 * 31L + n.val() + 1L, MOD);
        return mapFoldChecksum(n.right(), a2);
    }

    private record QueueItem(String word, int dist) {}

    private sealed interface FList permits FNil, FCons {}

    private record FNil() implements FList {}

    private record FCons(QueueItem head, FList tail) implements FList {}

    private static final FList NIL = new FNil();

    private static FList reverseList(FList list) {
        FList acc = NIL;
        FList cur = list;
        while (cur instanceof FCons c) {
            acc = new FCons(c.head(), acc);
            cur = c.tail();
        }
        return acc;
    }

    private static List<String> buildVocab() {
        return IntStream.range(0, 256)
            .filter(i -> Math.floorMod(i * 7 + 3, 10) < 7 || i == 0 || i == 255)
            .mapToObj(i -> new String(new char[] {
                ALPHABET[Math.floorMod(i / 64, 4)],
                ALPHABET[Math.floorMod(i / 16, 4)],
                ALPHABET[Math.floorMod(i / 4, 4)],
                ALPHABET[Math.floorMod(i, 4)]
            }))
            .toList();
    }

    private static List<String> neighbors(RBMap dict, String word) {
        List<String> out = new ArrayList<>();
        char[] base = word.toCharArray();
        for (int pos = 0; pos < 4; pos++) {
            char orig = base[pos];
            for (char ch : ALPHABET) {
                if (ch == orig) {
                    continue;
                }
                char[] cand = base.clone();
                cand[pos] = ch;
                String s = new String(cand);
                if (mapMember(dict, s)) {
                    out.add(s);
                }
            }
        }
        return List.copyOf(out);
    }

    private static RBMap bfs(RBMap dict, String start) {
        FList front = new FCons(new QueueItem(start, 0), NIL);
        FList back = NIL;
        RBMap dists = mapInsert(LEAF, start, 0);
        while (true) {
            if (!(front instanceof FCons f)) {
                if (!(back instanceof FCons)) {
                    return dists;
                }
                front = reverseList(back);
                back = NIL;
                continue;
            }
            QueueItem item = f.head();
            front = f.tail();
            int nextD = item.dist() + 1;
            for (String nb : neighbors(dict, item.word())) {
                if (!mapMember(dists, nb)) {
                    dists = mapInsert(dists, nb, nextD);
                    back = new FCons(new QueueItem(nb, nextD), back);
                }
            }
        }
    }

    private static int run(List<String> vocab, int count) {
        int nw = count > 0 ? Math.min(count, vocab.size()) : vocab.size();
        RBMap dict = LEAF;
        for (int i = 0; i < nw; i++) {
            dict = mapInsert(dict, vocab.get(i), 1);
        }
        RBMap dists = bfs(dict, "aaaa");
        return (int) mapFoldChecksum(dists, 0L);
    }

    public static Function<Object, Object> makeAction(int size) {
        final List<String> vocab = buildVocab();
        return countObj -> {
            int count = (Integer) countObj;
            return run(vocab, count);
        };
    }
}

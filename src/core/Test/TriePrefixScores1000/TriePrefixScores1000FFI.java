package ffi.Test.TriePrefixScores1000;

import java.util.List;
import java.util.function.Function;
import java.util.stream.IntStream;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class TriePrefixScores1000FFIFfi {
    private static final long MOD = 1_000_003L;

    private TriePrefixScores1000FFIFfi() {}

    private record TrieNode(int count, TrieNode[] children) {}

    private static TrieNode emptyNode() {
        return new TrieNode(0, new TrieNode[8]);
    }

    private static TrieNode insertWord(TrieNode node, byte[] word, int pos) {
        if (pos >= word.length) {
            return node;
        }
        int idx = word[pos] & 0xff;
        TrieNode existing = node.children()[idx];
        TrieNode bumped = (existing != null)
            ? new TrieNode(existing.count() + 1, existing.children())
            : new TrieNode(1, new TrieNode[8]);
        TrieNode updatedChild = insertWord(bumped, word, pos + 1);
        TrieNode[] nextChildren = node.children().clone();
        nextChildren[idx] = updatedChild;
        return new TrieNode(node.count(), nextChildren);
    }

    private static long scoreWord(TrieNode node, byte[] word, int pos, long acc) {
        if (pos >= word.length) {
            return acc;
        }
        TrieNode nxt = node.children()[word[pos] & 0xff];
        if (nxt == null) {
            return acc;
        }
        return scoreWord(nxt, word, pos + 1, acc + nxt.count());
    }

    private static List<byte[]> buildWords(int n) {
        return IntStream.range(0, n)
            .mapToObj(i -> {
                int len = 4 + (i % 5);
                byte[] w = new byte[len];
                for (int j = 0; j < len; j++) {
                    w[j] = (byte) ((i * (j + 3) + j * 5 + 1) % 8);
                }
                return w;
            })
            .toList();
    }

    private static int run(List<byte[]> words, int count) {
        int k = Math.min(Math.max(0, count), words.size());
        TrieNode root = emptyNode();
        for (int i = 0; i < k; i++) {
            root = insertWord(root, words.get(i), 0);
        }
        long acc = 0L;
        for (int i = 0; i < k; i++) {
            long s = scoreWord(root, words.get(i), 0, 0L);
            acc = Math.floorMod(acc * 7L + s, MOD);
        }
        return (int) acc;
    }

    public static Function<Object, Object> makeAction(int size) {
        final List<byte[]> words = buildWords(Math.max(0, size));
        return countObj -> {
            int count = (Integer) countObj;
            return run(words, count);
        };
    }
}

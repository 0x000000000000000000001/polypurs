package ffi.Test.BitsBloomFilter5000;

import java.util.function.Function;

// FP-style native Java implementation; immutable fixtures are prepared once in makeAction.
public final class BitsBloomFilter5000FFIFfi {
    private BitsBloomFilter5000FFIFfi() {}

    // Persistent 2-level immutable 16384-bit array: 32 blocks x 32 16-bit words = 1024 words.
    private record PersistentBits(short[][] blocks) {
        static PersistentBits empty() {
            short[] zeroBlock = new short[32];
            short[][] blocks = new short[32][];
            for (int i = 0; i < 32; i++) {
                blocks[i] = zeroBlock;
            }
            return new PersistentBits(blocks);
        }

        PersistentBits setBit(int pos) {
            int wIdx = pos >>> 4;
            int mask = 1 << (pos & 15);
            int bi = wIdx >>> 5;
            int wi = wIdx & 31;
            int cur = blocks[bi][wi] & 0xffff;
            if ((cur & mask) != 0) {
                return this;
            }
            short[] newBlock = blocks[bi].clone();
            newBlock[wi] = (short) (cur | mask);
            short[][] newBlocks = blocks.clone();
            newBlocks[bi] = newBlock;
            return new PersistentBits(newBlocks);
        }

        boolean getBit(int pos) {
            int wIdx = pos >>> 4;
            int mask = 1 << (pos & 15);
            return ((blocks[wIdx >>> 5][wIdx & 31] & 0xffff) & mask) != 0;
        }
    }

    private static int h1(int x) {
        return ((x * 26543 + 17) ^ (x >>> 4)) & 16383;
    }

    private static int h2(int x) {
        return ((x * 15973 + 97) ^ (x >>> 6)) & 16383;
    }

    private static int h3(int x) {
        return ((x * 31337 + 53) ^ (x >>> 3)) & 16383;
    }

    private static int run(int n) {
        int count = Math.max(0, n);
        PersistentBits bits = PersistentBits.empty();
        for (int i = 0; i < count; i++) {
            int key = i * 2;
            bits = bits.setBit(h1(key)).setBit(h2(key)).setBit(h3(key));
        }
        int hits = 0;
        int limit = count * 2;
        for (int i = 0; i < limit; i++) {
            if (bits.getBit(h1(i)) && bits.getBit(h2(i)) && bits.getBit(h3(i))) {
                hits++;
            }
        }
        return hits;
    }

    public static Function<Object, Object> makeAction(int size) {
        return countObj -> {
            int count = (Integer) countObj;
            return run(count);
        };
    }
}

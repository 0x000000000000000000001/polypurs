package ffi.Test.CryptoSha3256;

import java.util.function.Function;

// FP-style native Java SHA3-256 (NIST FIPS 202) over an immutable 25-lane state; fixture prepared once in makeAction.
public final class CryptoSha3256FFIFfi {
    private CryptoSha3256FFIFfi() {}

    private static final long[] RC = {
        0x0000000000000001L, 0x0000000000008082L, 0x800000000000808AL, 0x8000000080008000L,
        0x000000000000808BL, 0x0000000080000001L, 0x8000000080008081L, 0x8000000000008009L,
        0x000000000000008AL, 0x0000000000000088L, 0x0000000080008009L, 0x000000008000000AL,
        0x000000008000808BL, 0x800000000000008BL, 0x8000000000008089L, 0x8000000000008003L,
        0x8000000000008002L, 0x8000000000000080L, 0x000000000000800AL, 0x800000008000000AL,
        0x8000000080008081L, 0x8000000000008080L, 0x0000000080000001L, 0x8000000080008008L
    };

    private record State25(
        long l00, long l10, long l20, long l30, long l40,
        long l01, long l11, long l21, long l31, long l41,
        long l02, long l12, long l22, long l32, long l42,
        long l03, long l13, long l23, long l33, long l43,
        long l04, long l14, long l24, long l34, long l44
    ) {}

    private static final State25 ZERO_STATE = new State25(
        0L, 0L, 0L, 0L, 0L,
        0L, 0L, 0L, 0L, 0L,
        0L, 0L, 0L, 0L, 0L,
        0L, 0L, 0L, 0L, 0L,
        0L, 0L, 0L, 0L, 0L
    );

    private static State25 keccakRound(State25 s, long rc) {
        long c0 = s.l00() ^ s.l01() ^ s.l02() ^ s.l03() ^ s.l04();
        long c1 = s.l10() ^ s.l11() ^ s.l12() ^ s.l13() ^ s.l14();
        long c2 = s.l20() ^ s.l21() ^ s.l22() ^ s.l23() ^ s.l24();
        long c3 = s.l30() ^ s.l31() ^ s.l32() ^ s.l33() ^ s.l34();
        long c4 = s.l40() ^ s.l41() ^ s.l42() ^ s.l43() ^ s.l44();

        long d0 = c4 ^ Long.rotateLeft(c1, 1);
        long d1 = c0 ^ Long.rotateLeft(c2, 1);
        long d2 = c1 ^ Long.rotateLeft(c3, 1);
        long d3 = c2 ^ Long.rotateLeft(c4, 1);
        long d4 = c3 ^ Long.rotateLeft(c0, 1);

        long t00 = s.l00() ^ d0, t10 = s.l10() ^ d1, t20 = s.l20() ^ d2, t30 = s.l30() ^ d3, t40 = s.l40() ^ d4;
        long t01 = s.l01() ^ d0, t11 = s.l11() ^ d1, t21 = s.l21() ^ d2, t31 = s.l31() ^ d3, t41 = s.l41() ^ d4;
        long t02 = s.l02() ^ d0, t12 = s.l12() ^ d1, t22 = s.l22() ^ d2, t32 = s.l32() ^ d3, t42 = s.l42() ^ d4;
        long t03 = s.l03() ^ d0, t13 = s.l13() ^ d1, t23 = s.l23() ^ d2, t33 = s.l33() ^ d3, t43 = s.l43() ^ d4;
        long t04 = s.l04() ^ d0, t14 = s.l14() ^ d1, t24 = s.l24() ^ d2, t34 = s.l34() ^ d3, t44 = s.l44() ^ d4;

        long b00 = t00;
        long b10 = Long.rotateLeft(t11, 44);
        long b20 = Long.rotateLeft(t22, 43);
        long b30 = Long.rotateLeft(t33, 21);
        long b40 = Long.rotateLeft(t44, 14);

        long b01 = Long.rotateLeft(t30, 28);
        long b11 = Long.rotateLeft(t41, 20);
        long b21 = Long.rotateLeft(t02, 3);
        long b31 = Long.rotateLeft(t13, 45);
        long b41 = Long.rotateLeft(t24, 61);

        long b02 = Long.rotateLeft(t10, 1);
        long b12 = Long.rotateLeft(t21, 6);
        long b22 = Long.rotateLeft(t32, 25);
        long b32 = Long.rotateLeft(t43, 8);
        long b42 = Long.rotateLeft(t04, 18);

        long b03 = Long.rotateLeft(t40, 27);
        long b13 = Long.rotateLeft(t01, 36);
        long b23 = Long.rotateLeft(t12, 10);
        long b33 = Long.rotateLeft(t23, 15);
        long b43 = Long.rotateLeft(t34, 56);

        long b04 = Long.rotateLeft(t20, 62);
        long b14 = Long.rotateLeft(t31, 55);
        long b24 = Long.rotateLeft(t42, 39);
        long b34 = Long.rotateLeft(t03, 41);
        long b44 = Long.rotateLeft(t14, 2);

        return new State25(
            (b00 ^ ((~b10) & b20)) ^ rc, b10 ^ ((~b20) & b30), b20 ^ ((~b30) & b40), b30 ^ ((~b40) & b00), b40 ^ ((~b00) & b10),
            b01 ^ ((~b11) & b21),        b11 ^ ((~b21) & b31), b21 ^ ((~b31) & b41), b31 ^ ((~b41) & b01), b41 ^ ((~b01) & b11),
            b02 ^ ((~b12) & b22),        b12 ^ ((~b22) & b32), b22 ^ ((~b32) & b42), b32 ^ ((~b42) & b02), b42 ^ ((~b02) & b12),
            b03 ^ ((~b13) & b23),        b13 ^ ((~b23) & b33), b23 ^ ((~b33) & b43), b33 ^ ((~b43) & b03), b43 ^ ((~b03) & b13),
            b04 ^ ((~b14) & b24),        b14 ^ ((~b24) & b34), b24 ^ ((~b34) & b44), b34 ^ ((~b44) & b04), b44 ^ ((~b04) & b14)
        );
    }

    private static State25 keccakF1600(State25 s) {
        State25 cur = s;
        for (int r = 0; r < 24; r++) {
            cur = keccakRound(cur, RC[r]);
        }
        return cur;
    }

    private static long laneFromBytes(byte[] bs, int off) {
        return (bs[off] & 0xFFL)
            | ((bs[off + 1] & 0xFFL) << 8)
            | ((bs[off + 2] & 0xFFL) << 16)
            | ((bs[off + 3] & 0xFFL) << 24)
            | ((bs[off + 4] & 0xFFL) << 32)
            | ((bs[off + 5] & 0xFFL) << 40)
            | ((bs[off + 6] & 0xFFL) << 48)
            | ((bs[off + 7] & 0xFFL) << 56);
    }

    private static long paddedByteAt(byte[] bs, int msgLen, int blockOff, int j) {
        int pos = blockOff + j;
        long raw = (pos < msgLen) ? (bs[pos] & 0xFFL) : (pos == msgLen ? 0x06L : 0L);
        return (j == 135) ? (raw | 0x80L) : raw;
    }

    private static long paddedLane(byte[] bs, int msgLen, int blockOff, int laneIdx) {
        int j0 = laneIdx * 8;
        return paddedByteAt(bs, msgLen, blockOff, j0)
            | (paddedByteAt(bs, msgLen, blockOff, j0 + 1) << 8)
            | (paddedByteAt(bs, msgLen, blockOff, j0 + 2) << 16)
            | (paddedByteAt(bs, msgLen, blockOff, j0 + 3) << 24)
            | (paddedByteAt(bs, msgLen, blockOff, j0 + 4) << 32)
            | (paddedByteAt(bs, msgLen, blockOff, j0 + 5) << 40)
            | (paddedByteAt(bs, msgLen, blockOff, j0 + 6) << 48)
            | (paddedByteAt(bs, msgLen, blockOff, j0 + 7) << 56);
    }

    private static State25 absorbFull136(byte[] bs, int off, State25 s) {
        return new State25(
            s.l00() ^ laneFromBytes(bs, off),
            s.l10() ^ laneFromBytes(bs, off + 8),
            s.l20() ^ laneFromBytes(bs, off + 16),
            s.l30() ^ laneFromBytes(bs, off + 24),
            s.l40() ^ laneFromBytes(bs, off + 32),
            s.l01() ^ laneFromBytes(bs, off + 40),
            s.l11() ^ laneFromBytes(bs, off + 48),
            s.l21() ^ laneFromBytes(bs, off + 56),
            s.l31() ^ laneFromBytes(bs, off + 64),
            s.l41() ^ laneFromBytes(bs, off + 72),
            s.l02() ^ laneFromBytes(bs, off + 80),
            s.l12() ^ laneFromBytes(bs, off + 88),
            s.l22() ^ laneFromBytes(bs, off + 96),
            s.l32() ^ laneFromBytes(bs, off + 104),
            s.l42() ^ laneFromBytes(bs, off + 112),
            s.l03() ^ laneFromBytes(bs, off + 120),
            s.l13() ^ laneFromBytes(bs, off + 128),
            s.l23(), s.l33(), s.l43(),
            s.l04(), s.l14(), s.l24(), s.l34(), s.l44()
        );
    }

    private static State25 absorbFinal136(byte[] bs, int msgLen, int off, State25 s) {
        return new State25(
            s.l00() ^ paddedLane(bs, msgLen, off, 0),
            s.l10() ^ paddedLane(bs, msgLen, off, 1),
            s.l20() ^ paddedLane(bs, msgLen, off, 2),
            s.l30() ^ paddedLane(bs, msgLen, off, 3),
            s.l40() ^ paddedLane(bs, msgLen, off, 4),
            s.l01() ^ paddedLane(bs, msgLen, off, 5),
            s.l11() ^ paddedLane(bs, msgLen, off, 6),
            s.l21() ^ paddedLane(bs, msgLen, off, 7),
            s.l31() ^ paddedLane(bs, msgLen, off, 8),
            s.l41() ^ paddedLane(bs, msgLen, off, 9),
            s.l02() ^ paddedLane(bs, msgLen, off, 10),
            s.l12() ^ paddedLane(bs, msgLen, off, 11),
            s.l22() ^ paddedLane(bs, msgLen, off, 12),
            s.l32() ^ paddedLane(bs, msgLen, off, 13),
            s.l42() ^ paddedLane(bs, msgLen, off, 14),
            s.l03() ^ paddedLane(bs, msgLen, off, 15),
            s.l13() ^ paddedLane(bs, msgLen, off, 16),
            s.l23(), s.l33(), s.l43(),
            s.l04(), s.l14(), s.l24(), s.l34(), s.l44()
        );
    }

    private static State25 absorbAll(byte[] bs, int msgLen, int off, State25 st) {
        if (off + 136 <= msgLen) {
            return absorbAll(bs, msgLen, off + 136, keccakF1600(absorbFull136(bs, off, st)));
        }
        return keccakF1600(absorbFinal136(bs, msgLen, off, st));
    }

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final byte[] fixture = new byte[n];
        for (int i = 0; i < n; i++) {
            fixture[i] = (byte) ((i * 31 + 17) & 0xFF);
        }
        return arg -> {
            int count = ((Integer) arg).intValue();
            int msgLen = Math.min(Math.max(0, count), fixture.length);
            State25 fin = absorbAll(fixture, msgLen, 0, ZERO_STATE);
            return (int) fin.l00();
        };
    }
}

package ffi.Test.CryptoSha3256;

import java.util.function.Function;

// Imperative native Java SHA3-256 (NIST FIPS 202); fixture bytes are prepared once in makeAction.
public final class CryptoSha3256FFICheatcodeFfi {
    private CryptoSha3256FFICheatcodeFfi() {}

    private static final long[] RC = {
        0x0000000000000001L, 0x0000000000008082L, 0x800000000000808AL, 0x8000000080008000L,
        0x000000000000808BL, 0x0000000080000001L, 0x8000000080008081L, 0x8000000000008009L,
        0x000000000000008AL, 0x0000000000000088L, 0x0000000080008009L, 0x000000008000000AL,
        0x000000008000808BL, 0x800000000000008BL, 0x8000000000008089L, 0x8000000000008003L,
        0x8000000000008002L, 0x8000000000000080L, 0x000000000000800AL, 0x800000008000000AL,
        0x8000000080008081L, 0x8000000000008080L, 0x0000000080000001L, 0x8000000080008008L
    };

    private static long readLe64(byte[] buf, int off) {
        return (buf[off] & 0xFFL)
            | ((buf[off + 1] & 0xFFL) << 8)
            | ((buf[off + 2] & 0xFFL) << 16)
            | ((buf[off + 3] & 0xFFL) << 24)
            | ((buf[off + 4] & 0xFFL) << 32)
            | ((buf[off + 5] & 0xFFL) << 40)
            | ((buf[off + 6] & 0xFFL) << 48)
            | ((buf[off + 7] & 0xFFL) << 56);
    }

    private static void keccakF1600InPlace(long[] s) {
        long s0 = s[0], s1 = s[1], s2 = s[2], s3 = s[3], s4 = s[4];
        long s5 = s[5], s6 = s[6], s7 = s[7], s8 = s[8], s9 = s[9];
        long s10 = s[10], s11 = s[11], s12 = s[12], s13 = s[13], s14 = s[14];
        long s15 = s[15], s16 = s[16], s17 = s[17], s18 = s[18], s19 = s[19];
        long s20 = s[20], s21 = s[21], s22 = s[22], s23 = s[23], s24 = s[24];

        for (int r = 0; r < 24; r++) {
            long c0 = s0 ^ s5 ^ s10 ^ s15 ^ s20;
            long c1 = s1 ^ s6 ^ s11 ^ s16 ^ s21;
            long c2 = s2 ^ s7 ^ s12 ^ s17 ^ s22;
            long c3 = s3 ^ s8 ^ s13 ^ s18 ^ s23;
            long c4 = s4 ^ s9 ^ s14 ^ s19 ^ s24;

            long d0 = c4 ^ Long.rotateLeft(c1, 1);
            long d1 = c0 ^ Long.rotateLeft(c2, 1);
            long d2 = c1 ^ Long.rotateLeft(c3, 1);
            long d3 = c2 ^ Long.rotateLeft(c4, 1);
            long d4 = c3 ^ Long.rotateLeft(c0, 1);

            long t00 = s0 ^ d0,  t10 = s1 ^ d1,  t20 = s2 ^ d2,  t30 = s3 ^ d3,  t40 = s4 ^ d4;
            long t01 = s5 ^ d0,  t11 = s6 ^ d1,  t21 = s7 ^ d2,  t31 = s8 ^ d3,  t41 = s9 ^ d4;
            long t02 = s10 ^ d0, t12 = s11 ^ d1, t22 = s12 ^ d2, t32 = s13 ^ d3, t42 = s14 ^ d4;
            long t03 = s15 ^ d0, t13 = s16 ^ d1, t23 = s17 ^ d2, t33 = s18 ^ d3, t43 = s19 ^ d4;
            long t04 = s20 ^ d0, t14 = s21 ^ d1, t24 = s22 ^ d2, t34 = s23 ^ d3, t44 = s24 ^ d4;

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

            s0 = (b00 ^ ((~b10) & b20)) ^ RC[r];
            s1 = b10 ^ ((~b20) & b30);
            s2 = b20 ^ ((~b30) & b40);
            s3 = b30 ^ ((~b40) & b00);
            s4 = b40 ^ ((~b00) & b10);

            s5 = b01 ^ ((~b11) & b21);
            s6 = b11 ^ ((~b21) & b31);
            s7 = b21 ^ ((~b31) & b41);
            s8 = b31 ^ ((~b41) & b01);
            s9 = b41 ^ ((~b01) & b11);

            s10 = b02 ^ ((~b12) & b22);
            s11 = b12 ^ ((~b22) & b32);
            s12 = b22 ^ ((~b32) & b42);
            s13 = b32 ^ ((~b42) & b02);
            s14 = b42 ^ ((~b02) & b12);

            s15 = b03 ^ ((~b13) & b23);
            s16 = b13 ^ ((~b23) & b33);
            s17 = b23 ^ ((~b33) & b43);
            s18 = b33 ^ ((~b43) & b03);
            s19 = b43 ^ ((~b03) & b13);

            s20 = b04 ^ ((~b14) & b24);
            s21 = b14 ^ ((~b24) & b34);
            s22 = b24 ^ ((~b34) & b44);
            s23 = b34 ^ ((~b44) & b04);
            s24 = b44 ^ ((~b04) & b14);
        }

        s[0] = s0;   s[1] = s1;   s[2] = s2;   s[3] = s3;   s[4] = s4;
        s[5] = s5;   s[6] = s6;   s[7] = s7;   s[8] = s8;   s[9] = s9;
        s[10] = s10; s[11] = s11; s[12] = s12; s[13] = s13; s[14] = s14;
        s[15] = s15; s[16] = s16; s[17] = s17; s[18] = s18; s[19] = s19;
        s[20] = s20; s[21] = s21; s[22] = s22; s[23] = s23; s[24] = s24;
    }

    public static Function<Object, Object> makeAction(int size) {
        final int n = Math.max(0, size);
        final byte[] fixture = new byte[n];
        for (int i = 0; i < n; i++) {
            fixture[i] = (byte) ((i * 31 + 17) & 0xFF);
        }
        return arg -> {
            int count = ((Integer) arg).intValue();
            int len = Math.min(Math.max(0, count), fixture.length);
            long[] s = new long[25];
            int off = 0;
            while (off + 136 <= len) {
                for (int i = 0; i < 17; i++) {
                    s[i] ^= readLe64(fixture, off + i * 8);
                }
                keccakF1600InPlace(s);
                off += 136;
            }
            byte[] finalBlock = new byte[136];
            int rem = len - off;
            if (rem > 0) {
                System.arraycopy(fixture, off, finalBlock, 0, rem);
            }
            finalBlock[rem] |= (byte) 0x06;
            finalBlock[135] |= (byte) 0x80;
            for (int i = 0; i < 17; i++) {
                s[i] ^= readLe64(finalBlock, i * 8);
            }
            keccakF1600InPlace(s);
            return (int) s[0];
        };
    }
}

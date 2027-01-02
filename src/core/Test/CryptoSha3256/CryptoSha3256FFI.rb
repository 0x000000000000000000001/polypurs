# frozen_string_literal: true

# FP-style native Ruby SHA3-256 (NIST FIPS 202); preparation is outside the timed action.

MASK64 = 0xFFFFFFFFFFFFFFFF

RC = [
  0x0000000000000001, 0x0000000000008082, 0x800000000000808A, 0x8000000080008000,
  0x000000000000808B, 0x0000000080000001, 0x8000000080008081, 0x8000000000008009,
  0x000000000000008A, 0x0000000000000088, 0x0000000080008009, 0x000000008000000A,
  0x000000008000808B, 0x800000000000008B, 0x8000000000008089, 0x8000000000008003,
  0x8000000000008002, 0x8000000000000080, 0x000000000000800A, 0x800000008000000A,
  0x8000000080008081, 0x8000000000008080, 0x0000000080000001, 0x8000000080008008
].freeze

ROT = [
  0, 1, 62, 28, 27,
  36, 44, 6, 55, 20,
  3, 10, 43, 25, 39,
  41, 45, 15, 21, 8,
  18, 2, 61, 56, 14
].freeze

PI_SRC = (0...5).flat_map { |y| (0...5).map { |x| x * 5 + ((x + 3 * y) % 5) } }.freeze
ZERO_STATE = Array.new(25, 0).freeze

PAD_SINGLE = "\x86".b.freeze
PAD_START = "\x06".b.freeze
PAD_ZERO = "\x00".b.freeze
PAD_END = "\x80".b.freeze

def _rotl64(x, n)
  n == 0 ? x : (((x << n) | (x >> (64 - n))) & MASK64)
end

def _keccak_round(s, rc)
  c0 = s[0] ^ s[5] ^ s[10] ^ s[15] ^ s[20]
  c1 = s[1] ^ s[6] ^ s[11] ^ s[16] ^ s[21]
  c2 = s[2] ^ s[7] ^ s[12] ^ s[17] ^ s[22]
  c3 = s[3] ^ s[8] ^ s[13] ^ s[18] ^ s[23]
  c4 = s[4] ^ s[9] ^ s[14] ^ s[19] ^ s[24]
  d = [
    c4 ^ _rotl64(c1, 1),
    c0 ^ _rotl64(c2, 1),
    c1 ^ _rotl64(c3, 1),
    c2 ^ _rotl64(c4, 1),
    c3 ^ _rotl64(c0, 1)
  ].freeze
  t = Array.new(25) { |i| s[i] ^ d[i % 5] }.freeze
  b = Array.new(25) do |i|
    src = PI_SRC[i]
    _rotl64(t[src], ROT[src])
  end.freeze
  Array.new(25) do |i|
    y5 = (i / 5) * 5
    x = i % 5
    val = b[y5 + x] ^ ((~b[y5 + ((x + 1) % 5)]) & b[y5 + ((x + 2) % 5)] & MASK64)
    i == 0 ? (val ^ rc) : val
  end.freeze
end

def _keccak_f1600(s)
  RC.reduce(s) { |st, rc| _keccak_round(st, rc) }
end

def _absorb_block(s, block)
  lanes = block.unpack("Q<17")
  mixed = Array.new(25) { |i| i < 17 ? (s[i] ^ lanes[i]) : s[i] }.freeze
  _keccak_f1600(mixed)
end

def makeAction(size)
  n0 = size > 0 ? size : 0
  fixture = Array.new(n0) { |i| (i * 31 + 17) & 0xFF }.pack("C*").freeze

  ->(count) {
    lim = count < 0 ? 0 : (count > n0 ? n0 : count)
    msg = lim == n0 ? fixture : fixture.byteslice(0, lim)
    n = msg.bytesize
    full_end = (n / 136) * 136
    blocks = (0...full_end).step(136).map { |off| msg.byteslice(off, 136) }
    rem = msg.byteslice(full_end, n - full_end)
    pad_len = 136 - rem.bytesize
    final_block = if pad_len == 1
                    rem + PAD_SINGLE
                  else
                    rem + PAD_START + (PAD_ZERO * (pad_len - 2)) + PAD_END
                  end
    fin = (blocks + [final_block]).reduce(ZERO_STATE) { |st, blk| _absorb_block(st, blk) }
    w0 = fin[0] & 0xFFFFFFFF
    ((w0 + 0x80000000) & 0xFFFFFFFF) - 0x80000000
  }
end

# frozen_string_literal: true

# FP-style native Ruby implementation (persistent AVL ordered map); preparation is outside the timed action.

MOD = 1_000_003

Node = Data.define(:k, :v, :l, :r, :h)
Tx = Data.define(:tag, :src, :dst, :amt)
State = Data.define(:balances, :rejected, :fees)

def _ht(t)
  t.nil? ? 0 : t.h
end

def _mk(k, v, l, r)
  hl = _ht(l)
  hr = _ht(r)
  Node.new(k, v, l, r, 1 + (hl > hr ? hl : hr))
end

def _rot_r(n)
  l = n.l
  _mk(l.k, l.v, l.l, _mk(n.k, n.v, l.r, n.r))
end

def _rot_l(n)
  r = n.r
  _mk(r.k, r.v, _mk(n.k, n.v, n.l, r.l), r.r)
end

def _bal(k, v, l, r)
  d = _ht(l) - _ht(r)
  if d > 1
    return _rot_r(_mk(k, v, l, r)) if _ht(l.l) >= _ht(l.r)

    return _rot_r(_mk(k, v, _rot_l(l), r))
  end
  if d < -1
    return _rot_l(_mk(k, v, l, r)) if _ht(r.r) >= _ht(r.l)

    return _rot_l(_mk(k, v, l, _rot_r(r)))
  end
  _mk(k, v, l, r)
end

def _ins(t, k, v)
  return _mk(k, v, nil, nil) if t.nil?
  return _bal(t.k, t.v, _ins(t.l, k, v), t.r) if k < t.k
  return _bal(t.k, t.v, t.l, _ins(t.r, k, v)) if k > t.k

  _mk(k, v, t.l, t.r)
end

def _lookup(t, k)
  c = t
  until c.nil?
    if k < c.k
      c = c.l
    elsif k > c.k
      c = c.r
    else
      return c.v
    end
  end
  0
end

def _fold_balances(t, acc)
  return acc if t.nil?

  a1 = _fold_balances(t.l, acc)
  a2 = (a1 * 3 + t.v) % MOD
  _fold_balances(t.r, a2)
end

def _apply_tx(st, tx)
  if tx.tag == 0
    cur = _lookup(st.balances, tx.src)
    return State.new(_ins(st.balances, tx.src, cur + tx.amt), st.rejected, st.fees)
  end
  if tx.tag == 1
    cur = _lookup(st.balances, tx.src)
    return State.new(st.balances, st.rejected + 1, st.fees) if cur < tx.amt

    return State.new(_ins(st.balances, tx.src, cur - tx.amt), st.rejected, st.fees)
  end
  fee = tx.amt / 50
  fee = 1 if fee < 1
  cur_src = _lookup(st.balances, tx.src)
  if tx.src == tx.dst || cur_src < tx.amt + fee
    return State.new(st.balances, st.rejected + 1, st.fees)
  end

  cur_dst = _lookup(st.balances, tx.dst)
  b1 = _ins(st.balances, tx.src, cur_src - tx.amt - fee)
  b2 = _ins(b1, tx.dst, cur_dst + tx.amt)
  State.new(b2, st.rejected, (st.fees + fee) % MOD)
end

def _build_tx(i, accts)
  return Tx.new(0, accts[i], "", 500 + ((i * 37) % 500)) if i < 64

  m = i % 5
  return Tx.new(0, accts[(i * 7) % 64], "", 50 + ((i * 13) % 200)) if m == 0
  return Tx.new(1, accts[(i * 11) % 64], "", 30 + ((i * 17) % 300)) if m == 1

  Tx.new(
    2,
    accts[(i * 13 + 3) % 64],
    accts[(i * 29 + 7) % 64],
    20 + ((i * 19) % 180)
  )
end

def makeAction(size)
  accts = Array.new(64) { |i| -"acct_#{i}" }.freeze
  txs = Array.new(size) { |i| _build_tx(i, accts) }.freeze

  lambda do |count|
    seq = count == txs.length ? txs : txs[0, count]
    final = seq.reduce(State.new(nil, 0, 0)) { |st, tx| _apply_tx(st, tx) }
    bal_sum = _fold_balances(final.balances, 0)
    (bal_sum + final.fees * 7 + final.rejected * 19) % MOD
  end
end

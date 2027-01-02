# frozen_string_literal: true

# FP-style native Ruby implementation (persistent AVL ordered maps); preparation is outside the timed action.

MOD = 1_000_003

Order = Data.define(:oid, :side, :price, :qty)
Node = Data.define(:k, :v, :l, :r, :h)
Book = Data.define(:bids, :asks, :volume, :turnover)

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
  nil
end

def _pop_min(t)
  return [t.k, t.v, t.r] if t.l.nil?

  mk0, mv0, nl = _pop_min(t.l)
  [mk0, mv0, _bal(t.k, t.v, nl, t.r)]
end

def _del(t, k)
  return nil if t.nil?
  return _bal(t.k, t.v, _del(t.l, k), t.r) if k < t.k
  return _bal(t.k, t.v, t.l, _del(t.r, k)) if k > t.k
  return t.r if t.l.nil?
  return t.l if t.r.nil?

  mk0, mv0, nr = _pop_min(t.r)
  _bal(mk0, mv0, t.l, nr)
end

def _find_min(t)
  return nil if t.nil?

  c = t
  c = c.l until c.l.nil?
  [c.k, c.v]
end

def _find_max(t)
  return nil if t.nil?

  c = t
  c = c.r until c.r.nil?
  [c.k, c.v]
end

def _count_orders(t)
  return 0 if t.nil?

  _count_orders(t.l) + t.v.length + _count_orders(t.r)
end

def _add_level(price, ord, m)
  xs = _lookup(m, price)
  return _ins(m, price, [ord].freeze) if xs.nil?

  _ins(m, price, (xs + [ord]).freeze)
end

def _match_level(qty0, queue)
  rem = qty0
  filled = 0
  kept = []
  queue.each do |o|
    if rem <= 0
      kept << o
    elsif o.qty <= rem
      rem -= o.qty
      filled += o.qty
    else
      filled += rem
      kept << o.with(qty: o.qty - rem)
      rem = 0
    end
  end
  [rem, kept.freeze, filled]
end

def _match_buy(ord, bk)
  return bk if ord.qty <= 0

  min_ask = _find_min(bk.asks)
  if !min_ask.nil? && min_ask[0] <= ord.price
    ask_price, queue = min_ask
    rem, rest, filled = _match_level(ord.qty, queue)
    asks2 = rest.empty? ? _del(bk.asks, ask_price) : _ins(bk.asks, ask_price, rest)
    bk2 = Book.new(
      bk.bids,
      asks2,
      (bk.volume + filled) % MOD,
      (bk.turnover + filled * ask_price) % MOD
    )
    return _match_buy(ord.with(qty: rem), bk2)
  end
  Book.new(_add_level(ord.price, ord, bk.bids), bk.asks, bk.volume, bk.turnover)
end

def _match_sell(ord, bk)
  return bk if ord.qty <= 0

  max_bid = _find_max(bk.bids)
  if !max_bid.nil? && max_bid[0] >= ord.price
    bid_price, queue = max_bid
    rem, rest, filled = _match_level(ord.qty, queue)
    bids2 = rest.empty? ? _del(bk.bids, bid_price) : _ins(bk.bids, bid_price, rest)
    bk2 = Book.new(
      bids2,
      bk.asks,
      (bk.volume + filled) % MOD,
      (bk.turnover + filled * bid_price) % MOD
    )
    return _match_sell(ord.with(qty: rem), bk2)
  end
  Book.new(bk.bids, _add_level(ord.price, ord, bk.asks), bk.volume, bk.turnover)
end

def _process_order(bk, ord)
  ord.side == 0 ? _match_buy(ord, bk) : _match_sell(ord, bk)
end

def makeAction(size)
  orders = Array.new(size) do |i|
    Order.new(
      i,
      i.even? ? 0 : 1,
      95 + ((i * 17 + 3) % 20),
      1 + ((i * 7 + 2) % 15)
    )
  end.freeze

  lambda do |count|
    seq = count == orders.length ? orders : orders[0, count]
    final = seq.reduce(Book.new(nil, nil, 0, 0)) { |bk, ord| _process_order(bk, ord) }
    bid_count = _count_orders(final.bids)
    ask_count = _count_orders(final.asks)
    (final.turnover + final.volume * 7 + bid_count * 13 + ask_count * 19) % MOD
  end
end

# frozen_string_literal: true

# FP-style native Ruby implementation (persistent AVL ordered map); preparation is outside the timed action.

MOD = 1_000_003

Item = Data.define(:sku, :name, :qty, :reserved, :price_cents, :bin_id, :category)
Node = Data.define(:k, :v, :l, :r, :h, :sz)
State = Data.define(:items, :revenue, :audits)

AddItem = Data.define(:sku, :name, :price_cents, :bin_id, :category)
Restock = Data.define(:sku, :delta)
Sell = Data.define(:sku, :delta)
Reserve = Data.define(:sku, :delta)
Release = Data.define(:sku, :delta)
Reprice = Data.define(:sku, :new_price)
MoveBin = Data.define(:sku, :new_bin)
Rename = Data.define(:sku, :new_name)
DiscountCat = Data.define(:category, :pct)
Audit = Data.define(:tag_val)

def _ht(t)
  t.nil? ? 0 : t.h
end

def _sz(t)
  t.nil? ? 0 : t.sz
end

def _mk(k, v, l, r)
  hl = _ht(l)
  hr = _ht(r)
  Node.new(k, v, l, r, 1 + (hl > hr ? hl : hr), 1 + _sz(l) + _sz(r))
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

def _map_tree(t, fn)
  return nil if t.nil?

  Node.new(t.k, fn.call(t.v), _map_tree(t.l, fn), _map_tree(t.r, fn), t.h, t.sz)
end

def _fold_stock_hash(t, acc)
  return acc if t.nil?

  a1 = _fold_stock_hash(t.l, acc)
  it = t.v
  a2 = (a1 * 7 + it.qty * 3 + it.reserved + it.price_cents + it.bin_id) % MOD
  _fold_stock_hash(t.r, a2)
end

def _reduce_act(st, act)
  case act
  when AddItem
    item = Item.new(act.sku, act.name, 10, 0, act.price_cents, act.bin_id, act.category)
    State.new(_ins(st.items, act.sku, item), st.revenue, st.audits)
  when Restock
    it = _lookup(st.items, act.sku)
    return st if it.nil?

    State.new(_ins(st.items, act.sku, it.with(qty: it.qty + act.delta)), st.revenue, st.audits)
  when Sell
    it = _lookup(st.items, act.sku)
    return st if it.nil?

    avail = it.qty - it.reserved
    sold = avail < act.delta ? avail : act.delta
    return st if sold <= 0

    State.new(
      _ins(st.items, act.sku, it.with(qty: it.qty - sold)),
      (st.revenue + sold * it.price_cents) % MOD,
      st.audits
    )
  when Reserve
    it = _lookup(st.items, act.sku)
    return st if it.nil?

    avail = it.qty - it.reserved
    take_amt = avail < act.delta ? avail : act.delta
    State.new(_ins(st.items, act.sku, it.with(reserved: it.reserved + take_amt)), st.revenue, st.audits)
  when Release
    it = _lookup(st.items, act.sku)
    return st if it.nil?

    rel = it.reserved < act.delta ? it.reserved : act.delta
    State.new(_ins(st.items, act.sku, it.with(reserved: it.reserved - rel)), st.revenue, st.audits)
  when Reprice
    it = _lookup(st.items, act.sku)
    return st if it.nil?

    State.new(_ins(st.items, act.sku, it.with(price_cents: act.new_price)), st.revenue, st.audits)
  when MoveBin
    it = _lookup(st.items, act.sku)
    return st if it.nil?

    State.new(_ins(st.items, act.sku, it.with(bin_id: act.new_bin)), st.revenue, st.audits)
  when Rename
    it = _lookup(st.items, act.sku)
    return st if it.nil?

    State.new(_ins(st.items, act.sku, it.with(name: act.new_name)), st.revenue, st.audits)
  when DiscountCat
    cat = act.category
    mult = 100 - act.pct
    discount = lambda do |it|
      next it if it.category != cat

      np = (it.price_cents * mult) / 100
      it.with(price_cents: np < 10 ? 10 : np)
    end
    State.new(_map_tree(st.items, discount), st.revenue, st.audits)
  else
    State.new(st.items, st.revenue, (st.audits + act.tag_val + _sz(st.items)) % MOD)
  end
end

def _build_act(i)
  return AddItem.new(i, -"sku_#{i}", 100 + ((i * 37) % 900), i % 16, i % 6) if i < 64

  sku = (i * 23 + 7) % 64
  case i % 10
  when 0 then Restock.new(sku, 1 + (i % 12))
  when 1 then Sell.new(sku, 1 + (i % 7))
  when 2 then Reserve.new(sku, 1 + (i % 5))
  when 3 then Release.new(sku, 1 + (i % 4))
  when 4 then Reprice.new(sku, 120 + ((i * 19) % 800))
  when 5 then MoveBin.new(sku, (i * 5) % 16)
  when 6 then Rename.new(sku, -"rn_#{i % 31}")
  when 7 then Sell.new(sku, 2)
  when 8 then i % 40 == 8 ? DiscountCat.new(i % 6, 5) : Restock.new(sku, 3)
  else Audit.new(i % 97)
  end
end

def makeAction(size)
  acts = Array.new(size) { |i| _build_act(i) }.freeze

  lambda do |count|
    seq = count == acts.length ? acts : acts[0, count]
    final = seq.reduce(State.new(nil, 0, 0)) { |st, act| _reduce_act(st, act) }
    stock_hash = _fold_stock_hash(final.items, 0)
    (final.revenue + final.audits * 13 + stock_hash) % MOD
  end
end

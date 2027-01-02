# frozen_string_literal: true

# FP-style native Ruby implementation (persistent AVL ordered map); preparation is outside the timed action.

Stat = Data.define(:count, :total_cents, :max_cents)
Node = Data.define(:k, :v, :l, :r, :h)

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
  cur = t
  until cur.nil?
    if k < cur.k
      cur = cur.l
    elsif k > cur.k
      cur = cur.r
    else
      return cur.v
    end
  end
  nil
end

def _fold_in_order(t, acc)
  return acc if t.nil?

  a1 = _fold_in_order(t.l, acc)
  st = t.v
  a2 = (a1 * 31 + st.count * 7 + st.total_cents + st.max_cents) % 1000003
  _fold_in_order(t.r, a2)
end

def _parse_csv_fields(line)
  acc = []
  cur = String.new
  in_q = false
  n = line.length
  i = 0
  while i < n
    c = line[i]
    if c == "\""
      if in_q && i + 1 < n && line[i + 1] == "\""
        cur << "\""
        i += 2
      else
        in_q = !in_q
        i += 1
      end
    elsif c == "," && !in_q
      acc << cur.freeze
      cur = String.new
      i += 1
    else
      cur << c
      i += 1
    end
  end
  acc << cur.freeze
  acc.freeze
end

def _parse_int_simple(s)
  acc = 0
  i = 0
  n = s.bytesize
  while i < n
    d = s.getbyte(i) - 48
    break if d < 0 || d > 9

    acc = acc * 10 + d
    i += 1
  end
  acc
end

def _aggregate_row(m, line)
  cols = _parse_csv_fields(line)
  cat = cols.length > 1 ? cols[1] : ""
  return m if cat.empty?

  qty = _parse_int_simple(cols.length > 2 ? cols[2] : "0")
  price = _parse_int_simple(cols.length > 3 ? cols[3] : "0")
  amt = qty * price
  st = _lookup(m, cat)
  return _ins(m, cat, Stat.new(1, amt, amt)) if st.nil?

  _ins(
    m,
    cat,
    Stat.new(
      st.count + 1,
      st.total_cents + amt,
      amt > st.max_cents ? amt : st.max_cents
    )
  )
end

def makeAction(size)
  cats = %w[books food tech home music games tools sport].freeze
  lines = Array.new(size) do |i|
    note = (i % 5) == 0 ? "\"item, #{i}\"" : "item_#{i}"
    "#{i},#{cats[i % 8]},#{1 + ((i * 3) % 9)},#{100 + ((i * 47 + 19) % 900)},#{note}".freeze
  end.freeze
  csv_text = lines.join("\n").freeze

  ->(_count) do
    agg = csv_text.split("\n", -1).reduce(nil) { |m, line| _aggregate_row(m, line) }
    _fold_in_order(agg, 0)
  end
end

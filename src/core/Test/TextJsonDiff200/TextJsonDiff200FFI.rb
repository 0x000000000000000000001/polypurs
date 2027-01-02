# frozen_string_literal: true

# FP-style native Ruby implementation (persistent AVL ordered maps); preparation is outside the timed action.

Node = Data.define(:k, :v, :l, :r, :h)
JVal = Data.define(:tag, :b, :n, :s, :xs, :m)
Patch = Data.define(:tag, :k, :v, :ps)

EMPTY_ARR = [].freeze
JNULL = JVal.new(0, false, 0, "", EMPTY_ARR, nil)

def _jbool(b)
  JVal.new(1, b, 0, "", EMPTY_ARR, nil)
end

def _jnum(n)
  JVal.new(2, false, n, "", EMPTY_ARR, nil)
end

def _jstr(s)
  JVal.new(3, false, 0, s, EMPTY_ARR, nil)
end

def _jobj(m)
  JVal.new(5, false, 0, "", EMPTY_ARR, m)
end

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

def _to_list_go(t, dst)
  return if t.nil?

  _to_list_go(t.l, dst)
  dst << [t.k, t.v].freeze
  _to_list_go(t.r, dst)
end

def _to_list(t)
  dst = []
  _to_list_go(t, dst)
  dst.freeze
end

def _eq_jval(a, b)
  return false if a.tag != b.tag

  tag = a.tag
  return true if tag == 0
  return a.b == b.b if tag == 1
  return a.n == b.n if tag == 2
  return a.s == b.s if tag == 3

  if tag == 4
    return false if a.xs.length != b.xs.length

    return a.xs.zip(b.xs).all? { |x, y| _eq_jval(x, y) }
  end
  sa = _to_list(a.m)
  sb = _to_list(b.m)
  return false if sa.length != sb.length

  sa.zip(sb).all? { |(ka, va), (kb, vb)| ka == kb && _eq_jval(va, vb) }
end

def _diff_obj(a, b)
  on_a = _to_list(a).reduce(EMPTY_ARR) do |acc, (k, va)|
    vb = _lookup(b, k)
    if vb.nil?
      (acc + [Patch.new(1, k, nil, EMPTY_ARR)]).freeze
    elsif _eq_jval(va, vb)
      acc
    elsif va.tag == 5 && vb.tag == 5
      sub = _diff_obj(va.m, vb.m)
      sub.empty? ? acc : (acc + [Patch.new(3, k, nil, sub)]).freeze
    else
      (acc + [Patch.new(2, k, vb, EMPTY_ARR)]).freeze
    end
  end
  _to_list(b).reduce(on_a) do |acc, (k, vb)|
    _lookup(a, k).nil? ? (acc + [Patch.new(0, k, vb, EMPTY_ARR)]).freeze : acc
  end
end

def _score_patch(p)
  tag = p.tag
  return 3 if tag == 0
  return 5 if tag == 1

  if tag == 2
    v = p.v
    return 7 + (v.n % 19) if v.tag == 2
    return v.b ? 11 : 13 if v.tag == 1

    return 17
  end
  p.ps.reduce(1) { |a, sp| (a * 3 + _score_patch(sp)) % 1000003 }
end

def _mk_node(variant, i)
  ver = (variant == 1 && (i % 4) == 0) ? 2 : 1
  tag = (variant == 1 && (i % 6) == 0) ? "new" : "old"
  meta = nil
  meta = _ins(meta, "ver", _jnum(ver))
  meta = _ins(meta, "tag", _jstr(tag))

  score_add = (i % 5) == 0 ? 7 : 0
  flag_add = (i % 9) == 0 ? 1 : 0
  base = nil
  base = _ins(base, "id", _jnum(i))
  base = _ins(base, "score", _jnum((i * 13 + variant * score_add) % 500))
  base = _ins(base, "flag", _jbool(((i + variant * flag_add) % 2) == 0))
  base = _ins(base, "meta", _jobj(meta))
  return _ins(base, "legacy", JNULL) if variant == 0 && (i % 11) == 0
  return _ins(base, "extra", _jnum(i + 1)) if variant == 1 && (i % 13) == 0

  base
end

def makeAction(size)
  lefts = Array.new(size) { |i| _mk_node(0, i) }.freeze
  rights = Array.new(size) { |i| _mk_node(1, i) }.freeze

  ->(count) do
    lefts.take(count).zip(rights.take(count)).reduce(0) do |total, (l, r)|
      _diff_obj(l, r).reduce(total) do |acc, p|
        (acc * 7 + _score_patch(p)) % 1000003
      end
    end
  end
end

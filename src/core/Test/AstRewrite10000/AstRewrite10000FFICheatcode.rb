# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

MOD = 1000003

def _build(n, seed, st, sa, sb, sc)
  nid = st.length
  st << 0
  sa << 0
  sb << -1
  sc << -1
  if n <= 1
    if (seed % 3) == 0
      st[nid] = 1
      sa[nid] = seed % 31
    else
      st[nid] = 0
      sa[nid] = seed % 7
    end
    return nid
  end
  if n == 2
    st[nid] = 2
    sa[nid] = _build(1, (seed + 1) % 100003, st, sa, sb, sc)
    return nid
  end
  r = seed % 4
  if r == 0
    l = (n - 1) >> 1
    st[nid] = 3
    sa[nid] = _build(l, (seed * 3 + 1) % 100003, st, sa, sb, sc)
    sb[nid] = _build(n - 1 - l, (seed * 5 + 2) % 100003, st, sa, sb, sc)
  elsif r == 1
    l = (n - 1) >> 1
    st[nid] = 4
    sa[nid] = _build(l, (seed * 7 + 3) % 100003, st, sa, sb, sc)
    sb[nid] = _build(n - 1 - l, (seed * 11 + 4) % 100003, st, sa, sb, sc)
  elsif r == 2
    st[nid] = 2
    sa[nid] = _build(n - 1, (seed + 13) % 100003, st, sa, sb, sc)
  else
    a = (n - 1) / 3
    b = (n - 1 - a) >> 1
    st[nid] = 5
    sa[nid] = _build(a, (seed + 1) % 100003, st, sa, sb, sc)
    sb[nid] = _build(b, (seed + 2) % 100003, st, sa, sb, sc)
    sc[nid] = _build(n - 1 - a - b, (seed + 3) % 100003, st, sa, sb, sc)
  end
  nid
end

def _rw(nid, st, sa, sb, sc, ot, oa, ob, oc)
  t = st[nid]
  a = sa[nid]
  if t == 0
    idx = ot.length
    ot << 0
    oa << a
    ob << -1
    oc << -1
    return idx
  end
  if t == 1
    idx = ot.length
    ot << 1
    oa << (a + 1)
    ob << -1
    oc << -1
    return idx
  end
  if t == 2
    r = _rw(a, st, sa, sb, sc, ot, oa, ob, oc)
    rt = ot[r]
    ra = oa[r]
    return ra if rt == 2
    if rt == 0
      idx = ot.length
      ot << 0
      oa << ((10007 - ra) % 10007)
      ob << -1
      oc << -1
      return idx
    end
    idx = ot.length
    ot << 2
    oa << r
    ob << -1
    oc << -1
    return idx
  end
  b = sb[nid]
  if t == 3
    l = _rw(a, st, sa, sb, sc, ot, oa, ob, oc)
    r = _rw(b, st, sa, sb, sc, ot, oa, ob, oc)
    lt = ot[l]
    la = oa[l]
    rt = ot[r]
    ra = oa[r]
    if lt == 0 && rt == 0
      idx = ot.length
      ot << 0
      oa << ((la + ra) % 10007)
      ob << -1
      oc << -1
      return idx
    end
    return l if rt == 0 && ra == 0
    return r if lt == 0 && la == 0

    idx = ot.length
    ot << 3
    oa << l
    ob << r
    oc << -1
    return idx
  end
  if t == 4
    l = _rw(a, st, sa, sb, sc, ot, oa, ob, oc)
    r = _rw(b, st, sa, sb, sc, ot, oa, ob, oc)
    lt = ot[l]
    la = oa[l]
    rt = ot[r]
    ra = oa[r]
    if lt == 0 && rt == 0
      idx = ot.length
      ot << 0
      oa << ((la * ra) % 10007)
      ob << -1
      oc << -1
      return idx
    end
    if (rt == 0 && ra == 0) || (lt == 0 && la == 0)
      idx = ot.length
      ot << 0
      oa << 0
      ob << -1
      oc << -1
      return idx
    end
    return l if rt == 0 && ra == 1
    return r if lt == 0 && la == 1

    idx = ot.length
    ot << 4
    oa << l
    ob << r
    oc << -1
    return idx
  end
  c = sc[nid]
  cond = _rw(a, st, sa, sb, sc, ot, oa, ob, oc)
  if ot[cond] == 0
    return oa[cond] == 0 ? _rw(c, st, sa, sb, sc, ot, oa, ob, oc) : _rw(b, st, sa, sb, sc, ot, oa, ob, oc)
  end
  nb = _rw(b, st, sa, sb, sc, ot, oa, ob, oc)
  nc = _rw(c, st, sa, sb, sc, ot, oa, ob, oc)
  idx = ot.length
  ot << 5
  oa << cond
  ob << nb
  oc << nc
  idx
end

def _h(nid, ot, oa, ob, oc)
  t = ot[nid]
  a = oa[nid]
  return (a * 3 + 1) % MOD if t == 0
  return (a * 5 + 2) % MOD if t == 1
  return (_h(a, ot, oa, ob, oc) * 7 + 3) % MOD if t == 2
  return (_h(a, ot, oa, ob, oc) * 11 + _h(ob[nid], ot, oa, ob, oc) * 13 + 5) % MOD if t == 3
  return (_h(a, ot, oa, ob, oc) * 17 + _h(ob[nid], ot, oa, ob, oc) * 19 + 7) % MOD if t == 4

  (_h(a, ot, oa, ob, oc) * 23 + _h(ob[nid], ot, oa, ob, oc) * 29 + _h(oc[nid], ot, oa, ob, oc) * 31 + 11) % MOD
end

def makeAction(size)
  src_t = []
  src_a = []
  src_b = []
  src_c = []
  root = _build(size, 17, src_t, src_a, src_b, src_c)

  lambda do |_count|
    out_t = []
    out_a = []
    out_b = []
    out_c = []
    res = _rw(root, src_t, src_a, src_b, src_c, out_t, out_a, out_b, out_c)
    _h(res, out_t, out_a, out_b, out_c)
  end
end

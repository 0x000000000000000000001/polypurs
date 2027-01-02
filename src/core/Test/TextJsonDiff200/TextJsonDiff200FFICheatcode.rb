# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def _make_obj(variant, i)
  tag_str = (variant == 1 && (i % 6) == 0) ? "new" : "old"
  ver = (variant == 1 && (i % 4) == 0) ? 2 : 1
  meta_keys = %w[tag ver].freeze
  meta_vals = [[3, tag_str].freeze, [2, ver].freeze].freeze

  keys = []
  vals = []
  if variant == 1 && (i % 13) == 0
    keys << "extra"
    vals << [2, i + 1].freeze
  end
  flag_add = (i % 9) == 0 ? 1 : 0
  keys << "flag"
  vals << [1, ((i + variant * flag_add) & 1) == 0 ? 1 : 0].freeze
  keys << "id"
  vals << [2, i].freeze
  if variant == 0 && (i % 11) == 0
    keys << "legacy"
    vals << [0, 0].freeze
  end
  keys << "meta"
  vals << [4, [meta_keys, meta_vals].freeze].freeze
  score_add = (i % 5) == 0 ? 7 : 0
  keys << "score"
  vals << [2, (i * 13 + variant * score_add) % 500].freeze
  [keys.freeze, vals.freeze].freeze
end

def _jval_eq(a, b)
  t = a[0]
  return false if t != b[0]
  return true if t == 0
  return a[1] == b[1] if t <= 3

  ak, av = a[1]
  bk, bv = b[1]
  n = ak.length
  return false if n != bk.length

  i = 0
  while i < n
    return false if ak[i] != bk[i] || !_jval_eq(av[i], bv[i])

    i += 1
  end
  true
end

def _lookup_idx(keys, n, key)
  lo = 0
  hi = n - 1
  while lo <= hi
    mid = (lo + hi) >> 1
    mk = keys[mid]
    return mid if mk == key

    if mk < key
      lo = mid + 1
    else
      hi = mid - 1
    end
  end
  -1
end

def _diff_obj(a_obj, b_obj, p_tag, p_vtag, p_viv, p_sub, p_nsub)
  ak = a_obj[0]
  av = a_obj[1]
  bk = b_obj[0]
  bv = b_obj[1]
  an = ak.length
  bn = bk.length

  t_tag = []
  t_vtag = []
  t_viv = []
  t_sub = []
  t_nsub = []

  i = 0
  while i < an
    k = ak[i]
    bi = _lookup_idx(bk, bn, k)
    if bi < 0
      t_tag << 1
      t_vtag << 0
      t_viv << 0
      t_sub << 0
      t_nsub << 0
    else
      va = av[i]
      vb = bv[bi]
      unless _jval_eq(va, vb)
        if va[0] == 4 && vb[0] == 4
          sub_start, sub_n = _diff_obj(va[1], vb[1], p_tag, p_vtag, p_viv, p_sub, p_nsub)
          if sub_n > 0
            t_tag << 3
            t_vtag << 0
            t_viv << 0
            t_sub << sub_start
            t_nsub << sub_n
          end
        else
          vt = vb[0]
          t_tag << 2
          t_vtag << vt
          t_viv << ((vt == 1 || vt == 2) ? vb[1] : 0)
          t_sub << 0
          t_nsub << 0
        end
      end
    end
    i += 1
  end

  i = 0
  while i < bn
    if _lookup_idx(ak, an, bk[i]) < 0
      t_tag << 0
      t_vtag << 0
      t_viv << 0
      t_sub << 0
      t_nsub << 0
    end
    i += 1
  end

  start = p_tag.length
  nt = t_tag.length
  p_tag.concat(t_tag)
  p_vtag.concat(t_vtag)
  p_viv.concat(t_viv)
  p_sub.concat(t_sub)
  p_nsub.concat(t_nsub)
  [start, nt]
end

def _score_patch(idx, p_tag, p_vtag, p_viv, p_sub, p_nsub)
  t = p_tag[idx]
  return 3 if t == 0
  return 5 if t == 1

  if t == 2
    vt = p_vtag[idx]
    return 7 + (p_viv[idx] % 19) if vt == 2
    return p_viv[idx] != 0 ? 11 : 13 if vt == 1

    return 17
  end
  acc = 1
  j = p_sub[idx]
  last = j + p_nsub[idx]
  while j < last
    acc = (acc * 3 + _score_patch(j, p_tag, p_vtag, p_viv, p_sub, p_nsub)) % 1000003
    j += 1
  end
  acc
end

def makeAction(size)
  lefts = Array.new(size) { |i| _make_obj(0, i) }.freeze
  rights = Array.new(size) { |i| _make_obj(1, i) }.freeze

  ->(count) do
    p_tag = []
    p_vtag = []
    p_viv = []
    p_sub = []
    p_nsub = []

    total = 0
    i = 0
    while i < count
      p_tag.clear
      p_vtag.clear
      p_viv.clear
      p_sub.clear
      p_nsub.clear
      start, nt = _diff_obj(lefts[i], rights[i], p_tag, p_vtag, p_viv, p_sub, p_nsub)
      k = start
      last = start + nt
      while k < last
        total = (total * 7 + _score_patch(k, p_tag, p_vtag, p_viv, p_sub, p_nsub)) % 1000003
        k += 1
      end
      i += 1
    end
    total
  end
end

# frozen_string_literal: true

# FP-style native Ruby implementation (merge sort and persistent segment tree);
# preparation is outside the timed action.

Event = Data.define(:x, :y1, :y2, :delta)
SegNode = Data.define(:cnt, :len, :l, :r)
SweepState = Data.define(:prev_x, :area, :tree)

def _merge_sort(xs)
  n = xs.length
  return xs if n <= 1

  mid = n >> 1
  left = _merge_sort(xs[0, mid])
  right = _merge_sort(xs[mid, n - mid])
  out = []
  i = 0
  j = 0
  nl = left.length
  nr = right.length
  while i < nl && j < nr
    if left[i].x <= right[j].x
      out << left[i]
      i += 1
    else
      out << right[j]
      j += 1
    end
  end
  out.concat(left[i, nl - i]) if i < nl
  out.concat(right[j, nr - j]) if j < nr
  out.freeze
end

def _seg_update(node, lo, hi, y1, y2, delta)
  return node if y2 <= lo || hi <= y1

  if node.nil?
    cnt = 0
    l = nil
    r = nil
  else
    cnt = node.cnt
    l = node.l
    r = node.r
  end

  if y1 <= lo && hi <= y2
    cnt += delta
  else
    mid = (lo + hi) >> 1
    l = _seg_update(l, lo, mid, y1, y2, delta)
    r = _seg_update(r, mid, hi, y1, y2, delta)
  end

  length = if cnt > 0
             hi - lo
           elsif hi - lo == 1
             0
           else
             (l.nil? ? 0 : l.len) + (r.nil? ? 0 : r.len)
           end

  return nil if cnt == 0 && length == 0 && l.nil? && r.nil?

  SegNode.new(cnt: cnt, len: length, l: l, r: r)
end

def makeAction(size)
  n0 = size > 0 ? size.to_i : 0
  evs = []
  idx = 0
  while idx < n0
    x1 = (idx * 37 + 11) % 420
    y1 = (idx * 53 + 7) % 420
    w = 10 + ((idx * 19 + 3) % 70)
    h = 10 + ((idx * 23 + 5) % 70)
    evs << Event.new(x: x1, y1: y1, y2: y1 + h, delta: 1)
    evs << Event.new(x: x1 + w, y1: y1, y2: y1 + h, delta: -1)
    idx += 1
  end
  events = evs.freeze

  ->(count) do
    total = events.length
    m = count <= 0 ? 0 : count.to_i * 2
    m = total if m > total
    cur = m == total ? events : events[0, m]
    sorted_evs = _merge_sort(cur)
    st = sorted_evs.reduce(SweepState.new(prev_x: 0, area: 0, tree: nil)) do |acc, ev|
      active = acc.tree.nil? ? 0 : acc.tree.len
      next_area = (acc.area + (ev.x - acc.prev_x) * active) % 1_000_003
      next_tree = _seg_update(acc.tree, 0, 500, ev.y1, ev.y2, ev.delta)
      SweepState.new(prev_x: ev.x, area: next_area, tree: next_tree)
    end
    st.area
  end
end

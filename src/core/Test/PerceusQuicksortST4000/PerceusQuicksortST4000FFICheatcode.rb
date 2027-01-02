# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def _sort(a, lo, hi)
  return if lo >= hi

  mid = (lo + hi) >> 1
  pivot = a[mid]
  a[mid] = a[hi]
  a[hi] = pivot
  i = lo
  j = lo
  while j < hi
    vj = a[j]
    if vj <= pivot
      a[j] = a[i]
      a[i] = vj
      i += 1
    end
    j += 1
  end
  a[hi] = a[i]
  a[i] = pivot
  _sort(a, lo, i - 1)
  _sort(a, i + 1, hi)
end

def makeAction(size)
  n0 = size > 0 ? size : 0
  input_data = Array.new(n0, 0)
  seed = 12345
  i = 0
  while i < n0
    seed = (seed * 11035 + 12345) % 65521
    input_data[i] = seed
    i += 1
  end

  ->(count) {
    lim = count > 0 ? count : 0
    work = input_data[0, lim]
    _sort(work, 0, lim - 1) if lim > 1
    acc = 0
    k = 0
    while k < lim
      acc = (acc * 31 + work[k] + k) % 1000003
      k += 1
    end
    acc
  }
end

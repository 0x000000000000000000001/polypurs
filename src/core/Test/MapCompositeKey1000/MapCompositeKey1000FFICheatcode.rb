# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  keys = Array.new(size)
  i = 0
  while i < size
    keys[i] = [(i * 19) % 97, "tag_#{i % 29}"].freeze
    i += 1
  end

  ->(count) {
    m = {}
    idx = 0
    while idx < count
      k = keys[idx]
      m[k] = (m[k] || 0) + 1
      idx += 1
    end
    del_n = count < 200 ? count : 200
    idx = 0
    while idx < del_n
      k = keys[idx]
      v = m[k]
      m.delete(k) if v && v > 0 && (v % 3) == 0
      idx += 1
    end
    hit_sum = 0
    idx = 0
    while idx < count
      v = m[keys[idx]]
      hit_sum += v if v
      idx += 1
    end
    fold_sum = 0
    m.each do |k, v|
      fold_sum = (fold_sum + k[0] * 7 + v) % 1000003
    end
    (hit_sum + fold_sum) % 1000003
  }
end

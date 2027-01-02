# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(_size)
  pa_k = Array.new(500)
  pa_v = Array.new(500, 0)
  pb_k = Array.new(500)
  pb_v = Array.new(500, 0)
  qs = Array.new(1000)
  i = 0
  while i < 500
    pa_k[i] = "key_#{(i * 37) % 500}"
    pa_v[i] = i + 1
    pb_k[i] = "key_#{250 + ((i * 41) % 500)}"
    pb_v[i] = i * 2 + 3
    i += 1
  end
  i = 0
  while i < 1000
    qs[i] = "key_#{(i * 53) % 800}"
    i += 1
  end

  ->(_count) {
    m = {}
    idx = 0
    while idx < 500
      k = pa_k[idx]
      m[k] = (m[k] || 0) + pa_v[idx]
      idx += 1
    end
    idx = 0
    while idx < 500
      k = pb_k[idx]
      m[k] = (m[k] || 0) + pb_v[idx]
      idx += 1
    end
    filtered = {}
    fold_sum = 0
    m.each do |k, v|
      if k.length >= 5 && (v & 1) == 1
        filtered[k] = v
        fold_sum = (fold_sum + k.length + v) % 1000003
      end
    end
    hit_sum = 0
    idx = 0
    while idx < 1000
      v = filtered[qs[idx]]
      hit_sum += v if v
      idx += 1
    end
    (hit_sum + fold_sum) % 1000003
  }
end

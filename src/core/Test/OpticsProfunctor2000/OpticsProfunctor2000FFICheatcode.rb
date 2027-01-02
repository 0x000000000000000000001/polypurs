# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(_size)
  init_bases = Array.new(6) { |j| 50 + (j + 1) * 17 }.freeze
  init_taxes = Array.new(6) { |j| ((j + 1) * 7 + 3) % 41 }.freeze
  init_qtys = Array.new(6) { |j| ((j + 1) % 5) + 1 }.freeze
  init_region = 7
  init_priority = 3
  init_has_primary = true
  init_primary_base = 50
  init_primary_disc_tag = 2
  init_primary_disc_val = 10

  ->(n) {
    bases = init_bases.dup
    taxes = init_taxes.dup
    qtys = init_qtys
    region = init_region
    priority = init_priority
    has_primary = init_has_primary
    p_base_val = init_primary_base
    p_disc_tag = init_primary_disc_tag
    p_disc_val = init_primary_disc_val
    tmp_tax = Array.new(6, 0)
    acc = 0

    i = 0
    while i < n
      priority = (priority + i * 3 + 1) % 1009
      region = (priority + i) % 97
      if has_primary
        p_base_val = (p_base_val + region + 7) % 1000003
        p_disc_val = (p_disc_val + 5) % 251 if p_disc_tag == 2
      end
      flat_val = has_primary && p_disc_tag == 2 ? p_disc_val : 0
      j = 0
      while j < 6
        bases[j] = (bases[j] + flat_val + 1) % 1000003
        j += 1
      end
      ok = true
      check_fail = (i & 15) == 15
      j = 0
      while j < 6
        t = taxes[j]
        if check_fail && t % 5 == 0
          ok = false
          break
        end
        tmp_tax[j] = (t + 1) % 503
        j += 1
      end
      if ok
        j = 0
        while j < 6
          taxes[j] = tmp_tax[j]
          j += 1
        end
      end
      base_sum = 0
      qty_sum = 0
      j = 0
      while j < 6
        base_sum += bases[j]
        qty_sum += qtys[j]
        j += 1
      end
      p_base = has_primary ? p_base_val : 0
      acc = (acc + base_sum + qty_sum * 3 + p_base + priority + flat_val) % 1000003
      i += 1
    end
    acc
  }
end

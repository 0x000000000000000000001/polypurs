# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  cats = %w[books food tech home music games tools sport].freeze
  lines = Array.new(size) do |i|
    qty = 1 + ((i * 3) % 9)
    price = 100 + ((i * 47 + 19) % 900)
    note = (i % 5) == 0 ? "\"item, #{i}\"" : "item_#{i}"
    "#{i},#{cats[i % 8]},#{qty},#{price},#{note}"
  end
  csv_text = lines.join("\n").freeze

  ->(_count) do
    stats = {}
    p = 0
    slen = csv_text.bytesize
    while p < slen
      nl = csv_text.index("\n", p) || slen

      c0 = csv_text.index(",", p)
      if c0.nil? || c0 >= nl
        p = nl + 1
        next
      end
      p = c0 + 1

      c1 = csv_text.index(",", p)
      c1 = nl if c1.nil? || c1 >= nl
      cat = csv_text.byteslice(p, c1 - p)
      p = c1 < nl ? c1 + 1 : nl

      qty = 0
      while p < nl
        d = csv_text.getbyte(p) - 48
        break if d < 0 || d > 9

        qty = qty * 10 + d
        p += 1
      end
      p += 1 while p < nl && csv_text.getbyte(p) != 44
      p += 1 if p < nl

      price = 0
      while p < nl
        d = csv_text.getbyte(p) - 48
        break if d < 0 || d > 9

        price = price * 10 + d
        p += 1
      end
      p = nl + 1

      next if cat.empty?

      amt = qty * price
      st = stats[cat]
      if st
        st[0] += 1
        st[1] += amt
        st[2] = amt if amt > st[2]
      else
        stats[cat] = [1, amt, amt]
      end
    end

    acc = 0
    keys = stats.keys
    keys.sort!
    i = 0
    kn = keys.length
    while i < kn
      st = stats[keys[i]]
      acc = (acc * 31 + st[0] * 7 + st[1] + st[2]) % 1000003
      i += 1
    end
    acc
  end
end

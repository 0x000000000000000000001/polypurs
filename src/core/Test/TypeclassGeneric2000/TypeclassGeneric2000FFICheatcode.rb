# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(size)
  tags = Array.new(size, 0)
  as = Array.new(size, 0)
  bs = Array.new(size, 0)
  ss = Array.new(size, "")
  cs = Array.new(size, 0)
  i = 0
  while i < size
    t = i % 6
    tags[i] = t
    if t == 1
      bs[i] = (i & 1) == 0 ? 1 : 0
    elsif t == 2
      as[i] = i * 7
    elsif t == 3
      ss[i] = "str_#{i % 31}"
    elsif t == 4
      as[i] = i
      ss[i] = "p_#{i % 19}"
    elsif t == 5
      as[i] = i
      ss[i] = "n_#{i % 23}"
      cs[i] = i * 3
    end
    i += 1
  end
  tags.freeze
  as.freeze
  bs.freeze
  ss.freeze
  cs.freeze

  lambda do |count|
    acc = 0
    limit = count - 1
    idx = 0
    while idx < limit
      tx = tags[idx]
      c = tx - tags[idx + 1]
      if c == 0
        if tx == 1
          c = bs[idx] - bs[idx + 1]
        elsif tx == 2
          c = as[idx] - as[idx + 1]
        elsif tx == 3
          c = ss[idx] <=> ss[idx + 1]
        elsif tx == 4
          c = as[idx] != as[idx + 1] ? (as[idx] - as[idx + 1]) : (ss[idx] <=> ss[idx + 1])
        elsif tx == 5
          if as[idx] != as[idx + 1]
            c = as[idx] - as[idx + 1]
          elsif ss[idx] != ss[idx + 1]
            c = ss[idx] < ss[idx + 1] ? -1 : 1
          else
            c = cs[idx] - cs[idx + 1]
          end
        end
      end
      eq_bit = c == 0 ? 1 : 0
      cmp_bit = c < 0 ? 2 : (c == 0 ? 3 : 5)
      show_len = 0
      if (idx & 3) == 0
        show_len =
          if tx == 0
            5
          elsif tx == 1
            bs[idx] != 0 ? 12 : 13
          elsif tx == 2
            "(GInt #{as[idx]})".length
          elsif tx == 3
            9 + ss[idx].length
          elsif tx == 4
            "(GPair #{as[idx]} \"#{ss[idx]}\")".length
          else
            "(GNode #{as[idx]} \"#{ss[idx]}\" #{cs[idx]})".length
          end
      end
      acc = (acc + eq_bit + cmp_bit + show_len) % 1000003
      idx += 1
    end
    acc
  end
end

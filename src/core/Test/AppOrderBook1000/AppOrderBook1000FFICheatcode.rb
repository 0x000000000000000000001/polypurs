# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

MOD = 1_000_003

def makeAction(size)
  o_is_buy = Array.new(size) { |i| (i & 1) == 0 ? 1 : 0 }
  o_price = Array.new(size) { |i| 95 + ((i * 17 + 3) % 20) }
  o_qty = Array.new(size) { |i| 1 + ((i * 7 + 2) % 15) }

  lambda do |count|
    # bid_prices kept ascending (best bid at end)
    # ask_prices kept descending (best ask at end)
    bid_prices = []
    bid_levels = {}
    ask_prices = []
    ask_levels = {}
    vol = 0
    turn = 0

    i = 0
    while i < count
      price = o_price[i]
      rem = o_qty[i]
      if o_is_buy[i] == 1
        while rem > 0 && !ask_prices.empty?
          ap = ask_prices[-1]
          break if ap > price

          filled = 0
          q = ask_levels[ap]
          while rem > 0 && !q.empty?
            front = q[0]
            if front <= rem
              rem -= front
              filled += front
              q.shift
            else
              q[0] = front - rem
              filled += rem
              rem = 0
            end
          end
          if q.empty?
            ask_levels.delete(ap)
            ask_prices.pop
          end
          vol = (vol + filled) % MOD
          turn = (turn + filled * ap) % MOD
        end
        if rem > 0
          lvl = bid_levels[price]
          if lvl
            lvl << rem
          else
            bid_levels[price] = [rem]
            pos = bid_prices.bsearch_index { |p| p >= price }
            if pos
              bid_prices.insert(pos, price)
            else
              bid_prices << price
            end
          end
        end
      else
        while rem > 0 && !bid_prices.empty?
          bp = bid_prices[-1]
          break if bp < price

          filled = 0
          q = bid_levels[bp]
          while rem > 0 && !q.empty?
            front = q[0]
            if front <= rem
              rem -= front
              filled += front
              q.shift
            else
              q[0] = front - rem
              filled += rem
              rem = 0
            end
          end
          if q.empty?
            bid_levels.delete(bp)
            bid_prices.pop
          end
          vol = (vol + filled) % MOD
          turn = (turn + filled * bp) % MOD
        end
        if rem > 0
          lvl = ask_levels[price]
          if lvl
            lvl << rem
          else
            ask_levels[price] = [rem]
            pos = ask_prices.bsearch_index { |p| p <= price }
            if pos
              ask_prices.insert(pos, price)
            else
              ask_prices << price
            end
          end
        end
      end
      i += 1
    end

    bc = 0
    bid_levels.each_value { |q| bc += q.length }
    ac = 0
    ask_levels.each_value { |q| ac += q.length }
    (turn + vol * 7 + bc * 13 + ac * 19) % MOD
  end
end

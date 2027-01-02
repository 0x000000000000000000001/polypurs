# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(_size)
  mul = 17
  bias = 31
  limit = 650

  ->(n) {
    balance = 100
    fee_acc = 0
    tx_count = 0
    streak = 1

    i = 0
    while i < n
      amount = (i * mul + bias + tx_count * 7) % 1009
      fee = (amount + streak * 3) % 41
      if amount > limit && (i % 5) == 0
        code = (amount - limit) % 251
        fee_acc = (fee_acc + code + 1) % 1000003
        streak = 0
      else
        balance = (balance + amount) % 1000003
        fee_acc = (fee_acc + fee) % 1000003
        tx_count += 1
        if (i % 3) == 0
          bonus = (streak * mul + fee + bias) % 97
          balance = (balance + bonus) % 1000003
          streak += 1
        end
      end
      i += 1
    end

    (balance + fee_acc * 3 + tx_count * 7 + streak * 13) % 1000003
  }
end

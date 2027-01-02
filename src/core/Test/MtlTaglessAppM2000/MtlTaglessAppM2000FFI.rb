# frozen_string_literal: true

# FP-style native Ruby implementation (monadic AppM combinators);
# preparation is outside the timed action.

Cfg = Data.define(:mul, :bias, :limit)
State = Data.define(:balance, :fee_acc, :tx_count, :streak)
Result = Data.define(:ok, :err, :val, :state)

def _pure(a)
  ->(_cfg, st) { Result.new(true, 0, a, st) }
end

def _bind(m, f)
  ->(cfg, st) {
    r = m.call(cfg, st)
    return Result.new(false, r.err, nil, nil) if !r.ok || r.state.nil?

    f.call(r.val).call(cfg, r.state)
  }
end

def _ask
  ->(cfg, st) { Result.new(true, 0, cfg, st) }
end

def _get
  ->(_cfg, st) { Result.new(true, 0, st, st) }
end

def _put(next_state)
  ->(_cfg, _st) { Result.new(true, 0, nil, next_state) }
end

def _modify(f)
  ->(_cfg, st) { Result.new(true, 0, nil, f.call(st)) }
end

def _fail(err)
  ->(_cfg, _st) { Result.new(false, err, nil, nil) }
end

def _catch_err(m, handler)
  ->(cfg, st) {
    r = m.call(cfg, st)
    r.ok ? r : handler.call(r.err).call(cfg, st)
  }
end

def _apply_bonus(delta)
  _bind(
    _ask,
    ->(cfg) {
      _bind(
        _get,
        ->(st) {
          bonus = (st.streak * cfg.mul + delta + cfg.bias) % 97
          _put(
            State.new(
              (st.balance + bonus) % 1000003,
              st.fee_acc,
              st.tx_count,
              st.streak + 1
            )
          )
        }
      )
    }
  )
end

def _step_tx(i)
  _bind(
    _ask,
    ->(cfg) {
      _bind(
        _get,
        ->(st) {
          amount = (i * cfg.mul + cfg.bias + st.tx_count * 7) % 1009
          fee = (amount + st.streak * 3) % 41
          _bind(
            _modify(
              ->(s) {
                State.new(
                  (s.balance + amount) % 1000003,
                  (s.fee_acc + fee) % 1000003,
                  s.tx_count + 1,
                  s.streak
                )
              }
            ),
            ->(_unit) {
              if amount > cfg.limit && (i % 5) == 0
                _fail((amount - cfg.limit) % 251)
              elsif (i % 3) == 0
                _apply_bonus(fee)
              else
                _pure(nil)
              end
            }
          )
        }
      )
    }
  )
end

def makeAction(_size)
  cfg0 = Cfg.new(17, 31, 650)
  st0 = State.new(100, 0, 0, 1)

  ->(n) {
    st = st0
    i = 0
    while i < n
      act = _catch_err(
        _step_tx(i),
        ->(code) {
          _modify(
            ->(s) {
              State.new(
                s.balance,
                (s.fee_acc + code + 1) % 1000003,
                s.tx_count,
                0
              )
            }
          )
        }
      )
      r = act.call(cfg0, st)
      return r.err if !r.ok || r.state.nil?

      st = r.state
      i += 1
    end
    (st.balance + st.fee_acc * 3 + st.tx_count * 7 + st.streak * 13) % 1000003
  }
end

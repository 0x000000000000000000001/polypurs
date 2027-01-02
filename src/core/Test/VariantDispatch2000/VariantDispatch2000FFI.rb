# frozen_string_literal: true

# FP-style native Ruby implementation (open variant handler dispatch & immutable state); preparation is outside the timed action.

State = Data.define(:total, :energy, :count)
Event = Data.define(:tag, :a, :b, :present)

def _mk_add(amount, weight)
  Event.new(:add, amount, weight, false)
end

def _mk_mul(factor, offset)
  Event.new(:mul, factor, offset, false)
end

def _mk_clamp(lo, hi)
  Event.new(:clamp, lo, hi, false)
end

def _mk_shift(k)
  Event.new(:shift, k, 0, false)
end

def _mk_pair(a, b)
  Event.new(:pair, a, b, false)
end

def _mk_maybe_boost(present, v)
  Event.new(:maybe_boost, v, 0, present)
end

def _match(handlers, ev)
  handlers[ev.tag].call(ev)
end

def _apply_clamp(st, e)
  t = st.total
  if t < e.a
    t = e.a
  elsif t > e.b
    t = e.b
  end
  State.new(t, st.energy, st.count + 1)
end

def _apply_event(st, ev)
  handlers = {
    add: lambda do |e|
      State.new(
        (st.total + e.a * e.b) % 1000003,
        st.energy,
        st.count + 1
      )
    end,
    mul: lambda do |e|
      State.new(
        (st.total * e.a + e.b) % 1000003,
        (st.energy + e.b) % 1009,
        st.count
      )
    end,
    clamp: ->(e) { _apply_clamp(st, e) },
    shift: lambda do |e|
      State.new(
        (st.total + e.a * 7 + st.energy) % 1000003,
        (st.energy + e.a) % 1009,
        st.count
      )
    end,
    pair: lambda do |e|
      State.new(
        (st.total + e.a * 3 + e.b * 5) % 1000003,
        (st.energy + e.a + e.b) % 1009,
        st.count + 1
      )
    end,
    maybe_boost: lambda do |e|
      if e.present
        State.new(
          (st.total + e.a * 11) % 1000003,
          (st.energy + e.a) % 1009,
          st.count
        )
      else
        State.new(st.total, st.energy, st.count + 1)
      end
    end
  }
  _match(handlers, ev)
end

SCORE_HANDLERS = {
  add: ->(e) { (e.a + e.b * 3) % 997 },
  mul: ->(e) { (e.a * 13 + e.b) % 997 },
  clamp: ->(e) { (e.b - e.a + 7) % 997 },
  shift: ->(e) { (e.a * 19 + 5) % 997 },
  pair: ->(e) { (e.a * 7 + e.b * 11) % 997 },
  maybe_boost: ->(e) { e.present ? (e.a * 23 + 1) % 997 : 13 }
}.freeze

def _score_event(ev)
  _match(SCORE_HANDLERS, ev)
end

def _mk_step_event(i, seed)
  m = i % 6
  if m == 0
    _mk_add(((i * 7 + seed) % 97) + 1, (i % 5) + 1)
  elsif m == 1
    _mk_mul((i % 7) + 2, (i * 3 + 11) % 89)
  elsif m == 2
    _mk_clamp(100, 500000)
  elsif m == 3
    _mk_shift((i * 11 + 3) % 43)
  elsif m == 4
    _mk_pair((i * 5 + 2) % 61, (seed + i) % 59)
  elsif (i % 12) == 5
    _mk_maybe_boost(false, 0)
  else
    _mk_maybe_boost(true, (i * 3 + 7) % 37)
  end
end

def makeAction(_size)
  tbl = [
    _mk_add(17, 3),
    _mk_mul(3, 19),
    _mk_shift(11),
    _mk_pair(23, 29),
    _mk_maybe_boost(true, 13),
    _mk_clamp(50, 400000),
    _mk_maybe_boost(false, 0),
    _mk_add(31, 2)
  ].freeze
  st0 = State.new(42, 7, 0)

  lambda do |n|
    st_end, acc_end = (0...n).reduce([st0, 0]) do |(st, acc), i|
      ev1 = _mk_step_event(i, st.total)
      ev2 = tbl[i & 7]
      st2 = _apply_event(_apply_event(st, ev1), ev2)
      acc2 = (acc + _score_event(ev1) + _score_event(ev2) * 3) % 1000003
      [st2, acc2]
    end
    (acc_end + st_end.total + st_end.energy * 3 + st_end.count * 7) % 1000003
  end
end

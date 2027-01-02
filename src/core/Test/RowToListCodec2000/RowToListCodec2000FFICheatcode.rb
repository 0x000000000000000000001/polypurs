# frozen_string_literal: true

# Imperative native Ruby implementation; preparation is outside the timed action.

def makeAction(_size)
  ->(n) do
    pid = 11
    active = true
    priority = 5
    has_bonus = true
    bonus = 19
    score = 42
    delta = 9
    cap = 500
    tag = 3
    acc = 0

    i = 0
    while i < n
      d = (i * 5 + 1) % 53
      n_id = (pid + d + 3) % 1_000_003
      n_tag = (tag + d + 3) % 1_000_003
      n_active = (d & 1) == 1 ? !active : active
      n_priority = (priority + d + 3) % 1_000_003
      if !has_bonus
        n_has_bonus = true
        n_bonus = d % 97
      elsif ((bonus + d) % 7) == 0
        n_has_bonus = false
        n_bonus = 0
      else
        n_has_bonus = true
        n_bonus = (bonus + d + 5) % 251
      end
      n_score = (score + d + 3) % 1_000_003
      n_delta = (delta + d + 3) % 1_000_003
      n_cap = (cap + d + 3) % 1_000_003

      same = (
        pid == n_id &&
        active == n_active &&
        priority == n_priority &&
        has_bonus == n_has_bonus &&
        bonus == n_bonus &&
        score == n_score &&
        delta == n_delta &&
        cap == n_cap &&
        tag == n_tag
      ) ? 1 : 0

      pid = n_id
      active = n_active
      priority = n_priority
      has_bonus = n_has_bonus
      bonus = n_bonus
      score = n_score
      delta = n_delta
      cap = n_cap
      tag = n_tag

      h_bonus = has_bonus ? (((bonus * 31 + 17) % 1_000_003) * 3 + 11) % 1_000_003 : 7
      h_active = active ? 1231 : 1237

      hf = (17 * 37 + ((8 * 131 + ((priority * 31 + 17) % 1_000_003)) % 1_000_003)) % 1_000_003
      hf = (hf * 37 + ((5 * 131 + h_bonus) % 1_000_003)) % 1_000_003
      hf = (hf * 37 + ((6 * 131 + h_active) % 1_000_003)) % 1_000_003

      hm = (17 * 37 + ((5 * 131 + ((score * 31 + 17) % 1_000_003)) % 1_000_003)) % 1_000_003
      hm = (hm * 37 + ((5 * 131 + ((delta * 31 + 17) % 1_000_003)) % 1_000_003)) % 1_000_003
      hm = (hm * 37 + ((3 * 131 + ((cap * 31 + 17) % 1_000_003)) % 1_000_003)) % 1_000_003

      hp = (17 * 37 + ((3 * 131 + ((tag * 31 + 17) % 1_000_003)) % 1_000_003)) % 1_000_003
      hp = (hp * 37 + ((7 * 131 + hm) % 1_000_003)) % 1_000_003
      hp = (hp * 37 + ((2 * 131 + ((pid * 31 + 17) % 1_000_003)) % 1_000_003)) % 1_000_003
      hp = (hp * 37 + ((5 * 131 + hf) % 1_000_003)) % 1_000_003

      acc = (acc + hp + same) % 1_000_003
      i += 1
    end

    acc
  end
end

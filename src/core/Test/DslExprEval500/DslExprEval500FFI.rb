# frozen_string_literal: true

# FP-style native Ruby implementation; preparation is outside the timed action.

MOD = 1_000_003

ENum = Data.define(:num)
EVar = Data.define(:name)
EAdd = Data.define(:a, :b)
ESub = Data.define(:a, :b)
EMul = Data.define(:a, :b)
ELet = Data.define(:name, :rhs, :body)
EIf  = Data.define(:cond, :t_br, :f_br)

Env = Data.define(:key, :val, :left, :right)

def _env_insert(k, v, m)
  return Env.new(k, v, nil, nil) if m.nil?
  return Env.new(m.key, m.val, _env_insert(k, v, m.left), m.right) if k < m.key
  return Env.new(m.key, m.val, m.left, _env_insert(k, v, m.right)) if k > m.key

  Env.new(k, v, m.left, m.right)
end

def _env_lookup(k, m)
  return 0 if m.nil?
  return _env_lookup(k, m.left) if k < m.key
  return _env_lookup(k, m.right) if k > m.key

  m.val
end

def _is_digit(c)
  c >= "0" && c <= "9"
end

def _is_alpha(c)
  c >= "a" && c <= "z"
end

def _skip_ws(s, i, length)
  if i < length && s[i] == " "
    _skip_ws(s, i + 1, length)
  else
    i
  end
end

def _parse_num(s, i, length, acc)
  if i < length && _is_digit(s[i])
    _parse_num(s, i + 1, length, acc * 10 + (s.getbyte(i) - 48))
  else
    [acc, i]
  end
end

def _parse_ident(s, start, i, length)
  if i < length && (_is_alpha(s[i]) || _is_digit(s[i]))
    _parse_ident(s, start, i + 1, length)
  else
    [s[start...i], i]
  end
end

def _parse_atom(s, i0, length)
  i = _skip_ws(s, i0, length)
  if i < length
    c = s[i]
    if c == "("
      e, i1 = _parse_expr(s, i + 1, length)
      i2 = _skip_ws(s, i1, length)
      return [e, i2 + 1]
    end
    if _is_digit(c)
      n, i1 = _parse_num(s, i, length, 0)
      return [ENum.new(n), i1]
    end
    if _is_alpha(c)
      name, i1 = _parse_ident(s, i, i, length)
      return [EVar.new(name), i1]
    end
  end
  [ENum.new(0), i]
end

def _parse_mul_go(s, acc, i, length)
  j = _skip_ws(s, i, length)
  if j < length && s[j] == "*"
    rhs, k = _parse_atom(s, j + 1, length)
    return _parse_mul_go(s, EMul.new(acc, rhs), k, length)
  end
  [acc, j]
end

def _parse_mul(s, i0, length)
  lhs, i1 = _parse_atom(s, i0, length)
  _parse_mul_go(s, lhs, i1, length)
end

def _parse_add_go(s, acc, i, length)
  j = _skip_ws(s, i, length)
  if j < length
    ch = s[j]
    if ch == "+"
      rhs, k = _parse_mul(s, j + 1, length)
      return _parse_add_go(s, EAdd.new(acc, rhs), k, length)
    end
    if ch == "-"
      rhs, k = _parse_mul(s, j + 1, length)
      return _parse_add_go(s, ESub.new(acc, rhs), k, length)
    end
  end
  [acc, j]
end

def _parse_add(s, i0, length)
  lhs, i1 = _parse_mul(s, i0, length)
  _parse_add_go(s, lhs, i1, length)
end

def _parse_expr(s, i0, length)
  i = _skip_ws(s, i0, length)
  if i + 4 <= length && s[i, 4] == "let "
    start = _skip_ws(s, i + 4, length)
    name, i1 = _parse_ident(s, start, start, length)
    i_eq = _skip_ws(s, i1, length)
    rhs, i2 = _parse_expr(s, i_eq + 1, length)
    i_in = _skip_ws(s, i2, length)
    body, i3 = _parse_expr(s, i_in + 3, length)
    return [ELet.new(name, rhs, body), i3]
  end
  if i + 3 <= length && s[i, 3] == "if "
    cond, i1 = _parse_expr(s, i + 3, length)
    i_q = _skip_ws(s, i1, length)
    t_br, i2 = _parse_expr(s, i_q + 1, length)
    i_c = _skip_ws(s, i2, length)
    f_br, i3 = _parse_expr(s, i_c + 1, length)
    return [EIf.new(cond, t_br, f_br), i3]
  end
  _parse_add(s, i, length)
end

def _eval_expr(env, e)
  case e
  when ENum
    e.num
  when EVar
    _env_lookup(e.name, env)
  when EAdd
    (_eval_expr(env, e.a) + _eval_expr(env, e.b)) % MOD
  when ESub
    (_eval_expr(env, e.a) - _eval_expr(env, e.b)) % MOD
  when EMul
    (_eval_expr(env, e.a) * _eval_expr(env, e.b)) % MOD
  when ELet
    v = _eval_expr(env, e.rhs)
    _eval_expr(_env_insert(e.name, v, env), e.body)
  else
    _eval_expr(env, e.cond) > 0 ? _eval_expr(env, e.t_br) : _eval_expr(env, e.f_br)
  end
end

def makeAction(size)
  progs = Array.new(size) do |i|
    a = ((i * 7 + 3) % 41) + 1
    b = ((i * 11 + 5) % 29) + 1
    c = ((i * 13 + 2) % 19) + 1
    "let x = #{a} * #{b} + #{c} in let y = x - #{b} * 3 in if y ? (x + y) * #{c} : x * 2 + #{a}".freeze
  end.freeze

  ->(count) do
    seq = count == size ? progs : progs[0, count]
    seq.reduce(0) do |acc, src|
      expr, = _parse_expr(src, 0, src.length)
      (acc * 31 + _eval_expr(nil, expr)) % MOD
    end
  end
end

# frozen_string_literal: true

@extended_result = ""

def consumeResult(expected, result)
  @extended_result = result
  if result != expected
    raise RuntimeError, "Unstable extended benchmark result: expected #{expected.inspect}, got #{result.inspect}"
  end
end

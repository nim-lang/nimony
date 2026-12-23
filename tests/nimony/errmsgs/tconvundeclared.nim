# A conversion whose operand fails to semcheck reports the operand's error,
# not a type mismatch against `auto`.

let a = float32(zzz)

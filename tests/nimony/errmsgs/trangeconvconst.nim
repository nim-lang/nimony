type R = range[2..5]
const c = R(7)
const f = R(7.5)

type DR = distinct R
const d = DR(-1)

const i = int8(300)
const j = int8(-129)
const u = uint8(300) # conversions to unsigned wrap: no error

# Accuracy of the native std/math (#2585) against correctly rounded results
# (mpmath, 2200 bits). sqrt must be correctly rounded (IEEE 754); sin/cos/tan
# are within 1 ulp in general (fdlibm) and exact on every input below — each
# of which the previous implementation got wrong:
# sqrt was a Newton iteration (0.75 ulp), sin/cos dropped the reduction tail
# (1.4 ulp), tan was sin/cos (2.6 ulp), and the large-argument reducer kept a
# fixed window of fraction bits (134 ulp for cos near a multiple of pi/2).
#
# pow (f64) is the table-driven algorithm of Arm Optimized Routines / musl
# (worst case 0.54 ulp). The cases below are correctly rounded results
# (mpmath, 400 bits) that the fdlibm port it replaced missed by one unit in
# the last place (0.50 to 0.84 ulp off).
import std/[syncio, math]

const Cases = [
  ("sqrt", 0x40EBFF19D1A89EBA'u64, 0x406DEE6F06F70F1E'u64),
  ("sqrt", 0x4128EF78E869A8B5'u64, 0x408C3F6AFC6EDDBA'u64),
  ("sqrt", 0x410F22B3412CDE2A'u64, 0x407F9097B21E4AAC'u64),
  ("sqrt", 0x412138B2A45B66A6'u64, 0x408779A9CBA88B04'u64),
  ("sqrt", 0x410B06C1AB0EBE60'u64, 0x407D68826648057A'u64),
  ("sqrt", 0x412C4C0718D00AE4'u64, 0x408E1772170CE00C'u64),
  ("sin", 0x40012481EBD41A66'u64, 0x3FEAE7DDCBDFBFB7'u64),
  ("sin", 0xC0024C8CB808E338'u64, 0xBFE82138F12FBB0E'u64),
  ("sin", 0xBFE930D9B1A18360'u64, 0xBFE6AB1F766F1EEB'u64),
  ("sin", 0x3FEB3E4A0BEB2084'u64, 0x3FE811CD59D9C686'u64),
  ("sin", 0x40027A9069F73646'u64, 0x3FE7A6C84BD5AB74'u64),
  ("sin", 0xC000DEA8438B90B9'u64, 0xBFEB7B150236C59A'u64),
  ("cos", 0x3FF12162332E9A34'u64, 0x3FDEB101F78E24DF'u64),
  ("cos", 0x3FF0C2970D022B0C'u64, 0x3FDFFB9AA6881C53'u64),
  ("cos", 0x3FE82BA048CBF94C'u64, 0x3FE74C2C50F51A15'u64),
  ("cos", 0xC003488B2CE94D8D'u64, 0xBFE7D21150C7A3B7'u64),
  ("cos", 0x4000B8AEDA2EF120'u64, 0xBFDFC414970396FD'u64),
  ("cos", 0xBFF1000EAAFD7156'u64, 0x3FDF25B92A68943E'u64),
  ("cos", 0x7506AC5B262CA1FF'u64, 0xBC214AE72E6BA22F'u64),
  ("tan", 0x3FF07D102282D3F4'u64, 0x3FFAAD1556C1B8DE'u64),
  ("tan", 0x3FE6CB0D7B559880'u64, 0x3FEBA1E52AFCF2A1'u64),
  ("tan", 0x3FEF539A8D9D0F48'u64, 0x3FF7CD32BFAF65BC'u64),
  ("tan", 0xBFEB43C41556FF74'u64, 0xBFF249ABB6F526E9'u64),
  ("tan", 0x3FD6EBADFD737F18'u64, 0x3FD7F41E5F83EFF8'u64),
  ("tan", 0x3FEFC7C0659C65E8'u64, 0x3FF88BD1DF7B0701'u64),
]

func ulpDist(a, b: float64): int64 =
  var ia = cast[int64](a)
  var ib = cast[int64](b)
  if ia < 0: ia = low(int64) - ia
  if ib < 0: ib = low(int64) - ib
  abs(ia - ib)

var bad = 0
for c in Cases:
  let x = cast[float64](c[1])
  let want = cast[float64](c[2])
  let got = case c[0]
    of "sqrt": sqrt(x)
    of "sin": sin(x)
    of "cos": cos(x)
    else: tan(x)
  if ulpDist(got, want) != 0:
    inc bad
    echo "FAIL ", c[0], " ulp distance ", ulpDist(got, want)
const PowCases = [
  # (x, y, pow(x, y))
  (0x3FE35174A4158B8A'u64, 0x402F6357FA390E04'u64, 0x3F37CD32812E2EE9'u64),
  (0x40209CD020658999'u64, 0xC032923ED0A4C76C'u64, 0x3C636BF01802E4E9'u64),
  (0x3F877B427CD81541'u64, 0xC02B7700DD51C55C'u64, 0x45770D157D558129'u64),
  (0x4207D3FA92363557'u64, 0x4018F9C6DF28AB70'u64, 0x4D08E24122AD17A5'u64),
  (0x3FA9DC47DFBC6CE2'u64, 0xBFBDDDDDDDDDDDDD'u64, 0x3FF6AABFFE70E195'u64),
  (0x3FCA1E4C42E1E37B'u64, 0xBFBDDDDDDDDDDDDD'u64, 0x3FF3427F7267DD83'u64),
  (0x3FA0A61DA798EF29'u64, 0xBFBDDDDDDDDDDDDD'u64, 0x3FF7DCAAE7A0EBFB'u64),
  (0x3FEDA4FF4C6D7232'u64, 0xBFBDDDDDDDDDDDDD'u64, 0x3FF024B351526A67'u64),
  (0x3FEFFD9114573EBC'u64, 0xC0CCFC60726D02E7'u64, 0x40548B14BA5CE041'u64),
  (0x3FF00149B6E663A2'u64, 0x40ED8ED3C83122AD'u64, 0x41A5F54C99F55DDD'u64),
  (0x3FEFFF11847368DF'u64, 0xC0A7E0AD5E6A968F'u64, 0x3FF6A6716D20E18D'u64),
  (0x3FF0012C906042F8'u64, 0x40E978AA8EFB7628'u64, 0x4147BCA86480E4B1'u64),
  # The edges of the range: 2^1023, 2^1024 (inf), 2^-1022, 2^-1074, 2^-1075 (a
  # tie that rounds to zero), (-2)^-1075, (-2)^1023, 10^308, 10^-320 (subnormal),
  # the largest double to the 1/4, the largest subnormal to the -1/3.
  (0x4000000000000000'u64, 0x408FF80000000000'u64, 0x7FE0000000000000'u64),
  (0x4000000000000000'u64, 0x4090000000000000'u64, 0x7FF0000000000000'u64),
  (0x4000000000000000'u64, 0xC08FF00000000000'u64, 0x0010000000000000'u64),
  (0x4000000000000000'u64, 0xC090C80000000000'u64, 0x0000000000000001'u64),
  (0x4000000000000000'u64, 0xC090CC0000000000'u64, 0x0000000000000000'u64),
  (0xC000000000000000'u64, 0xC090CC0000000000'u64, 0x8000000000000000'u64),
  (0xC000000000000000'u64, 0x408FF80000000000'u64, 0xFFE0000000000000'u64),
  (0x4024000000000000'u64, 0x4073400000000000'u64, 0x7FE1CCF385EBC8A0'u64),
  (0x4024000000000000'u64, 0xC074000000000000'u64, 0x00000000000007E8'u64),
  (0x7FEFFFFFFFFFFFFF'u64, 0x3FD0000000000000'u64, 0x4FF0000000000000'u64),
  (0x000FFFFFFFFFFFFF'u64, 0xBFD5555555555555'u64, 0x553965FEA53D6DDF'u64),
]

for c in PowCases:
  let got = pow(cast[float64](c[0]), cast[float64](c[1]))
  let want = cast[float64](c[2])
  if ulpDist(got, want) != 0:
    inc bad
    echo "FAIL pow ulp distance ", ulpDist(got, want)
echo "math accuracy: ", Cases.len + PowCases.len, " cases, ", bad, " failures"

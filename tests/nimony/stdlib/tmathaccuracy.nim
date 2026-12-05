# Accuracy of the native std/math (#2585) against correctly rounded results
# (mpmath, 2200 bits). sqrt must be correctly rounded (IEEE 754); sin/cos/tan
# are within 1 ulp in general (fdlibm) and exact on every input below — each
# of which the previous implementation got wrong:
# sqrt was a Newton iteration (0.75 ulp), sin/cos dropped the reduction tail
# (1.4 ulp), tan was sin/cos (2.6 ulp), and the large-argument reducer kept a
# fixed window of fraction bits (134 ulp for cos near a multiple of pi/2).
#
# pow (f64): correctly rounded results (mpmath, 400 bits) that the fdlibm port
# missed before its last step got a table (0.62 to 0.77 ulp off), five with x
# next to 1 and |y| > 2^31 that it missed by 450 to 640 ulp (the last one is
# the worst case listed for FreeBSD's pow in the paper power.nim cites), two
# just above the smallest normal number, and the edges of the range. These are
# compared bit for bit, so the sign of a zero counts.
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
  (0x3FBB7F6953877659'u64, 0xBFF6FB117576DB70'u64, 0x4038A48D602BD9C3'u64),
  (0x413E1D011EF20DD6'u64, 0xC015B27408189418'u64, 0x38D7AF36194BF68B'u64),
  (0x41CE8C3082DA044B'u64, 0xC0206918791989AA'u64, 0x3094FE78C31445E9'u64),
  (0x41F806CE9A30C6E5'u64, 0xC007EB7D5713E278'u64, 0x39D7B2960335AA4B'u64),
  (0x3FBF988E864FFECE'u64, 0xBFBDDDDDDDDDDDDD'u64, 0x3FF46C5892478C9B'u64),
  (0x3FA50DA4191A6AE8'u64, 0xBFBDDDDDDDDDDDDD'u64, 0x3FF737A98B423CBD'u64),
  (0x3FBABBAC52C70CE1'u64, 0xBFBDDDDDDDDDDDDD'u64, 0x3FF4D349E1BD4A6D'u64),
  (0x3FA281EC06F7900D'u64, 0xBFBDDDDDDDDDDDDD'u64, 0x3FF791B4DFE9193D'u64),
  (0x3FF001DE3B4F08F0'u64, 0x40DB8B935A8136EE'u64, 0x4117818FF5585C19'u64),
  (0x3FF0004A10129211'u64, 0x40F470F9DB77ADB5'u64, 0x407720B3321AB361'u64),
  (0x3FF000EAF066CB9D'u64, 0xC0D5F27F13D6F404'u64, 0x3F7AA73F58038C7F'u64),
  (0x3FF001C754702857'u64, 0x40F73B7EF0BEB20B'u64, 0x43A848D8031E42E9'u64),
  # x within 2^-20 of 1, |y| > 2^31.
  (0x3FEFFFFFCBEB98D3'u64, 0x41FAC1A29FDC37A5'u64, 0x011C65CA07B8FC21'u64),
  (0x3FEFFFFFCC7353FB'u64, 0x41F8C62AF4067CDD'u64, 0x065B560D2214EE04'u64),
  (0x3FEFFFFF9AC7F1EA'u64, 0xC1E4D84F75DDED30'u64, 0x6F7FBA1136176DF1'u64),
  (0x3FF0000034B55055'u64, 0x41E661120BCE8B1D'u64, 0x751D685CFD602387'u64),
  (0x3FF000002C5E2E99'u64, 0x41EC9EEE35374AF6'u64, 0x792FFFFE0BC9E399'u64),
  # Results in [2^-1021, 2^-1020).
  (0x3FF3138D80E3714C'u64, 0xC0AF700000000000'u64, 0x00208E9B57F64AA3'u64),
  (0x3FF1390095468BE1'u64, 0xC0C2C50000000000'u64, 0x0020C3356B50A8FD'u64),
  # The edges of the range: 2^1023, 2^1024 (inf), 2^-1022, 2^-1074, 2^-1075 (a
  # tie that rounds to zero), (-2)^-1075, (-2)^1023, 10^308, 10^-320 (subnormal),
  # the largest double to the 1/4, the largest subnormal to the -1/3,
  # (-2)^1025 (-inf), (-2)^-1073 (a negative subnormal).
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
  (0xC000000000000000'u64, 0x4090040000000000'u64, 0xFFF0000000000000'u64),
  (0xC000000000000000'u64, 0xC090C40000000000'u64, 0x8000000000000002'u64),
]

for i, c in PowCases:
  let got = pow(cast[float64](c[0]), cast[float64](c[1]))
  if cast[uint64](got) != c[2]:
    inc bad
    echo "FAIL pow case ", i, " ulp distance ", ulpDist(got, cast[float64](c[2]))
echo "math accuracy: ", Cases.len + PowCases.len, " cases, ", bad, " failures"

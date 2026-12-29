import std/assertions
import std/[md5, sha1]

# RFC 1321, Appendix A.5 test suite
assert getMD5("") == "d41d8cd98f00b204e9800998ecf8427e"
assert getMD5("a") == "0cc175b9c0f1b6a831c399e269772661"
assert getMD5("abc") == "900150983cd24fb0d6963f7d28e17f72"
assert getMD5("message digest") == "f96b697d7cb7938d525a2f31aaf161d0"
assert getMD5("abcdefghijklmnopqrstuvwxyz") == "c3fcd3d76192e4007dfb496cca67e13b"
# multi-block inputs (> 55 bytes => padding spills into a second 64-byte block)
assert getMD5("ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789") ==
  "d174ab98d277d9f5a5611c2c9f419d9f"
assert getMD5("12345678901234567890123456789012345678901234567890123456789012345678901234567890") ==
  "57edf4a22be3c955ac49da2e2107b67a"

# exactly 56 bytes: forces a full extra padding block
assert getMD5("12345678901234567890123456789012345678901234567890123456") ==
  "49f193adce178490e34d1b3a4ec0064c"

# toMD5 returns the raw 16-byte digest; $ renders it
let d = toMD5("abc")
assert d[0] == 0x90'u8
assert d[15] == 0x72'u8
assert $d == "900150983cd24fb0d6963f7d28e17f72"

# incremental API: feeding data in chunks matches the one-shot digest
proc digestIncremental(chunks: openArray[string]): string =
  var c = default(MD5Context)
  md5Init(c)
  for ch in chunks:
    md5Update(c, ch)
  var dg = default(MD5Digest)
  md5Final(c, dg)
  result = $dg

assert digestIncremental(["a", "b", "c"]) == "900150983cd24fb0d6963f7d28e17f72"
assert digestIncremental(["", "abc", ""]) == "900150983cd24fb0d6963f7d28e17f72"
assert digestIncremental(["message ", "digest"]) == "f96b697d7cb7938d525a2f31aaf161d0"
# chunk boundary lands inside a spilled padding block (> 55 bytes total)
assert digestIncremental(["ABCDEFGHIJKLMNOPQRSTUVWXYZ", "abcdefghijklmnopqrstuvwxyz",
  "0123456789"]) == "d174ab98d277d9f5a5611c2c9f419d9f"
# a chunk that exactly fills one 64-byte block, then more
assert digestIncremental(["1234567890123456789012345678901234567890123456789012345678901234",
  "567890"]) == getMD5("1234567890123456789012345678901234567890123456789012345678901234567890")

# byte-oriented md5Update overload
block:
  var c = default(MD5Context)
  md5Init(c)
  md5Update(c, [0x61'u8, 0x62'u8, 0x63'u8])  # "abc"
  var dg = default(MD5Digest)
  md5Final(c, dg)
  assert $dg == "900150983cd24fb0d6963f7d28e17f72"

# FIPS 180-4 / RFC 3174 SHA-1 test vectors
proc sha1Hex(s: string): string =
  var st = newSha1State()
  st.update(s)
  $SecureHash(st.finalize())

proc sha1Chunks(chunks: openArray[string]): string =
  var st = newSha1State()
  for ch in chunks:
    st.update(ch)
  $SecureHash(st.finalize())

assert sha1Hex("") == "DA39A3EE5E6B4B0D3255BFEF95601890AFD80709"
assert sha1Hex("a") == "86F7E437FAA5A7FCE15D1DDCB9EAEAEA377667B8"
assert sha1Hex("abc") == "A9993E364706816ABA3E25717850C26C9CD0D89D"
assert sha1Hex("message digest") == "C12252CEDA8BE8994D5FA0290A47231C1D16AAE3"
assert sha1Hex("abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq") ==
  "84983E441C3BD26EBAAE4AA1F95129E5E54670F1"
assert sha1Hex("abcdefghbcdefghicdefghijdefghijkefghijklfghijklmghijklmnhijklmnoijklmnopjklmnopqklmnopqrlmnopqrsmnopqrstnopqrstu") ==
  "A49B2446A02C645BF419F995B67091253A04A259"

# 55-byte, 56-byte (spilled padding block), and 64-byte boundaries + chunk splits
assert sha1Chunks(["a", "b", "c"]) == "A9993E364706816ABA3E25717850C26C9CD0D89D"
assert sha1Chunks(["", "abc", ""]) == "A9993E364706816ABA3E25717850C26C9CD0D89D"
assert sha1Chunks(["abcdbcdecdefdefgefghfghi", "ghijhijkijkljklmklmnlmno", "mnopnopq"]) ==
  "84983E441C3BD26EBAAE4AA1F95129E5E54670F1"
assert sha1Chunks(["1234567890123456789012345678901234567890123456789012345678901234",
  "5678901234567890"]) == "50ABF5706A150990A08B2C5EA40FA0E585554732"

# FIPS 180-4 one million 'a' characters fed in 1000-byte chunks
block:
  var chunk = ""
  for i in 0 ..< 1000: chunk.add 'a'
  var st = newSha1State()
  for i in 0 ..< 1000:
    st.update(chunk)
  assert $SecureHash(st.finalize()) == "34AA973CD4C4DAA4F61EEB2BDBAD27316534016F"

# 64-bit bit-length encoding in `finalize` when byte count exceeds
# `high(int32) div 8` (300_000_000 bytes -> 2_400_000_000 bits = 0x0000_0000_8F0D_1800)
# and `high(int64) div 8` (2^60 bytes -> 2^63 bits = 0x8000_0000_0000_0000).
block:
  var st32 = newSha1State()
  cast[ptr uint64](addr st32)[] = 300_000_000'u64
  assert $SecureHash(st32.finalize()) == "4AF6E4312A107B87E7A7EC73F134D336113DF612"

  var stSpill = newSha1State()
  cast[ptr uint64](addr stSpill)[] = 300_000_000'u64
  var a56 = ""
  for i in 0 ..< 56: a56.add 'A'
  stSpill.update(a56)
  assert $SecureHash(stSpill.finalize()) == "2AF222D0920B825240DFF96F106402622117E3AB"

  var st64 = newSha1State()
  cast[ptr uint64](addr st64)[] = 0x1000_0000_0000_0000'u64
  assert $SecureHash(st64.finalize()) == "544D253ED9046011BFAA989335A05C429B3BFC16"

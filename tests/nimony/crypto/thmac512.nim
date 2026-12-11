import std/[assertions, crypto/hmac, crypto/sha2]

func bytesOf(s: string): seq[byte] =
  result = @[]
  for c in s: result.add byte(c)

func fill(n: int; b: byte): seq[byte] =
  result = newSeq[byte](n)
  for i in 0 ..< n: result[i] = b

func main =
  # RFC 4231 test cases 1-4, 6 and 7 for HMAC-SHA-512.
  assert toHex(hmacSha512(fill(20, 0x0b'u8), bytesOf("Hi There"))) ==
    "87aa7cdea5ef619d4ff0b4241a1d6cb02379f4e2ce4ec2787ad0b30545e17cdedaa833b7d6b8a702038b274eaea3f4e4be9d914eeb61f1702e696c203a126854"

  assert toHex(hmacSha512(bytesOf("Jefe"),
    bytesOf("what do ya want for nothing?"))) ==
    "164b7a7bfcf819e2e395fbe73b56e0a387bd64222e831fd610270cd7ea2505549758bf75c05a994a6d034f65f8f0e6fdcaeab1a34d4a6b4b636e070a38bce737"

  assert toHex(hmacSha512(fill(20, 0xaa'u8), fill(50, 0xdd'u8))) ==
    "fa73b0089d56a284efb0f0756c890be9b1b5dbdd8ee81a3655f83e33b2279d39bf3e848279a722c806b485a47e67c807b946a337bee8942674278859e13292fb"

  var key4 = newSeq[byte](25)
  for i in 0 ..< 25: key4[i] = byte(i + 1)
  assert toHex(hmacSha512(key4, fill(50, 0xcd'u8))) ==
    "b0ba465637458c6990e5a8c5f61d4af7e576d97ff94b872de76f8050361ee3dba91ca5c11aa25eb4d679275cc5788063a5f19741120c4f2de2adebeb10a298dd"

  let bigKey = fill(131, 0xaa'u8)
  assert toHex(hmacSha512(bigKey,
    bytesOf("Test Using Larger Than Block-Size Key - Hash Key First"))) ==
    "80b24263c7c1a3ebb71493c1dd7be8b49b46d1f41b4aeec1121b013783f8f3526b56d037e05f2598bd0fd2215d6a1e5295e64f73f63f0aec8b915a985d786598"

  assert toHex(hmacSha512(bigKey,
    bytesOf("This is a test using a larger than block-size key and a larger than block-size data. The key needs to be hashed before being used by the HMAC algorithm."))) ==
    "e37b6a775dc87dbaa4dfa9f96e5e3ffddebd71f8867289865df5a32d20cdc944b6022cac3c4982b10d5eeb55c3e4de15134676fb6de0446065c97440fa8c6a58"

  # Incremental form agrees with the one-shot form.
  var h = initHmacSha512(bytesOf("Jefe"))
  h.update(bytesOf("what do ya want "))
  h.update(bytesOf("for nothing?"))
  assert toHex(h.finish()) ==
    "164b7a7bfcf819e2e395fbe73b56e0a387bd64222e831fd610270cd7ea2505549758bf75c05a994a6d034f65f8f0e6fdcaeab1a34d4a6b4b636e070a38bce737"

main()

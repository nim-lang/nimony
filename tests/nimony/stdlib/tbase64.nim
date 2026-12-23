import std/[assertions, base64]

func main =
  # RFC 4648 test vectors
  assert encode("") == ""
  assert encode("f") == "Zg=="
  assert encode("fo") == "Zm8="
  assert encode("foo") == "Zm9v"
  assert encode("foob") == "Zm9vYg=="
  assert encode("fooba") == "Zm9vYmE="
  assert encode("foobar") == "Zm9vYmFy"

  assert decode("") == ""
  assert decode("Zg==") == "f"
  assert decode("Zm8=") == "fo"
  assert decode("Zm9v") == "foo"
  assert decode("Zm9vYg==") == "foob"
  assert decode("Zm9vYmE=") == "fooba"
  assert decode("Zm9vYmFy") == "foobar"

  # round-trip incl. high bytes
  let data = "\x00\x01\x02\xff\xfe\x80hello, web!"
  assert decode(encode(data)) == data

  # URL-safe alphabet: bytes that map to + and / in standard become - and _
  let raw = "\xfb\xff\xbf"
  assert encode(raw) == "+/+/"
  assert encode(raw, safe = true) == "-_-_"
  # decode accepts both alphabets
  assert decode("-_-_") == raw
  assert decode("+/+/") == raw

  # whitespace in input is ignored on decode
  assert decode("Zm 9v") == "foo"
  assert decode("Zm9v\n") == "foo"

  # encode over bytes (0x66 0x6f 0x6f == "foo")
  assert encode(@[byte 102, 111, 111]) == "Zm9v"
  assert encode(@[byte 0xfb, 0xff, 0xbf], safe = true) == "-_-_"

  # encodeMime wraps into lines
  assert encodeMime("foobar", lineLen = 4) == "Zm9v\r\nYmFy"
  assert encodeMime("foobar") == "Zm9vYmFy"  # fits one line
  assert encodeMime("foobar", lineLen = 4, newLine = "\n") == "Zm9v\nYmFy"

  # strict URL-safe encoder: unpadded by default, padded on request
  assert encodeUrlSafe("") == ""
  assert encodeUrlSafe("f") == "Zg"
  assert encodeUrlSafe("fo") == "Zm8"
  assert encodeUrlSafe("foo") == "Zm9v"
  assert encodeUrlSafe("foob") == "Zm9vYg"
  assert encodeUrlSafe("fooba") == "Zm9vYmE"
  assert encodeUrlSafe("foobar") == "Zm9vYmFy"
  assert encodeUrlSafe("f", pad = true) == "Zg=="
  assert encodeUrlSafe("fo", pad = true) == "Zm8="
  assert encodeUrlSafe("foob", pad = true) == "Zm9vYg=="
  assert encodeUrlSafe(raw) == "-_-_"
  assert encodeUrlSafe(@[byte 0xfb, 0xff, 0xbf]) == "-_-_"

  # strict decoder: accepts canonical URL-safe input only
  var decoded = ""
  assert decodeUrlSafe("", decoded)
  assert decoded == ""
  assert decodeUrlSafe("Zg", decoded)
  assert decoded == "f"
  assert decodeUrlSafe("Zm8", decoded)
  assert decoded == "fo"
  assert decodeUrlSafe("Zm9v", decoded)
  assert decoded == "foo"
  assert decodeUrlSafe("Zm9vYg", decoded)
  assert decoded == "foob"
  assert decodeUrlSafe("-_-_", decoded)
  assert decoded == raw

  # padding is rejected unless explicitly allowed
  assert not decodeUrlSafe("Zg==", decoded)
  assert not decodeUrlSafe("Zm8=", decoded)
  assert decodeUrlSafe("Zg==", decoded, pad = true)
  assert decoded == "f"
  assert decodeUrlSafe("Zm8=", decoded, pad = true)
  assert decoded == "fo"
  assert decodeUrlSafe("Zm9vYg==", decoded, pad = true)
  assert decoded == "foob"
  # wrong amount of padding
  assert not decodeUrlSafe("Zg=", decoded, pad = true)
  assert not decodeUrlSafe("Zg===", decoded, pad = true)

  # standard alphabet, whitespace, invalid chars and bad lengths are rejected
  assert not decodeUrlSafe("+/+/", decoded)
  assert not decodeUrlSafe("Zm 9v", decoded)
  assert not decodeUrlSafe("Zm9v\n", decoded)
  assert not decodeUrlSafe("Z", decoded)
  assert not decodeUrlSafe("Zg=", decoded)

  # non-zero trailing bits are not canonical
  assert not decodeUrlSafe("Zh", decoded)
  assert not decodeUrlSafe("Zm9", decoded)

main()

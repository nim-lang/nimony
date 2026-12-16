import std/[assertions, hashes, strutils]

# `borrowCStringUnsafe` views the C buffer instead of copying it.

const Text = "abcdefghijklmnopqrstuvwxyz"   # long: past the inline capacity

proc newBuf(): ptr UncheckedArray[char] =
  # No NUL terminator: the length variant must not need one.
  result = cast[ptr UncheckedArray[char]](alloc(Text.len))
  for i in 0 ..< Text.len: result[i] = Text[i]

proc main() =
  let buf = newBuf()
  let p = cast[cstring](buf)

  block borrows:
    let b = borrowCStringUnsafe(p, Text.len)
    assert b.len == Text.len
    assert b == Text
    assert cast[pointer](b.readRawData) == cast[pointer](buf)
    buf[0] = 'A'                     # the view sees a change of the buffer
    assert b[0] == 'A'
    assert b == "Abcdefghijklmnopqrstuvwxyz"
    buf[0] = 'a'
    let c = b                        # a copy is the same view
    assert cast[pointer](c.readRawData) == cast[pointer](buf)
    assert c == Text

  block compares:
    let b = borrowCStringUnsafe(p, Text.len)
    var heap = "abcdefghijklmnopqrstuvwxy"
    heap.add 'z'
    assert b == heap and heap == b
    assert b == Text and Text == b
    assert hash(b) == hash(heap)
    assert hash(b) == hash(Text)
    assert cmp(b, heap) == 0
    assert b < "abcdefghijklmnopqrstuvwxz" and "abcdefghijklmnopqrstuvwxz" > b
    assert b > "abc" and "abc" < b
    assert b != "abcdefghijklmnopqrstuvwxyZ"
    assert b.startsWith("abcdefghij") and b.startsWith(heap)
    assert heap.startsWith(b)
    assert not b.startsWith("abd")
    assert b.substr(2, 4) == "cde"
    var n = 0
    for ch in b:
      assert ch == Text[n]
      inc n
    assert n == Text.len

  block short:
    # Short strings are borrowed too.
    let s = borrowCStringUnsafe(p, 5)
    assert s.len == 5
    assert cast[pointer](s.readRawData) == cast[pointer](buf)
    assert s == "abcde" and "abcde" == s
    assert hash(s) == hash("abcde")
    assert cmp(s, "abcdf") < 0 and s.startsWith("abc")
    buf[0] = 'Q'
    assert s == "Qbcde"
    buf[0] = 'a'
    let e = borrowCStringUnsafe(p, 0)
    assert e.len == 0 and e == ""
    # Owning copies of a view.
    assert s & "f" == "abcdef"
    assert s.substr(1) == "bcde"

  dealloc(buf)

  block nulTerminated:
    let lit = cstring"0123456789abcdefghij"
    let b = borrowCStringUnsafe(lit)
    assert b == "0123456789abcdefghij"
    assert cast[pointer](b.readRawData) == cast[pointer](lit)

main()

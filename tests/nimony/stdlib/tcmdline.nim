import std/[assertions, cmdline, os]
try:
  var params = paramCount()
  assert params == 0
  assert paramStr(0).len > 0
  let s = commandLineParams()
  assert s.len == 0
except:
  assert false

block: # adjacent quoted and unquoted pieces form one word
  when not defined(windows):
    assert parseCmdLine(quoteShell("it's")) == @["it's"]
    assert parseCmdLine("a\"b c\"d 'e f'g") == @["ab cd", "e fg"]
    # control characters do not make `parseCmdLine` loop forever (Nim 2 tcmdline)
    assert parseCmdLine("a\1b \0 c\vd\f") == @["a\1b", "\0", "c\vd\f"]
    assert parseCmdLine("\1") == @["\1"]

block: # an unterminated quote: literal inside a word, runs to the end at its start
  when not defined(windows):
    assert parseCmdLine("don't stop") == @["don't", "stop"]
    assert parseCmdLine("a'b x\"y") == @["a'b", "x\"y"]
    assert parseCmdLine("'abc def") == @["abc def"]

block: # `quoteShell` and `parseCmdLine` round-trip
  when not defined(windows):
    for s in ["it's", "a b", "", "a'b c", "x\"y", "$HOME", "back\\slash", "tab\tx"]:
      assert parseCmdLine(quoteShell(s)) == @[s]

# Regression test: the nifcore in-memory NIF library must compile *and run*
# under Nimony (it backs the plugin system). Exercises the builder, the
# cursor reader, and — critically — the manual GC_ref/GC_unref ref-counting
# of the shared pools plus the TokenBuf/Cursor destructors at scope exit.

import nifcore
import bitabs, stringviews
import std / [assertions, hashes, syncio]

proc main =
  let tp = newTagPool()
  let tStmts = tp.registerTag("stmts")

  var b = createTokenBuf(16, sharedTags = tp)
  b.buildTree tStmts:
    b.addStrLit("hello")     # pool-interned (>3 chars)
    b.addIntLit(42)
    b.addStrLit("hi")        # inline (<=3 chars)

  # Read it back.
  var c = b.beginRead()
  assert c.kind == TagLit
  assert c.cursorTagId == tStmts
  c.inc                      # descend into the body

  assert c.kind == StrLit
  assert c.strVal == "hello"
  c.inc

  assert c.kind == IntLit
  assert c.intVal == 42
  c.inc

  assert c.kind == StrLit
  assert c.strVal == "hi"
  c.inc

  c.endRead()

  var syms = createTokenBuf()
  let sym = syms.pool.symId("already.interned")
  syms.addSymUse(sym)
  var symCursor = syms.beginRead()
  assert symCursor.symId == sym
  assert symCursor.symName == "already.interned"

  var source = createTokenBuf(sharedPool = syms.pool,
                              sharedTags = syms.tags)
  source.addIdent("first")
  source.addIdent("second")
  var appended = createTokenBuf(sharedPool = syms.pool,
                                sharedTags = syms.tags)
  appended.addIdent("prefix")
  appended.addBuffer(source)
  var sourceCursor = source.beginRead()
  assert sourceCursor.strVal == "first"
  sourceCursor.skip()
  assert sourceCursor.strVal == "second"
  var appendedCursor = appended.beginRead()
  assert appendedCursor.strVal == "prefix"
  appendedCursor.skip()
  assert appendedCursor.strVal == "first"
  appendedCursor.skip()
  assert appendedCursor.strVal == "second"
  appendedCursor.skip()
  assert not appendedCursor.hasMore

  # Assignment must copy the cursor's bound even when both cursors point at
  # the same token in the same owner.
  var boundedSource = createTokenBuf(sharedPool = syms.pool,
                                     sharedTags = syms.tags)
  boundedSource.buildTree tStmts:
    boundedSource.addIdent("inside")
  boundedSource.addIdent("outside")
  var boundedRoot = boundedSource.beginRead()
  var bounded = boundedRoot.childCursor()
  var unbounded = boundedSource.cursorAt(1)
  unbounded = bounded
  unbounded.skip()
  assert not unbounded.hasMore

  var foreign = createTokenBuf()
  foreign.addIdent("foreign")
  appended.addBuffer(foreign)
  appendedCursor = appended.beginRead()
  appendedCursor.skip()
  appendedCursor.skip()
  appendedCursor.skip()
  assert appendedCursor.strVal == "foreign"

  # A symbol is an object, not a string (#2457): `sym` takes one apart and the
  # parts are ids, so asking "same module?" is an integer comparison.
  var symbols = createTokenBuf()
  let p = symbols.pool
  let inst = p.symId("gen.12.Ikey.mymod")
  let glob = p.symId("other.3.mymod")
  let loc = p.symId("tmp.14")
  let dotted = p.symId("Pool.Obj.0")

  assert p.sym(inst).disamb == 12
  assert p.strings[p.sym(inst).name] == "gen"
  assert p.strings[p.sym(inst).dedup] == "Ikey"
  assert p.sym(inst).module == p.sym(glob).module
  assert not p.sym(inst).isLocal

  assert p.sym(loc).isLocal
  assert p.sym(loc).dedup == StrId(0)
  assert p.strings[p.sym(loc).name] == "tmp"

  # A name may contain dots; only the disambiguator's dot ends it.
  assert p.sym(dotted).isLocal
  assert p.strings[p.sym(dotted).name] == "Pool.Obj"

  # The parts and the spelling are the same symbol.
  assert p.symId("gen", 12, "mymod", "Ikey") == inst
  assert p.symId("tmp", 14) == loc
  assert p.symString(inst) == "gen.12.Ikey.mymod"
  assert p.symString(p.sym(inst)) == "gen.12.Ikey.mymod"
  assert p.symId(p.sym(glob)) == glob

  # The three questions the Nim compiler's IC modules ask of `pool.syms`,
  # spelled the way its own copy of `nifstreams` spells them. The pool stores
  # `NifSymbol` records; this surface is what keeps that copy compiling.
  let classicA = p.syms.getOrIncl("abc.12.Ikey.mymod")
  let classicB = p.syms.getOrIncl("tmp.7")
  assert p.syms[classicA] == "abc.12.Ikey.mymod"
  assert p.syms[classicB] == "tmp.7"
  assert p.syms.getOrIncl("abc.12.Ikey.mymod") == classicA
  assert p.syms.getKeyId("abc.12.Ikey.mymod") == classicA
  assert p.syms.getKeyId("never.9.seen") == SymId(0)
  # a miss must intern nothing, or the next one would be a hit
  let stringsBefore = p.strings.len
  assert p.syms.getKeyId("nothing.0.here") == SymId(0)
  assert p.strings.len == stringsBefore

  echo "ok"

proc bigJumps =
  # #3493: subtrees past the 19-bit inline jump keep a jump `ExtendedSuffix`
  # between the TagLit and its `LineInfoLit`.
  let big = int(InlineJumpCap) + 1
  block close_splices_before_line_info:
    var b = createTokenBuf(big + 8)
    let t = b.tags.registerTag("t")
    let f = b.pool.filenames.getOrIncl("big.nim")
    b.openTag t
    b.appendLineInfo f, 7'i32, 3'i32
    for _ in 0 ..< big: b.addDotToken()
    b.closeTag()
    assert b.len == big + 3
    assert b[1].kind == ExtendedSuffix
    assert b[2].kind == LineInfoLit
    assert b[3].kind == DotToken
    assert sealedJumpAt(b, 0) == uint64(big)
    var c = b.beginRead()
    assert c.cursorJump == uint64(big)
    let li = rawLineInfo(c)
    assert li.line == 7'i32 and li.col == 3'i32
    c.skip
    assert not c.hasMore

  block grow_sealed_past_inline_jump:
    # Growing a sealed tag across the boundary splices the suffix (and says
    # so); once it is there, it is rewritten in place.
    let n = int(InlineJumpCap) - 2
    var b = createTokenBuf(n + 16)
    let t = b.tags.registerTag("t")
    let f = b.pool.filenames.getOrIncl("big.nim")
    b.openTag t
    b.appendLineInfo f, 9'i32, 1'i32
    for _ in 0 ..< n: b.addDotToken()
    b.closeTag()
    assert b[1].kind == LineInfoLit            # fits: no suffix yet
    var extra = createTokenBuf(8)
    for _ in 0 ..< 5: extra.addDotToken()
    b.insert extra, 2                          # after the head
    assert setSealedJump(b, 0, sealedJumpAt(b, 0) + 5'u64) == 1
    assert b[1].kind == ExtendedSuffix
    assert b[2].kind == LineInfoLit
    assert sealedJumpAt(b, 0) == uint64(n + 5)
    b.insert extra, 3
    assert setSealedJump(b, 0, sealedJumpAt(b, 0) + 5'u64) == 0
    assert sealedJumpAt(b, 0) == uint64(n + 10)
    var c = b.beginRead()
    assert c.cursorJump == uint64(n + 10)
    assert rawLineInfo(c).line == 9'i32
    c.skip
    assert not c.hasMore

proc stringViewHashAndBiTable =
  let emptyNil = StringView(p: nil, len: 0)
  assert hash(emptyNil) == hash("")

  var tab = initBiTable[uint32, string]()
  for n in [0, 1, 7, 8, 14, 15, 31, 52, 128]:
    var s = newStringOfCap(n)
    for i in 0 ..< n:
      # Cover both ASCII and high-bit (>= 0x80) byte values across all SSO tiers.
      let ch =
        if (i and 7) == 7: char(0x80 + ((i * 13 + n) and 0x7F))
        else: char(ord('a') + ((i * 7 + n) mod 26))
      s.add ch
    let sv =
      if n == 0: StringView(p: nil, len: 0)
      else: StringView(p: s.readRawData, len: s.len)
    assert hash(sv) == hash(s)
    assert hash(sv) == hash($sv)

    let idFromStr = tab.getOrIncl(s)
    assert tab.getOrInclFromView(sv) == idFromStr
    assert tab.getKeyId(s) == idFromStr

  # Keys inserted via `getOrInclFromView` must also be found by `getKeyId` / `getOrIncl`.
  for n in [0, 1, 7, 8, 14, 15, 31, 52, 128]:
    var s = "view_" & $n & "_"
    while s.len < n:
      s.add char(ord('A') + (s.len mod 26))
    s.setLen(n)
    let sv =
      if n == 0: StringView(p: nil, len: 0)
      else: StringView(p: s.readRawData, len: s.len)
    let idFromView = tab.getOrInclFromView(sv)
    assert tab.getKeyId(s) == idFromView
    assert tab.getOrIncl(s) == idFromView

  var ident52 = "identifier_with_fifty_two_bytes_for_zero_alloc_check"
  assert ident52.len == 52
  let sv52 = StringView(p: ident52.readRawData, len: ident52.len)
  let expected52 = hash(ident52)
  let memBefore = getOccupiedMem()
  var acc: Hash = 0'u
  for _ in 0 ..< 10_000:
    acc = acc xor hash(sv52)
  let memAfter = getOccupiedMem()
  assert acc == 0'u # 10,000 is even, so XOR of 10,000 identical hashes is 0
  assert hash(sv52) == expected52
  assert memAfter == memBefore

stringViewHashAndBiTable()
bigJumps()
main()

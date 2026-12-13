import std / [syncio, assertions]

template here(): untyped = instantiationInfo()

template logHere(msg: string) =
  let pos = instantiationInfo()
  echo pos.filename, ":", pos.line, " ", msg

let direct = instantiationInfo()
echo direct.filename, ":", direct.line

let viaTemplate = here()
echo viaTemplate.filename, ":", viaTemplate.line

logHere("first")
logHere("second")

template rememberSite() {.untyped.} =
  type CallSiteMarker {.inject.} = object
  let rememberedSite {.inject.} = instantiationInfo()

const expectedSite = instantiationInfo()
rememberSite()
assert rememberedSite.line == expectedSite.line + 1
assert rememberedSite.filename == expectedSite.filename

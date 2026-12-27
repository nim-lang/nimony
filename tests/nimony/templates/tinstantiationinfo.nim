import std / [syncio]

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

# A constant initializer must wait for expansion even inside a block.
template report() =
  const location = block:
    let info = instantiationInfo()
    info.filename & ":" & $info.line
  echo location

report()
report()

# A direct constant also depends on the expansion, without a block.
template reportLine() =
  const pos = instantiationInfo()
  echo pos.line

reportLine()
reportLine()

# A constant that uses such a constant waits as well.
template reportNext() =
  const pos = instantiationInfo()
  const next = pos.line + 1
  echo next

reportNext()
reportNext()

# A routine declared by a template reports the template's call site.
template declare(name: untyped) =
  proc name() =
    const pos = instantiationInfo()
    let run = instantiationInfo()
    echo pos.line, " ", run.line
  name()

declare(first)
declare(second)

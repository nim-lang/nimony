# `export m except name` hides `name` alone, also when `m` itself re-exports it.
import std/syncio
import deps/[mexportexcept_foreign, mexportexcept_mixed, mexportexcept_twice,
  mexportexcept_afteronly, mexportexcept_fromnil]

echo mexportexcept_foreign.xtwo(), " ", mexportexcept_foreign.xthree()
echo mexportexcept_mixed.xtwo()

# two statements export what either of them exports
echo mexportexcept_twice.xone(), " ", mexportexcept_twice.xtwo(), " ",
  mexportexcept_twice.xthree()
echo mexportexcept_afteronly.xtwo(), " ", mexportexcept_afteronly.xthree()

# the excluded name need not be in scope
echo mexportexcept_fromnil.xtwo(), " ", mexportexcept_fromnil.xthree()

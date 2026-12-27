# What `export m except name` lists stays hidden.
import deps/[mexportexcept_foreign, mexportexcept_mixed]

discard mexportexcept_foreign.xone()
discard mexportexcept_mixed.xone()
discard mexportexcept_mixed.xthree()
discard xone()

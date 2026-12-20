import deps/mforeignmodule_logmod

# logIt is tagged LogEffect in another module; quiet is not tagged.
proc quiet(x: int): int =
  logIt("hi")
  result = x

{.plugin: "deps/mforeignmodule_effect".}
discard quiet(1)

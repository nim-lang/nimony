type LogEffect = object

# The same rule inside one module needs no foreign module: the plugin sees both.
proc logIt(s: string) {.tags: [LogEffect].} = discard

proc quiet(x: int): int =
  logIt("hi")
  result = x

{.plugin: "deps/mforeignmodule_effect".}
discard quiet(1)

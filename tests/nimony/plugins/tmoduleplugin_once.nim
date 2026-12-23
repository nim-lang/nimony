# A module plugin runs once, on the module as written: a toplevel pragma line
# is checked in two phases, which used to queue the plugin twice, so the
# second run got the first run's output and appended its line again.
{.plugin: "deps/maddecho".}
import std/syncio

when true:
  {.plugin: "deps/maddecho2".}

echo "orig"

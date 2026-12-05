# A local that a for-loop plugin declares is exempt from the unused check, as
# one from a template or macro expansion is: the caller cannot mark it
# `{.used.}`.
import std / syncio

iterator withLocal(): int {.plugin: "deps/mforloop".}

proc named =
  for x in withLocal():
    echo "named"

proc underscore =
  for _ in withLocal():
    echo "underscore"

named()
underscore()

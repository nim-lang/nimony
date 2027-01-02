# `--warningAsError:Deprecated` (see `nimony.args`): the warning fails the build.
proc old(): int {.deprecated: "use new".} = 1

{.push warning[Deprecated]: off.}
discard old()
{.pop.}
discard old()

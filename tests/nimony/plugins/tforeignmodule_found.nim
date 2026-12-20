import std/syncio
import deps/mforeignmodule_logmod

# `logIt` is declared in a module of this build, so its module is found. `write`
# (what `echo` calls) is declared in the standard library, whose cache the
# plugin does not know: it is not found, which is not the same as having no
# such declaration.
{.plugin: "deps/mforeignmodule_found".}
logIt("a")
echo "b"

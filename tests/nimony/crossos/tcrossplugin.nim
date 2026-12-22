# The target OS is not the host's, and it comes from `nimony.args`, which
# the plugin's own build would find again above its source: a `{.plugin.}`
# is still built for the host, which runs it (nim-lang/nimony#3481).
template unchanged(value: typed): untyped {.plugin: "deps/mcrossplugin".}
const X = unchanged(3)
when X != 3: {.error: "wrong value".}

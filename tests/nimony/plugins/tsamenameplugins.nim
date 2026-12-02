import std / syncio

# Two plugins with the same file name in different directories are two
# plugins, each with its own executable (llms#612).
template which(): string {.plugin: "deps/mwhich".}
template whichOther(): string {.plugin: "deps/other/mwhich".}

echo which()
echo whichOther()

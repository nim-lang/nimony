# A module plugin whose `needTypes` exchange fails is an error, not ignored.
{.plugin: "deps/mneedtypesproc".}
proc foo(): int = 3
discard foo()

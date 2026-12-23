# A macro whose mangled name is too long for a file name still builds:
# its plugin files are named after a prefix and a hash of the name.
import std / [syncio, macros]

macro λλλλλλλλλλλλλλλλλλλλλλλλλλλλλλλλλλλλλλλλ(): untyped = newStrLitNode("ok")
echo λλλλλλλλλλλλλλλλλλλλλλλλλλλλλλλλλλλλλλλλ()

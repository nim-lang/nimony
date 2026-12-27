# Both the word and multi-word set paths use unary llvm.ctpop.
import std/syncio

type Index = range[0..31]
func size(s: set[Index]): int = card(s)
echo size({Index(1), Index(5), Index(7)})

func count(s: set[char]): int = card(s)
echo count({'A', 'F'})

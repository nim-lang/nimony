proc helper(x: int) = discard
proc helper(x: string) = discard

template seesHelper*(): bool {.untyped.} = declared(helper)

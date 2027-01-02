## The type of a template parameter that takes a block of statements.

type
  CodeBlock* = when defined(nimony): void else: untyped
    ## Nimony expands the templates in a `void` block once, where the block is
    ## written; nested `untyped` blocks take exponential time. Nim does not
    ## accept a block for a `void` parameter. Code that has to compile with both
    ## must not use what the block declares after the block.

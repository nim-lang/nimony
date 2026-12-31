## Block constructs the stdlib docs use besides plain Markdown.
##
## Section title
## =============
##
## Section text.
##
## Nested title
## ------------
##
##   ```nim
##   let pattern = r"\s*=\s*"
##
##   while true:
##     discard pattern
##   ```
##
## ================  ==================
## Directive         Meaning
## ================  ==================
## `$i`              decimal integer
## `$[foo]`          user defined
##                   matcher
##  `<`            `&lt;`
## ================  ==================
##
## After the first table.
##
## =====  =====
## one    two
## =====  =====
##
## * A bullet that wraps
##   onto a second line.
## * An outer bullet
##   that wraps.
##   - An inner bullet
##     that wraps.
##   - A second inner bullet.
## * The last bullet.
##
## A sentence before a list:
##   - an indented bullet
##   - and another

proc documented*(x: int): int =
  ## Returns `x`.
  ##
  ##   ```nim
  ##   echo documented(5)
  ##   ```
  result = x

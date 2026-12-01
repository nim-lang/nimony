## This module contains a `scanf`-like macro and a `scanp` pattern matcher.
##
## `scanf` is a compile-time checked form of C's `scanf`. The pattern contains
## literal text and directives that start with `$`:
##
## ==================   =====================================================
## Directive            Meaning
## ==================   =====================================================
## `$b`                 binary integer
## `$o`                 octal integer
## `$i`                 decimal integer
## `$h`                 hexadecimal integer
## `$f`                 floating point number
## `$w`                 identifier (letters, digits and underscores)
## `$c`                 single character
## `$s`                 skip whitespace
## `$$`                 a literal dollar sign
## `$.`                 require the end of the input
## `$[foo]`             user defined matcher that returns the number of
##                      characters to skip
## `${foo}`             user defined matcher that returns the number of
##                      characters consumed and receives a result variable
## `$*`                 read until the following literal text
## `$+`                 like `$*`, but read at least one character
## ==================   =====================================================
##
## Example:
##
## ```nim
## import std/[strscans, syncio]
##
## var year, month, day: int
## if scanf("2026-12-01", "$i-$i-$i", year, month, day):
##   echo year, " ", month, " ", day
## ```
##
## `scanTuple` returns a tuple whose first element is the success flag:
##
## ```nim
## import std/strscans
##
## let (ok, year, month, day) = scanTuple("2026-12-01", "$i-$i-$i")
## doAssert ok
## doAssert year == 2026
## ```
##
## `scanp` matches a pattern without a format string. It operates on `input`
## from `idx` and advances `idx` when the pattern matches. The pattern syntax is
## a small EBNF-like language:
##
## ==================   =====================================================
## Pattern              Meaning
## ==================   =====================================================
## `(E)`                 grouping
## `*E`                  zero or more
## `+E`                  one or more
## `?E`                  zero or one
## `E{n,m}`              from `n` up to `m` times
## `a ^* b`              shortcut for `?(a *(b a))`
## `a ^+ b`              shortcut for `a *(b a)`
## `~E`                  not predicate
## `'a'`                 one character
## `{'a'..'b'}`          a character set
## `"text"`              a literal string
## `E -> action`         run `action` when `E` matches
## `$_`                  the current character in an action
## `$input`, `$index`    the input and the current index in a call
## ==================   =====================================================
##
## Ordered choice (`|`) is not implemented.
##
## For example:
##
## ```nim
## import std/[strscans, syncio]
##
## var idx = 0
## var word = ""
## if scanp("hello world", idx, +{'a'..'z'} -> word.add($_)):
##   echo word
## ```

template scanf*(input: string; pattern: static[string];
                results: varargs[typed]): bool {.
    plugin: "deps/strscans".}

template scanTuple*(input: untyped; pattern: static[string];
                    matcherTypes: varargs[untyped]): untyped {.
    plugin: "deps/strscans".}

template scanp*(input, idx: typed; pattern: varargs[untyped]): bool {.
    plugin: "deps/strscans".}

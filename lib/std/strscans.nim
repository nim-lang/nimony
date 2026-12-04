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

import std/parseutils

# ── directive dispatch ───────────────────────────────────────────────────────
# For each result directive the `scanf` plugin emits `scanfBind(x, D(), s, i)`
# with `D` the directive's type, and leaves the type check to overload
# resolution: one overload per accepted result type does the parsing, and a
# generic catch-all marked `{.error.}` reports a result of the wrong type at
# the result variable.

type
  ScanfInt* = object   ## `$i`
  ScanfBin* = object   ## `$b`
  ScanfOct* = object   ## `$o`
  ScanfHex* = object   ## `$h`
  ScanfFloat* = object ## `$f`
  ScanfIdent* = object ## `$w`
  ScanfChar* = object  ## `$c`
  ScanfUntil* = object ## `$*` and `$+`

func scanfBind*(x: var int; d: ScanfInt; s: string; start: int): int =
  parseInt(s, x, start)
func scanfBind*[T](x: var T; d: ScanfInt; s: string; start: int): int {.
  error: "type mismatch between pattern '$i' and the result variable, which must be an `int`".}

func scanfBind*[T: SomeInteger](x: var T; d: ScanfBin; s: string; start: int): int =
  parseBin(s, x, start)
func scanfBind*[T](x: var T; d: ScanfBin; s: string; start: int): int {.
  error: "type mismatch between pattern '$b' and the result variable, which must be an integer".}

func scanfBind*[T: SomeInteger](x: var T; d: ScanfOct; s: string; start: int): int =
  parseOct(s, x, start)
func scanfBind*[T](x: var T; d: ScanfOct; s: string; start: int): int {.
  error: "type mismatch between pattern '$o' and the result variable, which must be an integer".}

func scanfBind*[T: SomeInteger](x: var T; d: ScanfHex; s: string; start: int): int =
  parseHex(s, x, start)
func scanfBind*[T](x: var T; d: ScanfHex; s: string; start: int): int {.
  error: "type mismatch between pattern '$h' and the result variable, which must be an integer".}

func scanfBind*(x: var float64; d: ScanfFloat; s: string; start: int): int =
  parseFloat(s, x, start)
func scanfBind*(x: var float32; d: ScanfFloat; s: string; start: int): int =
  parseFloat(s, x, start)
func scanfBind*[T](x: var T; d: ScanfFloat; s: string; start: int): int {.
  error: "type mismatch between pattern '$f' and the result variable, which must be a `float`".}

func scanfBind*(x: var string; d: ScanfIdent; s: string; start: int): int =
  parseIdent(s, x, start)
func scanfBind*[T](x: var T; d: ScanfIdent; s: string; start: int): int {.
  error: "type mismatch between pattern '$w' and the result variable, which must be a `string`".}

func scanfBind*(x: var char; d: ScanfChar; s: string; start: int): int =
  parseChar(s, x, start)
func scanfBind*[T](x: var T; d: ScanfChar; s: string; start: int): int {.
  error: "type mismatch between pattern '$c' and the result variable, which must be a `char`".}

func scanfBind*(x: var string; d: ScanfUntil; s: string; start: int;
                until: string): int =
  parseUntil(s, x, until, start)
func scanfBind*[T](x: var T; d: ScanfUntil; s: string; start: int;
                   until: string): int {.
  error: "type mismatch between pattern '$*' or '$+' and the result variable, which must be a `string`".}

template scanf*(input: string; pattern: static[string];
                results: varargs[typed]): bool {.
    plugin: "deps/strscans".}

template scanTuple*(input: untyped; pattern: static[string];
                    matcherTypes: varargs[untyped]): untyped {.
    plugin: "deps/strscans".}

template scanp*(input, idx: typed; pattern: varargs[untyped]): bool {.
    plugin: "deps/strscans".}

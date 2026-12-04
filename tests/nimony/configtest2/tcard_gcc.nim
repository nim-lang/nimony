# `--cc:gcc` (nimony.args) selects the gcc popcount builtins for `card`.
import std / syncio

var x = 3'u8
let s = {x, 7'u8}
echo card(s)

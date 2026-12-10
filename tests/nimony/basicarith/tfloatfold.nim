# nim-lang/nimony#1626: literal-only float expressions constant-fold in
# hexer's desugar pass using maximum (float64) precision, so mixed-precision
# comparisons over literals agree with `const` evaluation.
import std/syncio

echo 0.09'f32 + 0.01'f32 == 0.09'f64 + 0.01'f64   # folds to true

# const and runtime contexts must agree:
const x = 0.09'f32 + 0.01'f32 == 0.09'f64 + 0.01'f64
echo x

# a non-constant operand blocks folding; runtime f32 arithmetic keeps
# standard IEEE behavior:
var a = 0.09'f32
echo a + 0.01'f32 == 0.09'f64 + 0.01'f64          # false

# a folded arithmetic result keeps its f32 static type (widening it shows
# the f32 rounding; a float64 0.1 would print `0.1`):
let d = 0.09'f32 + 0.01'f32
echo float64(d)

# operands the evaluator cannot reduce leave the expression alone rather
# than reaching for the SemContext that hexer does not have:
type Obj = object
  a, b: int64
echo float(sizeof(Obj)) + 1.0
echo float(1 shl 4) + 0.5
echo float(not 0'i32) + 0.5
func f(): float = 2.0
echo f() + 1.0

# a case-expression operand also declines the fold; the "cannot evaluate"
# rendering must survive expression-bodied `of` branches (they are bare
# expressions, not `(stmts …)` trees):
type Orientation = enum soVertical, soHorizontal
func pick(o: Orientation; nx, ny: float32): float32 =
  (case o
   of soVertical: nx
   of soHorizontal: ny) + 1.5'f32
echo pick(soVertical, 1.0'f32, 2.0'f32)
echo pick(soHorizontal, 1.0'f32, 2.0'f32)

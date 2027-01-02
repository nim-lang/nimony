| Tag                    | Enums                       |   Description |
|------------------------|-----------------------------|---------------|
| `(err ...)`            | NimonyExpr, NimonyType, NiflerKind                    | indicates an error |
| `(suf LIT STR)`        | LengExpr, NimonyExpr, NiflerKind                     | literal with suffix annotation |
| `(at T X X); (at X X); (at Y X+)` | LengExpr, NimonyExpr, NimonyType, NiflerKind | array indexing operation (typed Nimony form vs untyped Leng form); also used for generic proc/type instantiation `(at callee T1 T2 ...)` where an argument may also be a constant *value* bound to a `staticTypevar`. In a **type** slot the head always names a type: a deferred plugin call, which used to share this tag and did not, has its own `(pluginCall …)` |
| `(deref X)`; `(deref X (cppref)?)`            | LengExpr, NimonyExpr, NiflerKind | pointer deref operation |
| `(dot X Y INTLIT? STRLIT?)` | LengExpr, NimonyExpr, NiflerKind | object field selection; optional integer is the inheritance depth of the field; optional trailing `STRLIT` is an *access token* carrying the suffix of the module the access was written in. When present, re-checks at expansion/serialization sites judge the private-field access against that module instead of against the module they are running in, so a template body keeps its author's visibility wherever it is expanded. The reserved value `"*"` means "already validated, originating module no longer comparable" and is used by `exprexec`, whose sub-compile runs under a synthesized module suffix. Emitted by sem whenever it resolves a non-exported field. |
| `(pat X X)`            | LengExpr, NimonyExpr | pointer indexing operation |
| `(par X)`              | LengExpr, NimonyExpr, NiflerKind | syntactic parenthesis |
| `(addr X)`; `(addr X (cppref)?)`  | LengExpr, NimonyExpr, NiflerKind | address of operation |
| `(nil T? X?)`          | LengExpr, NimonyExpr, NimonyOther, NiflerKind | nil pointer value; `T` is the pointer type it stands for. `nil` is the one type-polymorphic literal, so the frontend types every `ptr`/`ref`/`pointer`/`cstring` one (`derefs.nim`) and `T` survives into Leng; only a `nil` a later pass synthesizes is bare. A closure `nil` carries the proc type plus `X`, a nil environment |
| `(notnil)`             | NimonyOther | `not nil` pointer annotation |
| `(unchecked)`          | NimonyOther | `unchecked` pointer annotation (derefs do not require nil checking) |
| `(inf T?)`             | LengExpr, NimonyExpr | positive infinity floating point value |
| `(neginf T?)`          | LengExpr, NimonyExpr | negative infinity floating point value |
| `(nan T?)`             | LengExpr, NimonyExpr | NaN floating point value |
| `(false)`              | LengExpr, NimonyExpr | boolean `false` value |
| `(true)`               | LengExpr, NimonyExpr | boolean `true` value |
| `(and X X)`; `(and Y Y+)` | LengExpr, NimonyExpr, NimonyType | boolean `and` operation; `Y+` form is also used for concept parent lists with more than two parents |
| `(or X X)`             | LengExpr, NimonyExpr, NimonyType | boolean `or` operation |
| `(xor X X)`            | NimonyExpr | boolean `xor` operation |
| `(not X)`              | LengExpr, NimonyExpr, NimonyType | boolean `not` operation |
| `(neg T X); (neg X)`   | LengExpr, NimonyExpr | negation operation |
| `(sizeof T)`           | LengExpr, NimonyExpr | `sizeof` operation |
| `(alignof T)`          | LengExpr, NimonyExpr | `alignof` operation |
| `(offsetof T Y)`       | LengExpr, NimonyExpr | `offsetof` operation |
| `(oconstr T (kv Y X)*)`; `(oconstr T (oconstr...)? (kv Y X*))` | LengExpr, NimonyExpr, NiflerKind | object constructor. **Total**: it names every field of `T` — inherited ones included, in any order — so a consumer may store exactly the fields listed and zero nothing, which is what the native back end does. Sem fills in whatever the source omitted (`buildDefaultObjConstr`), and a constructor whose case selector is only known at run time, so it can name no branch, becomes a call of a hidden init proc (`objinit.0.I<key>`, folded across modules like a generic instance) whose arms are total constructors; a hexer pass that synthesizes a constructor for a type it invented owes the same and gets its defaults from `hexer/defaultvalues`. A `(union)` type is the exception: its members share storage, so only the active one is named |
| `(aconstr T X*)`       | LengExpr, NimonyExpr | array constructor. With no `X` it is the all-zero array of type `T`, whatever its length: desugar emits it for a zero `default(array)` (nimony#2846) so a huge array stays one node, and a back end fills `sizeof(T)` zero bytes in place |
| `(bracket X*)`         | NimonyExpr, NiflerKind | untyped array constructor |
| `(curly X*)`           | NimonyExpr, NiflerKind | untyped set constructor |
| `(curlyat X X)`        | NimonyExpr, NiflerKind | curly expression `a{i}` |
| `(kv Y X INTLIT?)`     | NimonyExpr, NimonyOther, LengOther, NiflerKind, NifIndexKind | key-value pair; optional INTLIT indicates field is in an inherited object |
| `(vv X X)`             | NimonyOther, NiflerKind, NifIndexKind | value-value pair (used for explicitly named arguments in function calls) |
| `(ovf)`                | NimonyExpr, LengExpr | access overflow flag |
| `(add T X X)`          | LengExpr, NimonyExpr | |
| `(sub T X X)`          | LengExpr, NimonyExpr | |
| `(mul T X X)`          | LengExpr, NimonyExpr | |
| `(div T X X .X?)`      | LengExpr, NimonyExpr | a trailing `.` says the divisor is proven non-zero, so no division-by-zero check is owed. The contract prover writes it into the published (post-sem) module, so every reader of a published body sees it (`expreval`, `renderer`, the hexer passes up to `desugar`, which drops it); no Leng tree carries it |
| `(mod T X X .X?)`      | LengExpr, NimonyExpr | like `div` |
| `(shr T X X)`          | LengExpr, NimonyExpr | |
| `(shl T X X)`          | LengExpr, NimonyExpr | |
| `(bitand T X X)`       | LengExpr, NimonyExpr | |
| `(bitor T X X)`        | LengExpr, NimonyExpr | |
| `(bitxor T X X)`       | LengExpr, NimonyExpr | |
| `(bitnot T X)`         | LengExpr, NimonyExpr | |
| `(eq T X X)`           | LengExpr, NimonyExpr | |
| `(neq T X X)`          | LengExpr, NimonyExpr | |
| `(le T X X)`           | LengExpr, NimonyExpr | |
| `(lt T X X)`           | LengExpr, NimonyExpr | |
| `(cast T X); (cast (pragmas ...))` | LengExpr, NimonyExpr, NimonyPragma, NiflerKind | `cast` operation (typed cast expression, or `{.cast(pragma).}` pragma form) |
| `(conv T X)`           | LengExpr, NimonyExpr | type conversion |
| `(call X X*)`          | LengExpr, NimonyExpr, LengStmt, NimonyStmt, NiflerKind | call operation |
| `(cmd X X*)`             | NimonyStmt, NimonyExpr, NiflerKind | command operation |
| `(range X X)`          | LengOther, NimonyOther | `(range a b)` construct |
| `(ranges (range ...)*)` | LengOther, NimonyOther, NiflerKind | |
| `(gvar D E P T .X)`; `(gvar D P T .X)` | LengStmt, NimonyStmt, NimonySym, LengSym, NifIndexKind | global variable declaration |
| `(tvar D E P T .X)`; `(tvar D P T .X)` | LengStmt, NimonyStmt, NimonySym, LengSym, NifIndexKind | thread local variable declaration |
| `(var D E P .T .X)`; `(var D P T .X)` | LengStmt, NimonyStmt, NimonySym, LengSym, NiflerKind, NifIndexKind | variable declaration; type slot may be omitted when inferred from initializer |
| `(param D E P T .X)`; `(param D P T)` | LengOther, NimonyOther, NimonySym, LengSym, NiflerKind | parameter declaration |
| `(const D E P T .X)`; `(const D P T)` | LengStmt, NimonyStmt, NimonySym, LengSym, NiflerKind, NifIndexKind | const variable declaration |
| `(result D E P T .X)` | NimonySym, NimonyStmt | result variable declaration |
| `(glet D E P T .X)` | NimonyStmt, NimonySym, NifIndexKind | global let variable declaration |
| `(tlet D E P T .X)` | NimonyStmt, NimonySym, NifIndexKind | thread local let variable declaration |
| `(let D E P .T .X)` | NimonySym, NimonyStmt, NiflerKind, NifIndexKind | let variable declaration; type is optional when used in `(unpackflat …)` |
| `(cursor D E P T .X)` | NimonySym, NimonyStmt, NimonyPragma, NifIndexKind | cursor variable declaration |
| `(patternvar D E P T .X)` | NimonySym, NimonyStmt | pattern variable declaration |
| `(typevar D E P .T .X)` | NimonySym, LengOther, NimonyOther, NiflerKind | type variable declaration; constraint `.T` is optional |
| `(staticTypevar D E P T .X)` | NimonySym, LengOther, NimonyOther | value generic parameter: a generic parameter that is a compile-time *value*; the type slot holds the value's plain element type (e.g. `int` for `N: static[int]`), never a `static` wrapper |
| `(staticParam D E P T .X)` | NimonySym, NimonyOther | constant parameter restriction: a term parameter whose call-site argument must be a tier-1 constant expression (literal, `const`, `staticParam`/`staticTypevar` reference, primitive arithmetic); the type slot holds the plain element type (e.g. `int` for `x: static[int]`), never a `static` wrapper. Hexer lowers it to an ordinary `param` |
| `(efld D .X P T .X)`; `(efld D X)` | NimonySym, LengSym, LengOther, NimonyOther, NiflerKind | enum field declaration; slot 2 carries the export marker *or* the compile-time value (may be `.`) |
| `(fld D E P T .X)`; `(fld D P T)` | LengOther, NimonyOther, NimonySym, LengSym, NiflerKind | field declaration |
| `(gfld D E P T .X)` | NimonySym, NimonyOther | guarded field declaration, cannot be accessed outside an `of` branch |
| `(proc D ...)` | LengStmt, NimonyStmt, NimonySym, NimonyType, LengSym, NiflerKind, NifIndexKind | proc declaration |
| `(func D ...)` | NimonyStmt, NimonySym, NimonyType, NiflerKind, NifIndexKind | function declaration |
| `(iterator D ...)` | NimonyStmt, NimonySym, NimonyType, NiflerKind, NifIndexKind | iterator declaration |
| `(converter D ...)` | NimonyStmt, NimonySym, NimonyType, NiflerKind, NifIndexKind | converter declaration |
| `(method D ...)` | NimonyStmt, NimonySym, NimonyType, NiflerKind, NifIndexKind | method declaration |
| `(macro D ...)` | NimonyStmt, NimonySym, NimonyType, NiflerKind, NifIndexKind | macro declaration |
| `(template D ...)` | NimonyStmt, NimonySym, NimonyType, NiflerKind, NifIndexKind | template declaration |
| `(type D ...)` | LengStmt, NimonyStmt, NimonySym, LengSym, NiflerKind, NifIndexKind | type declaration |
| `(block .D X)` | NimonyStmt, NimonySym, NiflerKind | block declaration |
| `(module)` | NimonySym | module declaration |
| `(cchoice X X*)` | NimonyExpr, NimonySym | closed choice |
| `(ochoice X X*)`| NimonyExpr | open choice |
| `(emit X*)` | LengStmt, NimonyStmt, NimonyPragma | emit statement |
| `(asgn X X)` | LengStmt, NimonyStmt, NiflerKind | assignment statement |
| `(keepovf X X)` | LengStmt | keep overflow flag statement |
| `(scope S*)` | LengStmt, NimonyStmt | explicit scope annotation, like `stmts` |
| `(if (elif X X)+ (else X)?)` | LengStmt, NimonyStmt, NiflerKind | if statement header |
| `(when (elif X X)+ (else X)?)` | NimonyStmt, NimonyOther, NiflerKind | when statement header |
| `(elif X X)` | LengOther, NimonyOther, NiflerKind | pair of (condition, action) |
| `(else X)`; `(else .T)` | LengOther, NimonyOther, NiflerKind | `else` action, or the default branch of a Leng discriminated `union` |
| `(typevars (typevar ...)*)` | NimonyOther, NiflerKind | type variable/generic parameters; after sem an entry may also be a `(staticTypevar ...)` |
| `(break .Y)`; `(break)` | LengStmt, NimonyStmt, NiflerKind | `break` statement |
| `(continue .Y)`; `(continue)`; `(continue .X)` | NimonyStmt, NiflerKind, FinalIrKind, LengStmt | `continue` statement. In Leng and the multi-join IR it is a `(loop)` body's last statement, its sole back-edge: `(continue .)` always repeats, `(continue X)` repeats while `X` holds and otherwise leaves the loop. `X` has no effect: no call, no write, no flag read (`ovf`); a load is fine |
| `(for X ... S)` | NimonyStmt, NiflerKind | for statement |
| `(while X S)` | LengStmt, NimonyStmt, NiflerKind| `while` statement |
| `(corofor X S)`; `(corofor X Y)` | NimonyStmt | `for` loop over a `.closure` or `.passive` iterator, from iterinliner to lambdalifting; first child is the iterator call, whose last argument is the address of the loop variable, second child is the loop body. Lambdalifting lays the loop out and leaves `(corofor X Y)` for cps where it starts a `.passive` iterator: `Y` is the pointer to the loop's `system.Join` |
| `(case X (of (ranges...) S)+ (else X)?)` | LengStmt, NimonyStmt, NimonyOther, NiflerKind | `case` statement |
| `(of (ranges ...) S)`; `(of (ranges ...) .T)` | LengOther, NimonyOther, NiflerKind | `of` branch within a `case` statement, or of a Leng discriminated `union` |
| `(lab D)` | LengStmt, LengSym, NimonyStmt, NimonySym, FinalIrKind | label, target of a `jmp` instruction. Also a **Nimony** statement: `xelim` lowers short-circuit `and`/`or` chains to the flat `(if c (jmp L))` / `(lab L)` form (the two-target condition compiler, see `doc/internals/multi_join_ir.md`), which needs a merge label that is not an enclosing region's end — something `(block)`/`(break)` cannot express without one wrapper per merge |
| `(jmp Y)` | LengStmt, NimonyStmt, FinalIrKind | jump/goto instruction. In Nimony IR it is **forward-only and scoped**: it may leave enclosing constructs but never enter one, and it never crosses a scope that owns destructible locals |
| `(ret .X)` | LengStmt, NimonyStmt, NiflerKind | `return` instruction |
| `(yld .X)` | NimonyStmt, NiflerKind | yield statement |
| `(stmts S*)` | LengStmt, NimonyStmt, NimonyOther, NiflerKind | list of statements |
| `(params (param...)*)` | LengType, NimonyOther, NiflerKind | list of proc parameters, also used as a "proc type"; after sem an entry may also be a `(staticParam ...)` |
| `(union (fld ...)*)`; `(union (of ...)+)`; `(union)` | LengType, NimonyPragma | first two are Leng union declarations (untagged, and discriminated from a case object - see `doc/internals/leng-spec.md`), third is the Nimony union pragma |
| `(object .T (fld ...)*)` | LengType, NimonyType, NiflerKind | object type declaration |
| `(enum (efld...)*)` | LengType, NimonyType, NiflerKind | enum type declaration |
| `(proctype .Any (params...) T P)`; `(proctype ...)` | NimonyType, NiflerKind, LengType | Nimony proc type. Slot 0 carries the nilability tag — either a `.` placeholder or one of `(notnil)`, `(nil)`, `(unchecked)`. Leng proc type, same shape as `(proc D ...)` with anonymous name slot (varargs spec; effects/body slots present but unused). |
| `(atomic)` | LengTypeQualifier | `atomic` type qualifier for Leng |
| `(ro)` | LengTypeQualifier | `readonly` (= `const`) type qualifier for Leng |
| `(restrict)` | LengTypeQualifier | type qualifier for Leng |
| `(cppref)` | LengTypeQualifier | type qualifier for Leng that provides a C++ reference |
| `(i INTLIT (importc/importcpp STR)? (header STR)?)` | LengType, NimonyType | `int` builtin type |
| `(u INTLIT ...)` | LengType, NimonyType | `uint` builtin type; size in bits followed by optional attributes (`(importc ...)`, `(header ...)`, etc.) |
| `(f INTLIT (importc/importcpp STR)? (header STR)?)` | LengType, NimonyType | `float` builtin type |
| `(c INTLIT (importc/importcpp STR)? (header STR)?)` | LengType, NimonyType | `char` builtin type |
| `(bool)` | LengType, NimonyType | `bool` builtin type |
| `(void)` | LengType, NimonyType | `void` return type |
| `(ptr T (unchecked)?)`; `(ptr T)` | LengType, NimonyType, NiflerKind | `ptr` type contructor; the `(unchecked)` pragma relaxes nil checking on deref |
| `(array T T)` | LengType, NimonyType | `array` type constructor (element type, index type/range) |
| `(flexarray T)` | LengType | `flexarray` type constructor |
| `(aptr T TQC*)` | LengType | "pointer to array of" type constructor |
| `(cdecl)` | CallConv | `cdecl` calling convention |
| `(stdcall)` | CallConv | `stdcall` calling convention |
| `(safecall)` | CallConv | `safecall` calling convention |
| `(syscall)` | CallConv | `syscall` calling convention |
| `(fastcall)` | CallConv | `fastcall` calling convention |
| `(thiscall)` | CallConv | `thiscall` calling convention |
| `(noconv)` | CallConv | no explicit calling convention |
| `(member)`  | CallConv | `member` calling convention |
| `(nimcall)` | CallConv | `nimcall` calling convention |
| `(inline)` | LengPragma, NimonyPragma, NifIndexKind | `inline` proc annotation |
| `(noinline)` | LengPragma, NimonyPragma | `noinline` proc annotation |
| `(closure)` | NimonyPragma | `closure` proc annotation; not a calling convention anymore, simply annotates a proc as a closure |
| `(attr STR)` | LengPragma | general attribute annotation |
| `(smry EFFECT* (param INT INT PARAMFLAG*)* RESULT?)` | LengPragma | alias-aware function-summary annotation: a partition of the parameters, the result and an implicit "outside" world. Assignments are directed: `obj.field = x` writes the object and reads `x` without identifying them; `x = obj.field` copies the field into `x`'s slot without making `x` an alias of the object. `EFFECT` idents: `writeGlobal`, `readGlobal`, `callsUnknown`, `raises`, `emit` (written first: the body holds an `emit` naming a location, so the optimizer leaves it as written and the inliner keeps it a call). Each `(param INDEX CLS PARAMFLAG*)` carries the parameter index, its partition class `CLS` (parameters with equal `CLS` may alias via pointer/object identity — a bare `p = q`, not a field store/load; `CLS` is the smallest param index in the class) and `PARAMFLAG` idents `reads`/`writes` (the call may read/write through the parameter's reachable graph), `slot` (a `var` parameter whose own binding is reassigned, not just its pointee) and `escapes` (the graph is stored into a global or passed to a callee with no summary). `RESULT` (`result INT (resultEscapes)?`) is the partition class the return value joins — omitted means the result is its own fresh class — and whether that graph escapes. |
| `(varargs T X. STR)`; `(varargs T Y)` | NimonyPragma, NimonyType, LengType | `varargs` type/proc annotation: Nimony carries the element type and an optional transformer symbol (e.g. `` `$` ``); Leng keeps only the element type |
| `(was STR)` | LengPragma | |
| `(selectany)` | LengPragma, NimonyPragma | |
| `(pragmas (pragma ...)*)` | LengOther, NimonyOther, NimonyStmt, NiflerKind | begin of pragma section |
| `(pragmax X (pragmas ...))` | NimonyExpr, NimonyStmt, NiflerKind | pragma expressions |
| `(align X)` | LengPragma, NimonyPragma | |
| `(bits X)`| LengPragma, NimonyPragma | |
| `(vector)` | LengPragma | |
| `(nodecl)` | LengPragma, NimonyPragma | `nodecl` annotation |
| `(incl T X X)` | NimonyStmt | `incl` set operation; first child is the set's element type |
| `(excl T X X)` | NimonyStmt | `excl` set operation; first child is the set's element type |
| `(inc T X X?)` | NimonyStmt | `inc` of an ordinal location; `T` is the location's type, the optional step defaults to 1. A `range` location owes its range, like `x = succ(x, y)`. Lowered to `asgn`/`add` by the hexer |
| `(dec T X X?)` | NimonyStmt | `dec` of an ordinal location; like `inc` |
| `(include X+)` | NimonyStmt, NiflerKind | `include` statement |
| `(import X+)` | NimonyStmt, NiflerKind | `import` statement |
| `(importas X X)` | NimonyStmt, NiflerKind | `import as` statement |
| `(fromimport X X+)` | NimonyStmt, NiflerKind | `from import` statement |
| `(importexcept X X+)` | NimonyStmt, NiflerKind | `importexcept` statement |
| `(export X+)` | NimonyStmt, NiflerKind, NifIndexKind | `export` statement |
| `(fromexport X X+)` | NifIndexKind | specific exported symbols from a module |
| `(exportexcept X X+)` | NimonyStmt, NiflerKind, NifIndexKind | `exportexcept` statement |
| `(comment ...)` | NimonyStmt, NiflerKind | `comment` statement; also used as a variadic trailer for module metadata |
| `(discard .X)` | LengStmt, NimonyStmt, NiflerKind | `discard` statement; optional expression to discard |
| `(try X (except .X X)* (fin S)?); (try S S S)` | LengStmt, NimonyStmt, NiflerKind | `try` statement |
| `(raise .X)` | LengStmt, NimonyStmt, NiflerKind | `raise` statement; bare `(raise .)` re-raises the in-flight exception (only valid inside an `except` block) |
| `(onerr S X+)` | LengStmt | error handling statement |
| `(raises ...)` | LengPragma, NimonyPragma | proc annotation; optional list of exception types the proc may raise |
| `(errs)` | LengPragma | proc annotation |
| `(static T)`; `(static)`; `(static X)` | LengPragma, NimonyType, NimonyExpr, NiflerKind | `static` type or annotation; as an expression, `static(expr)` evaluates `expr` at compile time |
| `(ite X S .S S? STR_LIT?)` | ControlFlowKind, FinalIrKind, LengStmt | if-then-else, optionally followed by `join` information and by a label. The multi-join IR and `controlflow.nim` use the three-child form, whose else-part may be `.`; the `join` slot is Leng's |
| `(loop S)` | FinalIrKind, LengStmt | loop; the body ends in `(continue .X)`, its sole back-edge, and every forward exit is a `(jmp …)` to a label after the loop |
| `(v X INT_LIT)` | FinalIrKind | `versioned` locations |
| `(etupat X INT_LIT)` | FinalIrKind | tupat expression for error handling |
| `(unknown X)` | FinalIrKind | location's contents is unknown at this point |
| `(jtrue Y+)` | FinalIrKind, LengStmt | set variables v1, v2, ... to `(true)`; hint this should become a jump |
| `(mflag D)` | FinalIrKind, LengStmt, LengSym | declare a new **materialized** control flow flag `D` of type `bool` initialized to `false` |
| `(vflag D)` | FinalIrKind, LengStmt, LengSym | declare a new **virtual** control flow flag `D` of type `bool` initialized to `false` |
| `(either Y INT_LIT+)` | NimonyOther | `either` construct to combine location versions |
| `(join Y INT_LIT INT_LIT INT_LIT)` | NimonyOther | `join` construct inside `ite` |
| `(graph Y)` | ControlFlowKind | disjoint subgraph annotation |
| `(forbind ...)` | ControlFlowKind | bindings for a `for` loop but the loop itself is mapped to gotos |
| `(kill Y)` | ControlFlowKind, FinalIrKind | some.var is about to disappear (scope exit) |
| `(unpackflat ...)` | NimonyOther, NiflerKind | unpack into flat variable list |
| `(unpacktup ...)` | NimonyOther, NiflerKind | unpack tuple |
| `(callargs X*)` | NimonyOther | grouped call arguments in a for-loop plugin input |
| `(forcall <name> (callargs X*) (unpackflat ...) S)` | NimonyOther | for-loop plugin input: the iterator name, grouped call arguments, loop variables, and the loop body |
| `(unpackdecl .X (unpacktup ...) T?)` | NimonyStmt, NiflerKind | unpack var/let/const declaration |
| `(except .X X)` | NimonyOther, NiflerKind | except subsection |
| `(fin S)` | NimonyOther, NiflerKind | finally subsection |
| `(tuple (fld ...)* <or> T*)` | NimonyType, NiflerKind | `tuple` type |
| `(closureTuple T T)` | NimonyType | internal lifted-closure tuple type: `(closureTuple <proctype> (ref RootObj))`. Structurally a two-element tuple — a function pointer plus its environment — but tagged distinctly so lambda lifting and the coroutine transform can recognize an *already lifted* closure/iterator value by its tag instead of by probing a plain `(tuple ...)`. Produced by `hexer`'s `lambdalifting`/`coro_transform`/`cps` only; `lengcgen` lowers it to an ordinary Leng `(tuple ...)` |
| `(onum (efld...)*)` | NimonyType | enum with holes type |
| `(anum (efld...)*)` | NimonyType | sum type discriminator enum ("auto enum") |
| `(ref T (unchecked)?)` | NimonyType, NiflerKind | `ref` type; the `(unchecked)` pragma relaxes nil checking on deref |
| `(mut T)` | NimonyType, NiflerKind | `mut` type |
| `(out T)` | NimonyType, NiflerKind | `out` type |
| `(lent T)` | NimonyType | `lent` type |
| `(sink T)` | NimonyType | `sink` type |
| `(owned T)` | NimonyType | `owned` type: the unique owning edge of a `ref` or closure (RFC #575) |
| `(nilt)` | NimonyType | `nilt` type |
| `(concept .X .X .T? D S*)` | NimonyType, NiflerKind | `concept` type: two reserved slots, optional parent concepts (`.` / sym / `(and ...)`), a `Self` typevar `D`, and the concept body statements `S*` (body may be empty when parents are present) |
| `(distinct T)` | NimonyType, NiflerKind | `distinct` type |
| `(itertype .Any (params...) T P)`; `(itertype ...)` | NimonyType, NiflerKind | Nimony iterator type — first-class closure-iterator value at the type level. Shape mirrors `(proctype ...)`: slot 0 carries the nilability tag (`.` placeholder or one of `(notnil)`, `(nil)`, `(unchecked)`); remaining slots are params, return type, pragmas. |
| `(rangetype T X X)` | NimonyType | `rangetype` type |
| `(uarray T)` | NimonyType | `uarray` type |
| `(set T)` | NimonyType | `set` type |
| `(auto)` | NimonyType | `auto` type |
| `(symkind UNUSED)` | NimonyType | `symkind` type |
| `(typekind UNUSED)` | NimonyType | `typekind` type |
| `(typedesc T)` | NimonyType | `typedesc` type |
| `(untyped)` | NimonyPragma, NimonyType | `untyped` type |
| `(typed)` | NimonyType | `typed` type |
| `(cstring X? (importc/importcpp STR)? (header STR)?)` | NimonyType | `cstring` type; optional first child is the string literal used in a `cstring"…"` generalized string; further attributes carry importc/header overrides inlined from `{.importc.}` aliases |
| `(pointer (nil)? (importc/importcpp STR)? (header STR)?)` | NimonyType | `pointer` type; the optional `(nil)` annotation marks a nilable pointer; further attributes carry importc/header overrides inlined from `{.importc.}` aliases |
| `(ordinal)` | NimonyType | `ordinal` type |
| `(magic X)` | NimonyPragma | `magic` pragma; argument is the magic's name as string literal or ident (e.g. `"Bool"`, `HoleyEnum`) |
| `(importc X)` | NimonyPragma, LengPragma | `importc` pragma |
| `(importcpp X)` | NimonyPragma, LengPragma | `importcpp` pragma |
| `(dynlib X)` | NimonyPragma, LengPragma | `dynlib` pragma; on a Leng decl: static import library of an `importc` proc (native backend): the declaration binds through the image's import table instead of a runtime loader stub |
| `(exportc X)` | NimonyPragma, LengPragma | `exportc` pragma |
| `(header X)` | NimonyPragma, LengPragma | `header` pragma |
| `(threadvar)` | NimonyPragma | `threadvar` pragma |
| `(global)` | NimonyPragma | `global` pragma |
| `(discardable)` | NimonyPragma | `discardable` pragma |
| `(noreturn)` | NimonyPragma | `noreturn` pragma |
| `(borrow)` | NimonyPragma | `borrow` pragma |
| `(noSideEffect)` | NimonyPragma | `noSideEffect` pragma |
| `(nodestroy)` | NimonyPragma | `nodestroy` pragma |
| `(lifted)` | NimonyPragma | the lifter generated this hook (a *derived* hook, `lifter.genProcDecl`); a written hook, or an instance of one, has no `(lifted)`. Never written by the user |
| `(plugin X)` | NimonyPragma | `plugin` pragma |
| `(bycopy)` | NimonyPragma | `bycopy` pragma |
| `(byref)` | NimonyPragma | `byref` pragma |
| `(noinit)` | NimonyPragma | `noinit` pragma |
| `(requires X)` | NimonyPragma | `requires` pragma |
| `(ensures X)` | NimonyPragma | `ensures` pragma |
| `(assume X)` | NimonyPragma, NimonyStmt, FinalIrKind | `assume` pragma/annotation |
| `(assert X)` | NimonyPragma, NimonyStmt, FinalIrKind | `assert` pragma/annotation |
| `(invariant X)` | NimonyPragma, NimonyStmt, FinalIrKind | `invariant` pragma: a loop invariant, the first statement of a loop body |
| `(build X)`; `(build STR STR STR)`; `(build STR STR STR STR)` | NimonyPragma, NifIndexKind | `build` pragma; in the index, each `(tup …)` entry is `(lang source flags [objectName])` for a `compile`d file, or `(builder tool args [linkflags])` for a `build` backend |
| `(feature STR)` | NimonyPragma | `feature` pragma |
| `(string)` | NimonyPragma | `string` pragma |
| `(view)` | NimonyPragma | `view` pragma |
| `(establishesBorrow)` | NimonyPragma | `establishesBorrow` pragma: the routine's result borrows from its first parameter. `let v = f(x)` then starts a borrow of `x` that lasts until `v` dies, so `x` cannot be mutated or passed to a `var` parameter in between. This is what carries the borrow across the call boundary for view constructors such as `toOpenArray`, whose bodies build the view out of a raw pointer the borrow checker cannot follow. |
| `(incompleteStruct)` | NimonyPragma | `incompleteStruct` pragma |
| `(quoted X+)` | NimonyExpr, NiflerKind | name in backticks |
| `(hderef X)` | NimonyExpr | hidden pointer deref operation |
| `(ddot X Y INTLIT STRLIT?)` | NimonyExpr | deref dot: expression, field symbol, field index; optional trailing `STRLIT` is the same *access token* described on `(dot ...)` — names the module the private-field access was written in, which is what a re-check judges it against. |
| `(haddr X)` | NimonyExpr, LengExpr | hidden address: an address the COMPILER took to bind a location, not one the user asked for. `derefs.nim` inserts it wherever a `var`/`out` parameter needs the argument's location. It survives into Leng — where `(addr X)` is the user's `addr` — because the two mean different things to a consumer: `(addr x)` says "x's address is a value now", so x must have one, while `(haddr x)` says only "the callee wants x's *location*". An `(instr …)` operand slot whose row is `inout` can therefore bind the local's home directly instead of forcing it to memory. Everywhere else it lowers exactly like `(addr X)` |
| `(newref T X?)` | NimonyExpr | Nim's `new` magic proc that allocates a `ref T`; optional initializer expression |
| `(newobj T (kv Y X)*)` | NimonyExpr | new object constructor |
| `(tup X+)` | NimonyExpr, NiflerKind | untyped tuple constructor |
| `(tupconstr T X+)` | NimonyExpr | tuple constructor |
| `(setconstr T X*)` | NimonyExpr | set constructor |
| `(tabconstr X*)` | NimonyExpr, NiflerKind | table constructor |
| `(ashr T X X)` | NimonyExpr | |
| `(baseobj T INTLIT X)` | NimonyExpr, LengExpr | object conversion to base type |
| `(hconv T X)` | NimonyExpr | hidden basic type conversion |
| `(dconv T X)` | NimonyExpr | conversion between `distinct` types |
| `(callstrlit X+)` | NimonyExpr, NimonyStmt, NiflerKind | |
| `(infix X X X ...)` | NimonyExpr, NimonyStmt, NiflerKind | infix call form kept verbatim inside unsem'd bodies: operator followed by two or more operands (extra args come from default parameters, e.g. `s $ 80` → `` `$`(s, 80, defaultReplacement) ``) |
| `(prefix X X)` | NimonyExpr, NimonyStmt, NiflerKind | prefix call form kept verbatim inside unsem'd bodies: operator followed by single operand |
| `(hcall X*)` | NimonyExpr, NimonyStmt | hidden converter call |
| `(compiles X)` | NimonyExpr | |
| `(declared X)` | NimonyExpr | |
| `(defined X+)` | NimonyExpr, LengExpr | `defined(x)`; in Leng (and in Nimony under `.feature: "totalWhens"`) `(defined "linux" "bsd")`: true if one of the string literals is a platform fact (`--os`, `--cpu`, `--plat`). The code generator collapses an `ite` over it to the taken arm |
| `(astToStr X)` | NimonyExpr | converts AST to string |
| `(bindSym X)` | NimonyExpr | hygienic symbol reference inside a macro body: at sem time, resolves the string-literal argument in the macro's *definition* scope and replaces the call with a `(call newSymNode "<full-sym-name>")` so the plugin emits a NIF Symbol token that bypasses call-site lookup |
| `(bindSymName X)` | NimonyExpr | plugin-side cousin of `bindSym`: at sem time, resolves the string-literal argument in the surrounding module's *definition* scope and replaces the call with a `StringLit` carrying the fully-qualified symbol name. Plugin authors feed the resulting string to `addSymUse(builder, name)` so the emitted NIF contains a resolved `Symbol` token. |
| `(instanceof X T)` | NimonyExpr | only-fans operator for object privilege checking |
| `(proccall  X X*)` | NimonyExpr | like the `call` tag but always a static call (no dynamic method) dispatch |
| `(high X)` | NimonyExpr | |
| `(low X)` | NimonyExpr | |
| `(typeof X X)` | NimonyExpr, NiflerKind | `typeof` operation for accessing the type of an expression |
| `(unpack)` | NimonyExpr | magic varargs expansion — see *Tuple Unpacking* section below |
| `(fields T X X?)` | NimonyExpr | fields iterator |
| `(fieldpairs T X X?)` | NimonyExpr | fieldPairs iterator |
| `(enumtostr X)` | NimonyExpr | `$` of an enum value `X`. Sem keeps it, `expreval` folds it, and hexer's `desugar` turns it into a call of the enum type's `$`, which it generates under the instantiation name `` `dollar.0.I<key>.<module> `` so DCE keeps one copy program-wide |
| `(ismainmodule)` | NimonyExpr | |
| `(instantiationinfo)` | NimonyExpr | the call site as a `(filename, line, column)` tuple; inside a template body, the site of the template call |
| `(defaultobj T)` | NimonyExpr | |
| `(defaulttup T)` | NimonyExpr | |
| `(defaultdistinct T)` | NimonyExpr | |
| `(delay X X*)` | NimonyExpr | `delay(fn args)` builtin for delayed continuation creation |
| `(delay0)` | NimonyExpr | `delay()` no-arg: capture current coroutine's own continuation |
| `(suspend)` | NimonyExpr | `suspend()` magic proc: parks the coroutine and returns Continuation(nil, env) |
| `(expr XS+ X)` | NimonyExpr, NiflerKind | |
| `(do (params...)+ T X)` | NimonyExpr, NiflerKind | `do` expression |
| `(arrat X X X? X?)` | NimonyExpr | two optional exprs: `high` boundary and the `low` boundary (if != 0) |
| `(tupat X X)` | NimonyExpr | |
| `(plusset T X X)` | NimonyExpr | |
| `(minusset T X X)` | NimonyExpr | |
| `(mulset T X X)` | NimonyExpr | |
| `(xorset T X X)` | NimonyExpr | |
| `(eqset T X X)` | NimonyExpr | |
| `(leset T X X)` | NimonyExpr | |
| `(ltset T X X)` | NimonyExpr | |
| `(inset T X X)` | NimonyExpr | |
| `(card T X)` | NimonyExpr | |
| `(succ T X X?)` | NimonyExpr | successor of an ordinal of type `T`, the optional step defaults to 1; for a `range` `T` the result owes `T`'s range. Lowered to `add` by the hexer |
| `(pred T X X?)` | NimonyExpr | predecessor; like `succ` |
| `(emove X)` | NimonyExpr | |
| `(destroy X)` | NimonyExpr, HookKind | |
| `(dup X)` | NimonyExpr, HookKind| |
| `(copy X X)` | NimonyExpr, HookKind | |
| `(wasmoved X)` | NimonyExpr, HookKind | |
| `(sinkh X X)` | NimonyExpr, HookKind | |
| `(trace X X)` | NimonyExpr, HookKind | |
| `(errv)` | LengExpr | error flag for Leng |
| `(staticstmt S)` | NimonyStmt, NiflerKind | `static` statement |
| `(bind Y+)` | NimonyStmt, NiflerKind | `bind` statement |
| `(mixin Y+)` | NimonyStmt, NiflerKind | `mixin` statement |
| `(using (params...)+)` | NimonyStmt, NiflerKind | `using` statement |
| `(asm X+)` | NimonyStmt, NiflerKind | `asm` statement |
| `(defer X)` | NimonyStmt, NiflerKind | `defer` statement |
| `(index (build ...))` | NifIndexKind | index section |
| `(inject)` | NimonyPragma | `inject` pragma |
| `(gensym)` | NimonyPragma | `gensym` pragma |
| `(dirty)` | NimonyPragma | `dirty` pragma |
| `(error X?)` | NimonyPragma | `error` pragma |
| `(report X)` | NimonyPragma | `report` pragma |
| `(tags X)` | NimonyPragma | `tags` effect annotation |
| `(deprecated X?)` | NimonyPragma | `deprecated` pragma |
| `(sideEffect)` | NimonyPragma | explicit `sideEffect` pragma |
| `(keepOverflowFlag)` | NimonyPragma | keep overflow flag |
| `(semantics STR)` | NimonyPragma | proc with builtin behavior for expreval |
| `(inheritable)` | NimonyPragma | `inheritable` pragma |
| `(base)` | NimonyPragma | `base` pragma (currently ignored) |
| `(pure)` | NimonyPragma | `pure` pragma (currently ignored) |
| `(final)` | NimonyPragma | `final` pragma |
| `(acyclic)` | NimonyPragma | `acyclic` pragma (currently ignored) |
| `(pragma D X*)` | NimonyPragma | `pragma` pragma: a custom pragma attached to a declaration, naming the `{.pragma.}` template it resolved to, followed by its arguments exactly as written (they are `untyped`, so they are preserved unchecked) |
| `(internalTypeName T)` | NimonyExpr | returns compiler's internal type name |
| `(internalFieldPairs T X)` | NimonyExpr | variant of fieldPairs iterator returns compiler's internal field name |
| `(failed X)` | NimonyExpr | used to access the hidden failure flag for raising calls |
| `(is X T)` | NimonyExpr | `is` operator |
| `(envp T Y)` | NimonyExpr | `envp.Y` field access to hidden `env` parameter which is of type `T` |
| `(packed)`   | LengPragma, NimonyPragma | `packed` pragma |
| `(passive)`  | NimonyPragma | `passive` pragma |
| `(push P)`   | NimonyPragma | `push` pragma |
| `(callConv X)` | NimonyPragma | `callConv` pragma for setting calling convention |
| `(pop)`      | NimonyPragma | `pop` pragma |
| `(passL X)`  | NimonyPragma | `passL` pragma adds options to the backend linker |
| `(passC X)`  | NimonyPragma | `passC` pragma adds options to the backend compiler |
| `(methods (kv STR Y)+)`  | NimonyPragma | `methods` pragma lists vtable methods for a type |
| `(size X)`  | NimonyPragma | `size` pragma for setting the byte size of a type |
| `(uncheckedAccess)` | NimonyPragma | `uncheckedAccess` marker; only valid inside `{.cast(uncheckedAccess).}:` pragma blocks (allows for obj.guardedField outside of an `of` branch) |
| `(uncheckedAssign)` | NimonyPragma | `uncheckedAssign` marker; only valid inside `{.cast(uncheckedAssign).}:` pragma blocks (ignored for Nim compat) |
| `(profiler X)` | NimonyPragma | `profiler` pragma; accepted for Nim source compatibility, semantically ignored |
| `(stacktrace X)` | NimonyPragma | `stackTrace` pragma; accepted for Nim source compatibility, semantically ignored |
| `(gcsafe)` | NimonyPragma | `gcsafe` pragma; accepted for Nim source compatibility, semantically ignored |
| `(used)` | NimonyPragma | `used` pragma: exempts a let/var/const local from the unused check; sem also puts it on the locals a template expansion declares |
| `(compile X)`; `(compile X X)`; `(compile (tup X X))` | NimonyPragma | `compile` pragma (Nim-compatible): compile a foreign C/C++/ObjC source and link its object; the source language is inferred from the file extension, e.g. `.m` → Objective-C. Every argument is a constant string expression; the tuple form is `(pattern, objectPattern)` |
| `(bundle STR STR)`; `(bundle STR STR STR)` | NimonyPragma, NifIndexKind | `bundle` pragma: a custom linker command override `(builder, tool[, args])`; the `tool` is built on demand by `builder` and replaces the final link step, consuming the project's link manifest |
| `(toClosure X)` | NimonyExpr | converts non closure proc to closure proc |
| `(sync)` | NimonyPragma | `sync` routine pragma: the routine may operate on a shared global (or a field of one) passed to one of its `var`/`ptr` parameters; inside its body those parameters are themselves only usable as such arguments to other `.sync` routines |
| `(assumeSync)` | NimonyPragma | `assumeSync` marker; only valid inside `{.cast(assumeSync).}:` pragma blocks (the block may access shared globals freely) |
| `(instruction STR)` | NimonyPragma, LengPragma | target-pinned instruction annotation; the argument is an opcode NAME from `lib/intrinsics`'s `IntrinsicOp`, spelled as a string literal (`{.instruction: "bsf".}`). A string, not an ident: the name is data resolved by table lookup, it is never subject to scope or overload resolution, and an ident would additionally have to dodge Nim's keywords. The proc is a *declaration* of one machine instruction: calls to it become `(instr …)`, never an ABI call. Its signature spelling is dictated by the row's operand roles and checked at the declaration |
| `(intrinsic STR)` | NimonyPragma, LengPragma | portable-intrinsic annotation; like `instruction` (same string-literal argument) but the opcode is target-neutral and may expand to any number of instructions (`copyMemIns`, `AtomicFetchAdd`, …). Its signature is unified against the row's shape at the declaration |
| `(instr SYM X*)` | LengExpr, LengStmt | intrinsic/instruction application. Typed exactly like `(call SYM X*)` — `SYM`'s params and return type drive everything — but a distinct tag, so a consumer sees "not an ABI call" from the tag alone. `SYM` must carry `(instruction …)` or `(intrinsic …)`. Selection-final: no pass may substitute a different opcode |
| `(register STR)` | NimonyPragma, LengPragma | pins a parameter, result or local to a named machine register (`{.register: "rdi".}`). In an `{.assembler.}` proc this is an *assertion* the back end verifies; in an ordinary proc it is a hard pin the register allocator honours |
| `(stack)` | NimonyPragma, LengPragma | pins a local to a stack slot rather than a register (`{.stack.}`) — the memory counterpart of `(register …)` |
| `(assembler)` | NimonyPragma, LengPragma | the `{.assembler.}` **proc pragma** (no children): every construct in the body maps one-to-one to assembler, in source order, with no temporaries invented and no operand materialised. The back end (arkham) owns that checking — see `nativenif/doc/intrinsics.md` §8. Spelled `assembler` rather than `asm` because Nim's parser reads a pragma entry as an expression and so cannot accept a keyword there; it is unrelated to the `(asm X+)` statement |
| `(deferexpansion)` | NimonyOther | emitted by a template *plugin* as its entire output to say "I cannot answer while the argument still contains type variables — ask me again after instantiation". The compiler then parks the sem-checked call in the tree as `(pluginCall <template> <args>…)` instead of replacing it with an expansion. `subsGenericProc` substitutes into it like any other tree, and the instantiation's re-sem turns it back into a call, which drives the plugin again with concrete arguments. Rejected (a hard error) when no argument contains a generic parameter, which is what makes the retry well-founded |
| `(needtypes SYM+)` | NimonyOther | emitted by a template *plugin* as its entire output to ask the compiler for the declarations of the named symbols. The compiler appends them to the plugin's second input (`loadTypeDefinitions()`) and runs the plugin again. This is how a plugin resolves a nominal type: it arrives in the main input as an opaque `Symbol`, and a plugin runs in its own process with no way to look it up. Only what is asked for is shipped, so a plugin that never asks pays nothing. Requesting a symbol that was already provided is a hard error, which is what bounds the loop |
| `(alwaysInline)` | LengPragma, NimonyPragma | the `{.alwaysInline.}` proc pragma: splice this proc at every call site, unconditionally — no size bound, no per-call-site score. Unlike `(inline)`, which is an *emission* annotation the inlining policy deliberately ignores, this one overrides the policy. It is the author asserting what a token count cannot see: typically "my hot path is two instructions and the bulk is a cold tail behind a `(noinline)` callee". Only the recursion guard still applies — that is termination, not heuristics |
| `(naked)` | NimonyPragma, LengPragma | the `{.naked.}` **proc pragma** (no children): emit NO prologue and NO epilogue — the proc never touches SP, so on entry SP still points straight at the return address the `call` pushed. That is the one thing an ordinary proc cannot observe about its caller, and it is what lets `getStackTrace` seed a stack walk with a frame it did not create. Only legal together with `(assembler)`: without a frame there is nowhere to spill, so every location must already be declared. The back end (arkham) owns the checking |
| `(interrupt STR)` | NimonyPragma, LengPragma | the `{.interrupt: "SysTick".}` **proc pragma**: this routine is the handler for the named exception or interrupt, and the back end installs its address in the interrupt table. WHICH names exist is a target question — arkham's, exactly as for `(register)` — so sem checks only what is true of every part: a handler is invoked by hardware, which passes no arguments and has nowhere to put a result, so the routine must take no parameters and return nothing. It is also a DCE ROOT: nothing in the program calls it, it is reached only through the table, and without that it is deleted and the device silently never responds. The C and LLVM backends refuse it — they have no interrupt table to install anything into, and `{.exportc.}` is what binds a handler by name against a vendor startup file. On x86-64 there is no table to install into — the kernel builds its IDT at run time from the handlers' addresses — so there the name selects only the FRAME the handler finds: whether the CPU pushed an error code (`GP`, `PF`, … versus `BP`, `UD`, …, `irq`; see nativenif's `doc/internals/x64_efi.md`) |
| `(constref)` | LengPragma | **parameter** pragma marking a pointer that `lengcgen.maybeByConstRef` introduced for a source-level BY-VALUE parameter (`sizeof.passByConstRef`, which excludes `sink`/`var`/`out`). It records provenance, and the useful consequence is that nothing writes through this pointer — not because the body was analysed, but because that is the precondition under which passing by reference was legal at all. `funcsummary` therefore keeps such a parameter's `writes` effect clear even when the body sets `callsUnknown`, which otherwise forces every parameter to "may write". **Not** a claim that the pointee is immutable: another alias may write the same object (`f(x, addr x)`, or a global the callee mutates), so it must never license moving a load across an unrelated store |
| `(dependency STR+)` | NifIndexKind | the files a compile-time computation READ, so that a later build knows to redo it. nimsem writes it into the module's `.s.deps.nif` (`semmain.writeNewDepsFile`) from two sources: what a *plugin* reported through `plugins.dependsOn` and the file `slurp`/`staticRead` folded. A plugin hands the list back as a leading top-level tree of its output, a sibling of the output proper next to `(unusedname …)`; `semos.runPlugin` peels both off, so neither ever reaches the sem tree, and the same list read out of a cached output tells it when the memo is stale. `deps.nim` reads the previous build's list back and makes the files extra inputs of the module's `nimsem` node. Paths are absolute and name only files that existed when the producer ran. Naming a *directory* tracks add/remove of its direct entries and nothing else, because that is all a directory mtime says |
| `(pluginCall Y X+)` | NimonyExpr, NimonyType | the parked form of a **deferred plugin call**: a `.plugin` template invocation that answered `(deferexpansion)` because its arguments still mention type variables. `Y` is the template symbol, the rest are its sem-checked arguments. Having its own tag is what keeps it apart from the three other meanings of `(at …)` — subscript, explicit generic instantiation, generic type invocation — none of which a pass has to probe for any more. Whether it stands for a TYPE or a VALUE is deliberately NOT in the node: the template's declared return type says, `typedesc` meaning a type and anything else (`untyped` included) meaning a value |
| `(importjs STR)` | NimonyPragma, LengPragma | the `{.importjs.}` **proc pragma**: a bodyless proc whose argument is the raw JavaScript splice template, in Nim 2's language (`#` consumes the next operand, `$1`/`$#` name the proc, `$$` a literal `$`, `@` spreads the operands left) so the existing `lib/js` binding declarations port verbatim. The template rides into the decl unchanged and is forwarded across Leng for the JS back end to splice at the call site; the C and native back ends have no lowering for it and reject the pragma. |
| `(link X)`; `(link STR+)` | NimonyPragma, NifIndexKind | `link` pragma (Nim-compatible): link a prebuilt object file or static library into the program; the argument is a constant string expression naming a path relative to the pragma's file (`.o` is appended when it has no extension). In the index, the absolute paths of every `link`ed file of the module |
| `(intdefine STR?)` | NimonyPragma | `intdefine` pragma (Nim-compatible): on a `const`, the command line may override the written initializer. The key is the constant's name, or the optional string literal when one is given; `-d:key=42` then supplies the value, which is parsed as an integer literal and re-semchecked against the constant's declared type, so a narrower type still range-checks |
| `(booldefine STR?)` | NimonyPragma | `booldefine` pragma (Nim-compatible): like `intdefine`, but the value is a boolean. A bare `-d:key` means `true`; `on`/`off` and `1`/`0` are accepted alongside `true`/`false` |
| `(strdefine STR?)` | NimonyPragma | `strdefine` pragma (Nim-compatible): like `intdefine`, but the value is taken verbatim as a string literal |
| `(enableTrace)` | NimonyPragma | `{.enableTrace.}` statement in the body of a memory management runtime's `nimTraceRef`: the runtime collects cycles, so the compiler lifts `=trace` and hooks refs for it (see `lib/std/system/orc.nim`) |
| `(linearObligation X I STR?)` | NimonyPragma | `{.linearObligation(x, i).}` or `{.linearObligation(x, i, "reason").}` statement: from here to the end of its statement list, `x` may only be written element-wise, at `x[i]` or `x[i ± c]` for an integer literal `c`, with one offset, through built-in indexing or a `system.linear` accessor; once `x` is written, no other element of it may be read. `derefs` reports a violation, with the reason, and drops the statement. The `std/parfor` plugin emits it for the variables a parallel `for` body shares: `derefs` knows the `var` parameters and `var T` results it cannot see |
| `(canFormCycles T)` | NimonyExpr | `canFormCycles(T)`: does the cycle collector trace through a value of type `T` (it owns a ref that can be part of a cycle)? Folded to `(true)`/`(false)` by `derefs`, with the lifter's own `needsTrace`; always false unless the runtime says `{.enableTrace.}`. Containers that own their buffer through a raw pointer use it to fence structural changes against a concurrent collector (`seq`, `--mm:yrc`) |
| `(always S*)` | LengStmt, NimonyStmt | the statements of one replicated `finally` section: the eraiser emits one `(always …)` per way out of a `try`, so each copy stays recognizable as "runs on every path" after the `try` itself is gone. Like `stmts`, it opens no scope. Currently pure meta information: `lengcgen` emits its statements unwrapped, so `lengc`/`arkham` never see it. It is meant for checking that every path destroys a value and, later, for precise stack unwinding that runs custom logic |
| `(supportsCopyMem T)` | NimonyExpr | `supportsCopyMem(T)`: can a value of type `T` be moved and copied as its bytes, i.e. has it no hooks at all (no `=destroy`, `=dup`, `=copy`, nothing owned through a `ref`, `string`, `seq` or closure)? Raw pointers do not count. Folded to `(true)`/`(false)` by `derefs`, with the lifter's own `isTrivial`. `std/channels` uses it to keep values that own heap memory off a `Writer` that may leave the process |
| `(optionkey STR)` | NifIndexKind | the options a module's sem output was made with: a digest of the frontend's option key (`deps.addFrontendKey`) and, for a module outside the stdlib cache, of the current directory and the search paths (`deps.optionKey`), passed to nimsem as `--optionkey:` and recorded in the module's `.s.deps.nif` (`semmain.writeNewDepsFile`). `deps.nim` reads it back and forces a re-sem of the module when the build's options give another digest (`doc/internals/ic.md`, rule 4) |
| `(warning STR STR)` | NifIndexKind | a warning about a module: its name (`Deprecated`) and its text; the node's line info is its position. nimsem writes it into the module's `.s.deps.nif` (`semmain.writeNewDepsFile`) and the driver prints the warnings of all modules after the frontend (`deps.reportWarnings`) as `--warning` and `--warningAsError` ask for, so a build that reuses a module's sem output repeats its warnings |
| `(hasView)` | NimonyPragma | `hasView` pragma, internal: added by sem to a nominal type that holds a view by value without being one (`semdecls.markHasView`). The borrow rules treat such a type as a view, but unlike `.view` a `var` of it is an ordinary pointer: its non-view fields can be written |

### unpackflat, unpacktup, unpackdecl

Tuple unpacking in Nim can appear in two contexts: variable declarations and `for` loop variables. NIF uses three distinct tags to encode these.

**`(unpackdecl VALUE (unpacktup DECL+) TYPE?)`** — a `var`/`let`/`const` statement that destructures a tuple:

```nim
let (a, b) = someTuple
```

becomes:

```
(unpackdecl (call ...) (unpacktup
  (let a.0 ... ...)
  (let b.0 ... ...)))
```

`VALUE` is the tuple expression evaluated once. Each `DECL` inside `unpacktup` is an ordinary variable declaration whose initializer is synthesized as a field access into `VALUE`.

In the parsed form (`nim-parsed`) a type written after the names follows the `unpacktup`, as written: `let (a, b): T = x` is `(unpackdecl x (unpacktup ...) T)`, and so is a nested `(a, b): T` (with `.` for its value). Sema types `VALUE` as `T`, so each name gets its part of it.

**`(unpackflat VAR+)`** — a flat list of loop variables in a `for` statement that unpacks a tuple-yielding iterator:

```nim
for a, b in items(pairSeq):
```

becomes:

```
(for (unpackflat a.0 b.0) (call ...) ...)
```

The variables inside `unpackflat` are plain symbol references, not full declarations. The for-loop body receives `a` and `b` as separate locals bound to successive tuple fields.

## Compile-time reflection on types.
##
## Nim 2 implemented these as `{.magic: "TypeTrait".}` procs, i.e. as compiler
## built-ins. Nimony implements them as ordinary **template plugins**: the
## compiler hands the plugin the argument type as NIF, the plugin transforms
## that tree, and the result is re-checked in type position. Nothing here is
## known to the compiler, except `canFormCycles`, which only the compiler's
## hook lifter can answer.
##
## A plugin runs in its own process and so cannot resolve a symbol on its own.
## It does not have to: it asks. When the plugin meets a nominal type it has not
## been given, it returns `needTypes(sym)`, the compiler appends that
## declaration to its second input and runs it again. Nothing is shipped that
## was not asked for.
##
## Unstable API.

template distinctBase*[T](t: typedesc[T]): typedesc {.plugin: "deps/typetraits".}
  ## Returns the base type for `distinct` types, or the type itself otherwise.
  ## Peels every `distinct` layer; see `distinctBaseShallow` for a single step.
  ##
  ## .. code-block:: nim
  ##   type MyInt = distinct int
  ##   type MyOtherInt = distinct MyInt
  ##   var a: distinctBase(MyOtherInt)  # int

template distinctBaseShallow*[T](t: typedesc[T]): typedesc {.plugin: "deps/typetraits".}
  ## Like `distinctBase` but removes only the immediate `distinct` layer.
  ## (Nim 2 spelled this `distinctBase(T, recursive = false)`.)
  ##
  ## .. code-block:: nim
  ##   type MyInt = distinct int
  ##   type MyOtherInt = distinct MyInt
  ##   var a: distinctBaseShallow(MyOtherInt)  # MyInt

template genericHead*[T](t: typedesc[T]): typedesc {.plugin: "deps/typetraits".}
  ## Accepts an instantiated generic type and returns its uninstantiated form.
  ## It is a compile-time error if `T` is not a generic instance.
  ##
  ## .. code-block:: nim
  ##   type Foo[T] = object
  ##   var x: genericHead(Foo[int])[float]   # Foo[float]

func canFormCycles*[T](t: typedesc[T]): bool {.magic: "CanFormCycles", noSideEffect.}
  ## Does the cycle collector trace through a value of type `T`, i.e. does it
  ## own a ref that can be part of a cycle? Always false unless the memory
  ## management runtime collects cycles. A container that owns its buffer
  ## through a raw pointer and gives it a `=trace` uses this to fence
  ## structural changes against a concurrent collector (see `seq`).

func supportsCopyMem*[T](t: typedesc[T]): bool {.magic: "SupportsCopyMem", noSideEffect.}
  ## Can a value of type `T` be moved and copied as its bytes: it has no
  ## hooks at all, no `=destroy`, `=copy` or `=dup`, so it owns nothing
  ## through a `ref`, `string`, `seq` or closure. Raw pointers do not count.

template `$`*[T](t: typedesc[T]): string {.plugin: "deps/typetraits".}
  ## Stringify a type.

template isNamedTuple*[T](t: typedesc[T]): bool {.plugin: "deps/typetraits".}
  ## Is `T` a tuple with named fields? False for an unnamed tuple such as
  ## `(int, string)`, the empty tuple and every type that is not a tuple.
  ##
  ## .. code-block:: nim
  ##   isNamedTuple(tuple[name: string, age: int])  # true
  ##   isNamedTuple((string, int))                  # false

template stripGenericParams*[T](t: typedesc[T]): typedesc {.plugin: "deps/typetraits".}
  ## Like `genericHead`, but returns non-generic types unmodified instead of
  ## producing an error.

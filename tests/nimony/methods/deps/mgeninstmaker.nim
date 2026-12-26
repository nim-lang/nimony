import mgeninst

type
  Leaf* = ref object of Base[int]
  Text* = ref object of Plain[string]
  SubText* = ref object of Text

method put*(x: Leaf; y: seq[int]): string = "leaf-put"
method late*(x: Text): string {.base.} = "text"
method late*(x: SubText): string = "subtext"

proc makeBase*(): Base[int] = Base[int](v: 1)
proc makeDerived*(): Base[int] = Derived[int](v: 1, w: 2)
proc makeLeaf*(): Base[int] = Leaf(v: 3)
proc makeFloat*(): RootRef = Derived[float](v: 1.0, w: 2.0)
proc makeValue*(): VDerived[int] = VDerived[int](v: 1, w: 2)
proc makeText*(): Text = SubText(v: "s")

# instantiates `bb` before `aa` and `cc`
proc early*(x: Base[int]): string = bb(x)

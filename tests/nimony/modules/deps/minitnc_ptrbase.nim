type
  Marker = object
    value: int
  Base {.pure, inheritable.} = object
    name: string
    marker: Marker
  Leaf = object of ptr Base

proc `=wasMoved`(marker: var Marker) = marker.value = 17
method touch(value: Leaf) {.base.} = discard

var leaf: Leaf
proc inheritedMarker*(): int =
  {.cast(assumeSync).}: result = leaf.marker.value

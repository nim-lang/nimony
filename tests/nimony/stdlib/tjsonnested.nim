# Nested `buildObject`/`buildMember` blocks used to take time exponential in the
# nesting depth to check (#3841).

import std/[assertions, json]

proc build(t: var JsonTree) =
  t.buildObject:
    t.buildMember "a":
      t.buildObject:
        t.buildMember "a":
          t.buildObject:
            t.buildMember "a":
              t.buildObject:
                t.buildMember "a":
                  t.buildObject:
                    t.buildMember "a":
                      t.buildObject:
                        t.buildMember "a":
                          t.buildObject:
                            t.buildMember "a":
                              t.buildObject:
                                t.buildMember "a":
                                  t.buildObject:
                                    t.buildMember "a":
                                      t.buildObject:
                                        t.buildMember "a":
                                          t.buildObject:
                                            t.buildMember "a":
                                              t.buildObject:
                                                t.buildMember "a":
                                                  t.buildObject:
                                                    t.addMember "e", "f"

var t = createJsonTree()
build t
assert $t == "{\"a\":{\"a\":{\"a\":{\"a\":{\"a\":{\"a\":{\"a\":{\"a\":{\"a\":{\"a\":{\"a\":{\"a\":{\"e\":\"f\"}}}}}}}}}}}}}"

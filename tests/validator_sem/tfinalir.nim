## Fixture: Final IR tags are opened by an `addParLe` of their own. The `ite`
## is a child of `stmts`, so the `except` around it has its two children; the
## last proc builds an `ite` without its else-part.

include "../../src/lib/nifprelude"
import "../../src/nimony/nimony_model"
import "../../src/finalir/finalir_model"

proc buildGood(dest: var TokenBuf; cond: SymId; info: NifLineInfo) =
  copyIntoKind dest, ExceptU, info:
    dest.addDotToken()
    copyIntoKind dest, StmtsS, info:
      copyIntoKind dest, IteV, info:
        dest.addSymUse cond, info
        copyIntoKind dest, StmtsS, info:
          dest.addSymUse cond, info
        dest.addDotToken()
      copyIntoKind dest, RaiseS, info:
        dest.addDotToken()

proc buildShortIte(dest: var TokenBuf; cond: SymId; info: NifLineInfo) =
  copyIntoKind dest, IteV, info:
    dest.addSymUse cond, info

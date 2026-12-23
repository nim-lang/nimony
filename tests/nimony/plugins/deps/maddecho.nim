import plugins

# Appends `echo <arg>` to the module. Not idempotent: each run adds a line, so
# the output shows how often the module plugin ran.
proc rewrite(root: NifCursor; msg: string): NifBuilder =
  result = createTree()
  result.withTree StmtsS, root.info:
    var ch = firstChild(root)
    while ch.hasMore:
      result.takeTree ch
    result.withTree CallS, root.info:
      result.addIdent "echo"
      result.addStrLit msg

saveTree rewrite(loadPluginInput(), "added by maddecho")

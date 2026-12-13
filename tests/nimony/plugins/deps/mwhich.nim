import plugins

proc which(): NifBuilder =
  result = createTree()
  result.addStrLit "deps/mwhich"

saveTree which()

import plugins

proc which(): NifBuilder =
  result = createTree()
  result.addStrLit "deps/other/mwhich"

saveTree which()

import std/paths
import std/appdirs
import std/assertions
from std/os import nil


discard getHomeDir()
discard getDataDir()
discard getConfigDir()
discard getCacheDir()
# discard getCacheDir(path("myapp"))
discard getTempDir()
assert $getAppDir() == os.getAppDir()
assert isAbsolute(getAppDir())

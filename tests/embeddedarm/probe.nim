# Without baked errno values the constants come from <errno.h>; reading them
# in `errorCodeToPosix` was refused as unsynchronized global access.
import std/oserrors

discard osLastError()

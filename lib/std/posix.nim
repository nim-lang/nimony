## The POSIX interface under the name it has in Nim 2: `import std/posix`.
##
## It re-exports `std/posix/posix`, which has the declarations and says what is
## covered. `std/posix/epoll`, `kqueue` and `io_uring` are modules of their own.

import posix/posix
export posix

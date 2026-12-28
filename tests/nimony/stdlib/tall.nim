# Every module in `lib/std`, imported into one program. Two things depend on
# this list being complete, which is why `hastur` fails the run when it drifts
# from the directory (`src/hastur/coverage.nim`):
#
# * it is the one test that says the stdlib modules still compile *together* —
#   every other stdlib test compiles a handful of them;
# * `dagon` walks it as the aggregator driver for the website's documentation,
#   so a module missing here is a module missing from the docs.
#
# Sorted, one import per line, nothing else: the check is a line scan.
#
# Not a native-backend test: `NativeTestSkip` names this file, with the reason.
# Windows compiles `tests/nimony/stdlib` with `nimony n` (it is in
# `NativeTestDirsWindows`, which the other hosts' `NativeTestDirs` does not
# carry), so without that entry every import added here would also have to
# survive arkham + nifasm on win_x64 — a much larger claim than "the stdlib
# modules compile together", and one no other host would catch. If you do want
# to know, `nimony n --os:windows` plus wine reproduces Windows locally.

import std/algorithm
import std/appdirs
import std/assertions
import std/atomics
import std/asyncio
import std/base64
import std/bitops
import std/broadcast
import std/channels
import std/cmdline
import std/colors
import std/commonio
import std/compilation
import std/complex
import std/compress/checksums
import std/compress/deflate
import std/compress/gzip
import std/cookies
import std/cpuinfo
import std/critbits
import std/crypto/bignum
import std/crypto/certstore
import std/crypto/chacha20poly1305
import std/crypto/ecdsa
import std/crypto/hmac
import std/crypto/rsa
import std/crypto/sha2
import std/crypto/sysrand
import std/crypto/x25519
import std/crypto/x509
import std/cstrutils
import std/deques
import std/dirs
import std/dns
import std/dynlib
import std/editdistance
import std/encodings
import std/endians
import std/envvars
import std/exitprocs
import std/fenv
import std/files
import std/formatfloat
import std/hashes
import std/heapqueue
import std/http/httpcoding
import std/http/httpconn
import std/http/httpdate
import std/http/httpheaders
import std/http/httpmsg
import std/http/httpparse
import std/http/httpwire
import std/httpclient
import std/httpserver
import std/intsets
import std/ioring
import std/json
import std/jsonfmt
import std/leanspec
import std/lenientops
import std/lexbase
import std/livereload
import std/locks
import std/logging
import std/macros
import std/marshal
import std/math
import std/md5
import std/memfiles
import std/mimetypes
import std/monotimes
import std/nativesocket
import std/nifply
import std/oids
import std/opt
import std/options
import std/os
import std/oserrors
import std/osproc
import std/packedsets
import std/parfor
import std/parklocks
import std/parsecfg
import std/parsecsv
import std/parsejson
import std/parseopt
import std/parseutils
import std/parsexml
import std/pathnorm
import std/paths
import std/posix
import std/random
import std/rationals
import std/repr
import std/rex
import std/rawthreads
import std/result
import std/rlocks
import std/ropes
import std/sequtils
import std/sets
import std/setutils
import std/sha1
import std/smartcli
import std/socket
import std/ssl_certs
import std/ssl_config
import std/stacktraces
import std/stats
import std/streamio
import std/streams
import std/stripes
import std/strmisc
import std/strscans
import std/strtabs
import std/strutils
import std/sugar
import std/symlinks
import std/syncio
import std/system
import std/tables
import std/tempfiles
import std/terminal
import std/threadpool
import std/ticketlocks
import std/times
import std/tls
import std/typetraits
import std/unicode
import std/uri
import std/varints
import std/vectors
import std/volatile
import std/websocket
import std/widestrs
import std/wordwrap
import std/writenif
import std/xmlparser
import std/xmltree

echo "ok"

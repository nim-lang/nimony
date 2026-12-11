# A missing module or include file is reported as written, with its position.
import std/nosuchmod
import nosuchcyc {.cyclic.}
include nosuchinc

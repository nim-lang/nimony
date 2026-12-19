# `tdivmod_min` at -O0, where GCC calls the C prelude's division helpers
# instead of inlining them: every translation unit has to define them.
{.passC: "-O0".}
include tdivmod_min

# The default C compiler profile must be reflected by `defined()`.
import std / syncio

when defined(freebsd):
  when not defined(clang):
    {.error: "default cc should define clang".}
else:
  when not defined(gcc):
    {.error: "default cc should define gcc".}
echo "ok"

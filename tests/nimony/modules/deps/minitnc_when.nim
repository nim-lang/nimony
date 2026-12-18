# Startup code that sem reaches through a toplevel `when` and a template.
import std/syncio
when true:
  echo "when"
template t() =
  echo "template"
t()

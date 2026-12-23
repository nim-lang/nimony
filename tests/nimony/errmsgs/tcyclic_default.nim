# Default values that call each other would expand forever.
proc a(w = b()): string = w
proc b(w = a()): string = w
# The same through a proc literal in the default value.
proc c(w = (proc (): string = d())): string = w()
proc d(w = c()): string = w

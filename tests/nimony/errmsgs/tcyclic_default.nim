# Default values that call each other would expand forever.
proc a(w = b()): string = w
proc b(w = a()): string = w

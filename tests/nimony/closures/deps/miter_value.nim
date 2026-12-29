iterator chars2*(s: string): string {.closure.} =
  for c in s.items: yield s & c

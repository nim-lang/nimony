proc main() =
  block:
    break
  while true:
    block named:
      break named
    break

main()

# `continue` takes no label: an error, not a nimsem crash
block outer:
  while true:
    continue outer

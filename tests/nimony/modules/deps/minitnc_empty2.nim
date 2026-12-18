# No startup code: importers call `minitnc_code`'s init proc directly.
import minitnc_code
proc e2*(): int = 2

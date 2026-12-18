# Startup code that is only the `.global` of an instance of a generic
# routine: `minitnc_generic` defines the routine, this module instantiates it.
import minitnc_generic
proc tallied*(): int = tally(1.5)

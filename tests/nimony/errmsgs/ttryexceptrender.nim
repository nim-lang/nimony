# A diagnostic that quotes a `try` expression renders its `except` arms.
proc p(x: var int) = discard
p((try: 1 except ErrorCode: 2))
p((try: 1 except ErrorCode as e: 2))

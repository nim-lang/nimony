# Modules without startup code have no init proc (#3540); the init procs
# behind them still run, in the same order.
import std / syncio
import deps / [minitnc_empty1, minitnc_code2, minitnc_globals]
echo "main ", e1(), " ", g, " ", counter(), " ", counter()

import std / syncio
{.plugin: "mraceplugin".}

func race4*(): int =
  block:
    echo "must be erased 4"
  result = 4

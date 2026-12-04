import std / syncio
{.plugin: "mraceplugin".}

func race8*(): int =
  block:
    echo "must be erased 8"
  result = 8

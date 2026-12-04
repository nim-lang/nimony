import std / syncio
{.plugin: "mraceplugin".}

func race1*(): int =
  block:
    echo "must be erased 1"
  result = 1

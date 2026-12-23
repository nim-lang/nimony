import std / syncio
{.plugin: "mraceplugin".}

func race6*(): int =
  block:
    echo "must be erased 6"
  result = 6

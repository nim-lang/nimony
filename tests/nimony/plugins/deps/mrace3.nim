import std / syncio
{.plugin: "mraceplugin".}

func race3*(): int =
  block:
    echo "must be erased 3"
  result = 3

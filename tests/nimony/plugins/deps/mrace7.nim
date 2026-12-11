import std / syncio
{.plugin: "mraceplugin".}

func race7*(): int =
  block:
    echo "must be erased 7"
  result = 7

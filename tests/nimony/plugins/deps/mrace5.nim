import std / syncio
{.plugin: "mraceplugin".}

func race5*(): int =
  block:
    echo "must be erased 5"
  result = 5

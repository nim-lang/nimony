type Meters* = object
  v*: int

converter toMeters*(x: int): Meters
converter toMeters*(x: int): Meters = Meters(v: x * 10)

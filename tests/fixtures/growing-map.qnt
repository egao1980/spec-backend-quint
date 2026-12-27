module GrowingMap {
  var m: (int -> int)
  action init = m' = Map(0 -> 0)
  action step = m' = m.put(m.keys().size(), 1)
}

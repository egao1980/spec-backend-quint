module MissingKey {
  var m: (int -> int)
  action init = m' = Map(0 -> 0)
  action step = m' = m.set(m.keys().size(), 1)
}

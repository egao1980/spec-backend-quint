module DocLines {
  var x: int
  /// Twice x.
  /// val injected = 1
  /// Third line.
  val twice = (x * 2)
  action init = x' = 0
}

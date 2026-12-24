module FrameOrder {
  var a: int
  var b: int
  var c: int
  var d: int
  var e: int
  action init = all {
    a' = 0,
    b' = 0,
    c' = 0,
    d' = 0,
    e' = 0,
  }
  action twoWay = all {
    if ((a > 0)) all {
      a' = 0,
      c' = 1,
      e' = e,
      b' = b,
    } else all {
      e' = 2,
      b' = 1,
      c' = c,
      a' = a,
    },
    d' = d,
  }
  action threeWay = match (if ((a > 0)) Pos else (if ((a < 0)) Neg else Zero)) {
    | Pos => all {
      d' = 1,
      a' = 0,
      b' = b,
      e' = e,
      c' = c,
    }
    | Neg => all {
      b' = 1,
      e' = 1,
      c' = 1,
      d' = d,
      a' = a,
    }
    | _ => all {
      c' = 2,
      d' = d,
      a' = a,
      b' = b,
      e' = e,
    }
  }
  action nested = all {
    d' = 1,
    if ((a > 0)) all {
      e' = 0,
      if ((b > 0)) all {
        b' = 0,
        a' = 1,
        c' = c,
      } else all {
        c' = 1,
        a' = a,
        b' = b,
      },
    } else all {
      {
        val k = 1
        match (if ((k > 0)) Pos else Zero) {
          | Pos => all {
            c' = k,
            b' = k,
            a' = a,
          }
          | _ => all {
            a' = k,
            c' = c,
            b' = b,
          }
        }
      },
      e' = e,
    },
  }
  action choice = any {
    all {
      a' = 1,
      b' = 1,
      c' = c,
      d' = d,
      e' = e,
    },
    all {
      c' = 1,
      d' = 1,
      e' = 1,
      b' = b,
      a' = a,
    },
    all {
      if ((e > 0)) all {
        e' = 0,
        d' = d,
        a' = a,
      } else all {
        a' = 2,
        d' = 2,
        e' = e,
      },
      b' = b,
      c' = c,
    },
  }
}

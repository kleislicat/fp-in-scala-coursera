package calculator

object Polynomial {
  def computeDelta(a: Signal[Double], b: Signal[Double],
                   c: Signal[Double]): Signal[Double] = {
    Signal(b() * b() - 4 * a() * c())
  }

  def computeSolutions(a: Signal[Double], b: Signal[Double],
                       c: Signal[Double], delta: Signal[Double]): Signal[Set[Double]] = {
    Signal {
      var result = Set[Double]()
      //Two roots
      if (delta() > 0) {
        result += (-b() + Math.sqrt(delta())) / (2 * a())
        result += (-b() - Math.sqrt(delta())) / (2 * a())
        //One root
      } else if (delta() == 0) {
        result += -b() / (2 * a())
      }
      //No roots
      result
    }
  }
}

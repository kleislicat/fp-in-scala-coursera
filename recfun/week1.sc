
  println("Welcome to the Scala worksheet")       //> Welcome to the Scala worksheet

  /**
   * Exercise 1
   */
  def pascal(c: Int, r: Int): Int = {
    if (c == 0 || c == r) 1
    else
      pascal(c - 1, r - 1) + pascal(c, r - 1)
  }

  println("Pascal's Triangle")
  for (row <- 0 to 10) {
    for (col <- 0 to row)
      print(pascal(col, row) + " ")
    println()
  }

  /**
   * Exercise 2
   */
  def balance(chars: List[Char]): Boolean = {

    def balance(chars: List[Char], leftParenCount: Int): Boolean = {
      if (chars.isEmpty) leftParenCount == 0
      else if (chars.head == '(') balance(chars.tail, leftParenCount + 1)
      else if (chars.head == ')') leftParenCount > 0 && balance(chars.tail, leftParenCount - 1)
      else balance(chars.tail, leftParenCount)
    }

    balance(chars, 0)

  }

  balance("(if (zero? x) max (/ 1 x))".toList)
  balance("I told him (that it’s not (yet) done). (But he wasn’t listening)".toList)

  balance(":-)".toList)
  balance("())(".toList)

  /**
   * Exercise 3
   */

  def countChange(money: Int, coins: List[Int]): Int = {
    if (money < 0 || coins.isEmpty)
      0
    else if (money == 0)
      1
    else
      countChange(money - coins.head, coins) + countChange(money, coins.tail)
  }

  countChange(4, List(1, 2))
  countChange(5, List(1, 2, 3))
  countChange(300, List(500, 5, 50, 100, 20, 200, 10))

  def sumInts(a: Int, b: Int): Int =
    if (a > b) 0 else a + sumInts(a + 1, b)

  sumInts(3, 5)

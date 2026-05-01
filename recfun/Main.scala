package recfun

object Main {
  def main(args: Array[String]) {
    println("Pascal's Triangle")
    for (row <- 0 to 10) {
      for (col <- 0 to row)
        print(pascal(col, row) + " ")
      println()
    }
    /*
     * In unit tests also...
     */
    println("Parentheses Balancing")
    println(balance("(if (zero? x) max (/ 1 x))".toList))
    println(balance("I told him (that it’s not (yet) done). (But he wasn’t listening)".toList))
    println(balance(":-)".toList))
    println(balance("())(".toList))
    println("Counting Change")
    println(countChange(4, List(1, 2)))
    println(countChange(300, List(5, 10, 20, 50, 100, 200, 500)))
    println(countChange(301, List(5, 10, 20, 50, 100, 200, 500)))
    println(countChange(300, List(500, 5, 50, 100, 20, 200, 10)))
  }

  /**
    * Exercise 1
    */
  def pascal(c: Int, r: Int): Int = {
    if (c == 0 || c == r) 1
    else
      pascal(c - 1, r - 1) + pascal(c, r - 1)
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

  /**
    * Exercise 3
    * See http://www.algorithmist.com/index.php/Coin_Change for pseudocode
    */
  def countChange(money: Int, coins: List[Int]): Int = {
    if (money < 0 || coins.isEmpty) // no solution
      0
    else if (money == 0) // a solution, i.e no money left - don't include coin
      1
    else
      countChange(money - coins.head, coins) + countChange(money, coins.tail)
  }


  def countChange2(money: Int, coins: List[Int]): Int = {
    if (money == 0)
      1
    else if (money > 0 && !coins.isEmpty)
      countChange(money - coins.head, coins) + countChange(money, coins.tail)
    else
      0
  }

}

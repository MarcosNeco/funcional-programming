package recfun

object Main {
  def main(args: Array[String]) {
    println(pascal(2,4))
  }

  /**
   * Exercise 1
   */
    def pascal(c: Int, r: Int): Int = {
      if(c > r) throw new IllegalArgumentException("Column can't be greater than row")

      val pascalTree = Array.ofDim[Int](r+1, r+1)
      pascalTree(0)(0) = 1
      def pascalGenerate(row:Int, col:Int, pascalTreeGen: Array[Array[Int]]): Int = {
        //generate
        if(col == 0 || col == row)
          pascalTreeGen(row)(col) = 1
        else
          pascalTreeGen(row)(col) = pascalTreeGen(row-1)(col-1) + pascalTreeGen(row-1)(col)

        //return or call another cycle
        if (row == r && col == c)
          pascalTreeGen(r)(c)
        else if(col == row)
          pascalGenerate(row+1, 0, pascalTreeGen)
        else
          pascalGenerate(row, col+1, pascalTreeGen)
      }
      pascalGenerate(1, 0, pascalTree)
    }

  
  /**
   * Exercise 2
   */
   def balance(chars: List[Char]): Boolean = {
    def balanceRec(tailText:List[Char], open:Int): Boolean ={
      if(tailText.isEmpty || open < 0) open == 0
      else if(tailText.head == '(') balanceRec(tailText.tail, open + 1)
      else if(tailText.head == ')') balanceRec(tailText.tail, open -1)
      else balanceRec(tailText.tail, open)
    }
     balanceRec(chars, 0)
   }
  
  /**
   * Exercise 3
   */
    def countChange(money: Int, coins: List[Int]): Int = {
      if(money == 0) 1
      else if(money > 0 && !coins.isEmpty) countChange(money - coins.head, coins) + countChange(money, coins.tail)
      else 0
    }

}

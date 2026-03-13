import scala.annotation.tailrec
import scala.language.postfixOps

/**
 * P01 - Find the last element of a list.
 * @param l List of values
 * @tparam T Element type
 * @return End of list
 */
@tailrec
def last[T](l: List[T]): T = l match {
  case x :: Nil => x
  case _ :: tail => last(tail)
  case Nil => throw new NoSuchElementException
}

/**
 * P02 - Find the last but one element of a list.
 * @param l List of values
 * @tparam T Element type
 * @return Penultimate value of list
 */
@tailrec
def penultimate[T](l: List[T]): T = l match {
  case x :: _ :: Nil => x
  case _ :: tail => penultimate(tail)
  case Nil => throw new NoSuchElementException
}

/**
 * P03 (*) Find the Kth element of a list.
 * @param k The target element index
 * @param l List of values
 * @tparam T Element type
 * @return Kth element of list
 */
@tailrec
def nth[T](k: Int, l: List[T]): T = (k, l) match {
  case (_, Nil) => throw new NoSuchElementException
  case (0, x :: _) => x
  case (k, _ :: tail) => nth(k-1, tail)
}

/**
 * P04 (*) Find the number of elements of a list.
 * @param l List of values
 * @tparam T Element type
 * @return Length of list
 */
def length[T](l: List[T]): Int = l match {
  case Nil => 0
  case x :: tail => 1 + length(tail)
}

/**
 * P05 (*) Reverse a list.
 * @param l List of values
 * @tparam T Element type
 * @return Reversed list of values
 */
def reverse[T](l: List[T]): List[T] = l match {
  case Nil => Nil
  case x :: tail => reverse(tail) ++ List(x)
}

/**
 * P06 (*) Find out whether a list is a palindrome.
 * @param l List of values
 * @tparam T Element type
 * @return True if list is palindrome otherwise False
 */
def isPalindrome[T](l: List[T]): Boolean = l == l.reverse

/**
 * P07 (**) Flatten a nested list structure.
 * @param l Nested list structure
 * @return Flattened list
 */
def flatten(l: List[Any]): List[Any] = l.flatMap {
  case l: List[_] => flatten(l)
  case e => List(e)
}

/**
 * P08 (**) Eliminate consecutive duplicates of list elements.
 * @param l List of values
 * @tparam T Element type
 * @return Compressed list of values
 */
def compress[T](l: List[T]): List[T] = l match {
  case Nil => Nil
  case x :: y :: tail if x == y => compress(x :: tail)
  case x :: tail => x :: compress(tail)
}

/**
 * P09 (**) Pack consecutive duplicates of list elements into sublists.
 * @param l List of values
 * @tparam T Element type
 * @return Packed list of values
 */
def pack[T](l: List[T]): List[List[T]] = {
  if (l.isEmpty) List(List())
  else {
    val (packed, rest) = l.span(_ == l.head)
    if (rest == Nil) List(packed)
    else packed :: pack(rest)
  }
}

/**
 * P10 (*) Run-length encoding of a list.
 * @param l List of values
 * @tparam T Element type
 * @return Run length encoding of values
 */
def encode[T](l: List[T]): List[(Int, T)] = pack(l) map { l => (l.length, l.head) }

@main def main(): Unit = {
  println(last(List(1, 2, 3, 4)))
  println(penultimate(List(1, 2, 3, 4)))
  println(nth(1, List(1, 2, 3, 4)))
  println(length(List(1, 2, 3, 4)))
  println(reverse(List(1, 2, 3, 4)))
  println(isPalindrome(List(1, 2, 3, 4)))
  println(isPalindrome(List(1, 2, 2, 1)))
  println(flatten(List(List(1, 1), 2, List(3, List(5, 8)))))
  println(compress(List(1, 1, 1, 2, 2, 3, 4, 4, 3, 3)))
  println(pack(List(1, 1, 1, 2, 2, 3, 4, 4, 3, 3)))
  println(encode(List(1, 1, 1, 2, 2, 3, 4, 4, 3, 3)))
}
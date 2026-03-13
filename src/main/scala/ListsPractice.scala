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

/**
 * P11 (*) Modified run-length encoding.
 * @param l List of values
 * @tparam T Element type
 * @return Modified run length encoding of values
 */
def encodeModified[T](l: List[T]): List[Any] = pack(l) map {
  l => if (l.length == 1) l.head else (l.length, l.head)
}

/**
 * P12 (**) Decode a run-length encoded list.
 * @param l List of encodings
 * @tparam T Element type
 * @return Decoded list of values
 */
def decode[T](l: List[(Int, T)]): List[T] = l flatMap {
  (count, el) => List.fill(count)(el)
}

/**
 * P13 (**) Run-length encoding of a list (direct solution).
 * @param l List of values
 * @tparam T Element type
 * @return Run length encoded list of values
 */
def encodeDirect[T](l: List[T]): List[(Int, T)] = {
  if (l == Nil) List()
  else {
    val (pack, rest) = l span { x => x == l.head }
    (pack.length, pack.head) :: encodeDirect(rest)
  }
}

/**
 * P14 (*) Duplicate the elements of a list.
 * @param l List of values
 * @tparam T Element type
 * @return List of duplicated values
 */
def duplicate[T](l: List[T]): List[T] = l match {
  case Nil => Nil
  case x :: tail => x :: x :: duplicate(tail)
}

/**
 * P15 (**) Duplicate the elements of a list a given number of times.
 * @param n The number of times to duplicate values
 * @param l List of values
 * @tparam T Element type
 * @return List of duplicated values
 */
def duplicateN[T](n: Int, l: List[T]): List[T] = l match {
  case Nil => Nil
  case x :: tail => List.fill(n)(x) ++ duplicateN(n, tail)
}

/**
 * P16 (**) Drop every Nth element from a list.
 * @param n The drop interval
 * @param l List of values
 * @tparam T Element type
 * @return List without dropped elements
 */
def drop[T](n: Int, l: List[T]): List[T] =
  if (l.isEmpty) Nil
  else {
    val (taken, rem) = l.splitAt(n-1)
    val (_, tail) = rem.splitAt(1)
    taken ++ drop(n, tail)
  }

/**
 * P17 (*) Split a list into two parts.
 * @param n Index to split at
 * @param l List of values
 * @tparam T Element type
 * @return Tuple with split and remaining lists
 */
def split[T](n: Int, l: List[T]): (List[T], List[T]) = (n, l) match {
  case (0, l) => (List(), l)
  case (n, Nil) => (List(), List())
  case (n, x :: tail) =>
    val (pre, post) = split(n-1, tail)
    (x::pre, post)
}

/**
 * P18 (**) Extract a slice from a list.
 * @param i Left index
 * @param k Right index
 * @param l List of values
 * @tparam T Element type
 * @return Extracted list of values
 */
def slice[T](i: Int, k: Int, l: List[T]): List[T] = (i, k, l) match {
  case (i, k, Nil) => Nil
  case (0, 0, tail) => Nil
  case (0, k, x :: tail) => x :: slice(0, k-1, tail)
  case (i, k, x :: tail) => slice(i-1, k-1, tail)
}

/**
 * P19 (**) Rotate a list N places to the left.
 * @param n The rotation value
 * @param l List of values
 * @tparam T Element type
 * @return Rotated list of values
 */
@tailrec
def rotate[T](n: Int, l: List[T]): List[T] = {
  val mod = if (l.isEmpty) 0 else n % l.length
  if (mod < 0) rotate(n+l.length, l)
  else l.drop(mod) ++ l.take(mod)
}

/**
 * P20 (*) Remove the Kth element from a list.
 * @param k Index to remove
 * @param l List of values
 * @tparam T Element type
 * @return Tuple of remaining list of values and removed element
 */
def removeAt[T](k: Int, l: List[T]): (List[T], T) = (k, l) match {
  case (_, Nil) => throw new NoSuchElementException
  case (_, x :: Nil) => throw new NoSuchElementException
  case (0, x :: tail) => (tail, x)
  case (k, x :: tail) =>
    val (rem, target) = removeAt(k-1, tail)
    (x :: rem, target)
}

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
  println(encodeModified(List(1, 1, 1, 2, 2, 3, 4, 4, 3, 3)))
  println(decode(encode(List(1, 1, 1, 2, 2, 3, 4, 4, 3, 3))))
  println(encodeDirect(List(1, 1, 1, 2, 2, 3, 4, 4, 3, 3)))
  println(duplicate(List(1, 2, 3)))
  println(duplicateN(3, List(1, 2, 3)))
  println(drop(2, List(1, 1, 1, 2, 2, 3, 4, 4, 3, 3)))
  println(split(3, List(1, 1, 4, 3, 3)))
  println(slice(2, 4, List(1, 1, 4, 3, 3)))
  println(rotate(3, List(1, 1, 4, 3, 3)))
  println(rotate(-3, List(1, 1, 4, 3, 3)))
  println(removeAt(1, List(0, 1, 4, 3, 3)))
}
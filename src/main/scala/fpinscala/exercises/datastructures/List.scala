package fpinscala.exercises.datastructures

/** `List` data type, parameterized on a type, `A`. */
enum List[+A]:
  /** A `List` data constructor representing the empty list. */
  case Nil

  /** Another data constructor, representing nonempty lists. Note that `tail` is
    * another `List[A]`, which may be `Nil` or another `Cons`.
    */
  case Cons(head: A, tail: List[A])

object List: // `List` companion object. Contains functions for creating and working with lists.
  def sum(ints: List[Int]): Int =
    ints match // A function that uses pattern matching to add up a list of integers
      case Nil         => 0 // The sum of the empty list is 0.
      case Cons(x, xs) =>
        x + sum(
          xs
        ) // The sum of a list starting with `x` is `x` plus the sum of the rest of the list.

  def product(doubles: List[Double]): Double = doubles match
    case Nil          => 1.0
    case Cons(0.0, _) => 0.0
    case Cons(x, xs)  => x * product(xs)

  def apply[A](as: A*): List[A] = // Variadic function syntax
    if as.isEmpty then Nil
    else Cons(as.head, apply(as.tail*))

  @annotation.nowarn // Scala gives a hint here via a warning, so let's disable that
  val result = List(1, 2, 3, 4, 5) match
    case Cons(x, Cons(2, Cons(4, _)))          => x
    case Nil                                   => 42
    case Cons(x, Cons(y, Cons(3, Cons(4, _)))) => x + y
    case Cons(h, t)                            => h + sum(t)
    case _                                     => 101

  def append[A](a1: List[A], a2: List[A]): List[A] =
    a1 match
      case Nil        => a2
      case Cons(h, t) => Cons(h, append(t, a2))

  def foldRight[A, B](
      as: List[A],
      acc: B,
      f: (A, B) => B
  ): B = // Utility functions
    as match
      case Nil         => acc
      case Cons(x, xs) => f(x, foldRight(xs, acc, f))

  def sumViaFoldRight(ns: List[Int]): Int =
    foldRight(ns, 0, (x, y) => x + y)

  def productViaFoldRight(ns: List[Double]): Double =
    foldRight(
      ns,
      1.0,
      _ * _
    ) // `_ * _` is more concise notation for `(x,y) => x * y`; see sidebar

  def tail[A](l: List[A]): List[A] = l match
    case Nil        => sys.error("Nil list")
    case Cons(h, t) => t

  def setHead[A](l: List[A], h: A): List[A] = l match
    case Nil        => sys.error("Can't set head of a nil list")
    case Cons(_, t) => Cons(h, t)

  @annotation.tailrec
  def drop[A](l: List[A], n: Int): List[A] =
    if n <= 0 then l
    else
      l match
        case Nil           => Nil
        case Cons(_, tail) => drop(tail, n - 1)

  /*@annotation.tailrec
  def drop[A](as: List[A], n: Int): List[A] =
    if n <= 0 then as
    else as match
      case Nil => Nil
      case Cons(_, tl) => drop(tl, n - 1)
   */

  @annotation.tailrec
  def dropWhile[A](l: List[A], f: A => Boolean): List[A] =
    l match
      case Nil              => Nil
      case Cons(head, tail) =>
        if f(head) then dropWhile(tail, f)
        else l

  /*   def init[A](l: List[A]): List[A] =
    @annotation.tailrec
    def go(head: A, tail: List[A], currentList: List[A]): List[A] =
      tail match
        case Nil => currentList
        case Cons(nextHead, nextTail) => go(nextHead, nextTail, Cons(head, currentList))

    val emptyList = List[A]()
    val reversedList = l match
      case Nil => sys.error("can't return a list with all but the last element for a nil list")
      case Cons(head, tail) => go(head, tail, emptyList)
    reversedList match
      case Nil =>
   */
  def init[A](l: List[A]): List[A] = l match
    case Nil =>
      sys.error(
        "can't return a list with all but the last element for a nil list"
      )
    case Cons(h, Nil)  => Nil
    case Cons(h, tail) => Cons(h, init(tail))

  def length[A](l: List[A]): Int =
    foldRight(
      l,
      0,
      (_, y) => y + 1
    ) // `_ * _` is more concise notation for `(x,y) => x * y`; see sidebar

  def foldRightDup[A, B](
      as: List[A],
      acc: B,
      f: (A, B) => B
  ): B = // Utility functions
    as match
      case Nil         => acc
      case Cons(x, xs) => f(x, foldRightDup(xs, acc, f))

  /*   def sumFoldRightImplicit(ints: List[Int]): Int = ints match
    case Nil => 0
    case Cons(x, xs) => x + sumFoldRightImplicit(xs)

  @annotation.tailrec
  def sumFoldLeftImplicit(ints: List[Int]): Int = ints match
    case Nil => 0
    case Cons(, xs) => sumFoldLeftImplicit(xs)
   */
  @annotation.tailrec
  def foldLeft[A, B](l: List[A], acc: B, f: (B, A) => B): B =
    l match
      case Nil           => acc
      case Cons(h, tail) => foldLeft(tail, f(acc, h), f)

  def sumViaFoldLeft(ns: List[Int]): Int =
    foldLeft(ns, 0, _ + _)

  def productViaFoldLeft(ns: List[Double]): Double =
    foldLeft(ns, 1, _ * _)

  def lengthViaFoldLeft[A](l: List[A]): Int =
    foldLeft(l, 0, (b, _) => b + 1)

// Z -> Y -> X
// Z , Y -> X
// Y -> Z, X
// X -> Y -> Z
  def reverseWithoutFold[A](l: List[A]): List[A] =
    @annotation.tailrec
    def go[A](l: List[A], reversedList: List[A]): List[A] =
      l match
        case Nil => reversedList
        // case Cons(head, Nil) => Cons(head, reversedList)
        case Cons(head, tail) => go(tail, Cons(head, reversedList))

    go(l, List())

  def reverse[A](l: List[A]): List[A] =
    foldLeft(
      l,
      List(),
      (reversedList: List[A], nextEl) => Cons(nextEl, reversedList)
    )

// exercise 3.13
//  skip for now
  def foldRightViaFoldLeft[A, B](as: List[A], acc: B, f: (A, B) => B): B =
    ???

  def foldLeftViaFoldRight[A, B](l: List[A], acc: B, f: (B, A) => B): B = ???

  /*   def append[A](a1: List[A], a2: List[A]): List[A] =
    a1 match
      case Nil => a2
      case Cons(h, t) => Cons(h, append(t, a2))
   */

// append two lists via fold right
// foldRight function is Cons
//  foldRight acc is a2 ?

  def appendViaFoldRight[A](a1: List[A], a2: List[A]): List[A] =
    foldRight(a1, a2, (head, list) => Cons(head, list))

  def concat[A](l: List[List[A]]): List[A] =
    // if not using FP:
    // create empty list l
    // for list in lists:
    // append list to l

    // my guess is the function to foldRight needs to be an inner function which takes two lists and appends them (cna be appendViaFoldRight)
    // the acc can be a list
    l match
      case Nil                       => Nil
      case Cons(headList, tailLists) =>
        appendViaFoldRight(headList, concat(tailLists))

  // def ex316Add1ToEachEl(list: List[Integer]): List[Integer] =
  //   ???

  def incrementEach(l: List[Int]): List[Int] =
    foldRight(l, Nil: List[Int], (a, b) => Cons(a + 1, b))

  def doubleToString(l: List[Double]): List[String] =
    foldRight(l, Nil: List[String], (a, b) => Cons(a.toString(), b))

  def map[A, B](l: List[A], f: A => B): List[B] =
    foldRight(l, Nil: List[B], (a, b) => Cons(f(a), b))

  def filter[A](as: List[A], f: A => Boolean): List[A] =
    foldRight(as, Nil: List[A], (a, b) => if f(a) then Cons(a, b) else b)

  def flatMap[A, B](as: List[A], f: A => List[B]): List[B] =
    foldRight(as, Nil: List[B], (a, b) => append(f(a), b))

  def filterViaFlatMap[A](as: List[A], f: A => Boolean): List[A] =
    // flatMap(as, (a) => if f(a) then Cons(a,b) else b)
    flatMap(as, (a) => if f(a) then Cons(a, Nil) else Nil)

  def addPairwiseTry1Fail(a: List[Int], b: List[Int]): List[Int] =
    // first map to list of lists, then flatmap to sums(?)
    val innerList = map(a, (a) => Cons(a, b))
    // flatMap(innerList)
    ???

  //  did not get this on my own:
  def addPairwise(a: List[Int], b: List[Int]): List[Int] =
    (a, b) match
      case (Nil, _)                     => Nil
      case (_, Nil)                     => Nil
      case (Cons(h1, t1), Cons(h2, t2)) =>
        Cons(h1 + h2, addPairwise(t1, t2))

  // def zipWith - TODO determine signature
  def zipWith[A, B, C](a: List[A], b: List[B], f: (A, B) => C): List[C] =
    (a, b) match
      case (Nil, _)                     => Nil
      case (_, Nil)                     => Nil
      case (Cons(h1, t1), Cons(h2, t2)) =>
        Cons(f(h1, h2), zipWith(t1, t2, f))

  def hasSubsequence[A](sup: List[A], sub: List[A]): Boolean = ???

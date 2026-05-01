package quickcheck

import common._

import org.scalacheck._
import Arbitrary._
import Gen._
import Prop._
import Math._

/*
 * Often you want to specify several related properties, perhaps for all methods in a class. 
 * ScalaCheck provides a simple way of doing this, through the Properties trait.
 */
abstract class QuickCheckHeap extends Properties("Heap") with IntHeap {

  val genEmpty = const(empty)
  lazy val genHeap: Gen[H] = for {
    x <- arbitrary[Int]
    h <- oneOf(genEmpty, genHeap)
  } yield insert(x, h)

  implicit lazy val arbHeap: Arbitrary[H] = Arbitrary(genHeap)

  property("gen1") = forAll { (h: H) =>
    val m = if (isEmpty(h)) 0 else findMin(h)
    findMin(insert(m, h)) == m
  }

  property("min1") = forAll { a: Int =>
    val h = insert(a, empty)
    findMin(h) == a
  }

  /* If you insert any two elements into an empty heap, finding the minimum of the 
   * resulting heap should get the smallest of the two elements back.
   * 
   */
  property("findMinOfTwo") = forAll { (a: Int, b: Int) =>
    val h = insert(a, insert(b, empty))
    findMin(h) == min(a, b)
  }

  /*
   * If you insert an element into an empty heap, then delete the minimum, the resulting heap should be empty.
   */
  property("deleteMin") = forAll { a: Int =>
    isEmpty(deleteMin(insert(a, empty)))
  }

  /*
   * Given any heap, you should get a sorted sequence of elements when continually 
   * finding and deleting minima. (Hint: recursion and helper functions are your friends.)
   */
  property("sorted sequence of elements") = forAll { h: H =>
    def isSortedSeq(h: H): Boolean = {
      if (isEmpty(h)) true
      else {
        val m = findMin(h)
        val h2 = deleteMin(h)
        isEmpty(h2) || (m <= findMin(h2) && isSortedSeq(h2))
      }

    }
    isSortedSeq(h)

  }

  /*
   * Finding a minimum of the melding of any two heaps should return a minimum of one or the other.
   */
  property("minimum of melding") = forAll { (h1: H, h2: H) =>
    findMin(meld(h1, h2)) == min(findMin(h1), findMin(h2))
  }

  /*
   * Deleting the minimum of one heap, inserting it into another and melding them should be
   * equal to the original heaps melded
   */
  property("meldingMovedElementsEqualsOriginalsMelded") = forAll { (h1: H, h2: H) =>
    def heapEqual(h1: H, h2: H): Boolean =
      if (isEmpty(h1) && isEmpty(h2)) true
      else
        findMin(h1) == findMin(h2) && heapEqual(deleteMin(h1), deleteMin(h2))

    heapEqual(meld(h1, h2), meld(deleteMin(h1), insert(findMin(h1), h2)))
  }

}

package aima.core.util

/**
  * <pre>
  * generator POWERS-OF-2() yields ints
  *   i &larr; 1
  *   while true do
  *     yield i
  *     i &larr; 2 &times; i
  * </pre>
  *
  * The generator of the appendix on the pseudocode of the 3rd edition (B.2; figure 29.1 in aima-python's index), as
  * aima-python's powers_of_2: a lazy list, which yields 1, 2, 4, 8, ... for as long as it is asked.
  *
  * @author Donato Meoli
  */
object PowersOf2 {
  def apply(): LazyList[BigInt] = LazyList.iterate(BigInt(1))(_ * BigInt(2))
}

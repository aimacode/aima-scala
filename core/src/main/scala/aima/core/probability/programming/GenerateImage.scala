package aima.core.probability.programming

import aima.core.probability.programming.RandomDistributions._

import scala.util.Random

/**
  * <pre>
  * function GENERATE-IMAGE() returns an image with some letters
  *   letters &larr; GENERATE-LETTERS(10)
  *   return RENDER-NOISY-IMAGE(letters, 32, 128)
  *
  * function GENERATE-LETTERS(&lambda;) returns a vector of letters
  *   n ~ Poisson(&lambda;)
  *   letters &larr; [ ]
  *   for i = 1 to n do
  *     letters[i] ~ UniformChoice({a, b, c, &ctdot;})
  *   return letters
  *
  * function RENDER-NOISY-IMAGE(letters, width, height) returns a noisy image of the letters
  *   clean_image &larr; RENDER(letters, width, height, text_top = 10, text_left = 10)
  *   noisy_image &larr; [ ]
  *   noise_variance ~ UniformReal(0.1, 1)
  *   for row = 1 to width do
  *     for col = 1 to height do
  *       noisy_image[row, col] ~ N(clean_image[row, col], noise_variance)
  *   return noisy_image
  * </pre>
  *
  * Figure 15.11 in the 4th edition (not in the 3rd edition).
  *
  * The image has width rows and height columns, as the book names them. RENDER draws each letter in a 3 &times; 5
  * pixel font, with 1.0 for ink and 0.0 elsewhere and one blank column between letters; the letters that do not fit
  * are cut. [[apply]] returns the letters together with the image, so that an inference can be checked against them.
  *
  * @author Donato Meoli
  */
object GenerateImage {

  /** A 3 &times; 5 font for the lowercase letters: 15 pixels per letter, row by row. */
  val font: Map[Char, String] = ('a' to 'z')
    .zip(
      List(
        "010101111101101", "110101110101110", "011100100100011", "110101101101110", "111100110100111",
        "111100110100100", "011100101101011", "101101111101101", "111010010010111", "001001001101010",
        "101101110101101", "100100100100111", "101111111101101", "110101101101101", "010101101101010",
        "110101110100100", "010101101011001", "110101110101101", "011100010001110", "111010010010010",
        "101101101101111", "101101101101010", "101101111111101", "101101010101101", "101101010010010",
        "111001010100111"
      )
    )
    .toMap

  def apply(random: Random): (List[Char], Vector[Vector[Double]]) = {
    val letters = generateLetters(10.0, random)
    (letters, renderNoisyImage(letters, 32, 128, random))
  }

  def generateLetters(lambda: Double, random: Random): List[Char] =
    List.fill(poisson(lambda, random))(uniformChoice('a' to 'z', random))

  def render(letters: List[Char], width: Int, height: Int, textTop: Int, textLeft: Int): Vector[Vector[Double]] = {
    val glyphs = letters.toVector.map(font)
    Vector.tabulate(width, height) { (row, col) =>
      val (dy, dx) = (row - textTop, col - textLeft)
      val k        = if (dx >= 0) dx / 4 else -1
      if (dy >= 0 && dy < 5 && k >= 0 && k < glyphs.size && dx % 4 < 3 && glyphs(k).charAt(dy * 3 + dx % 4) == '1')
        1.0
      else 0.0
    }
  }

  def renderNoisyImage(letters: List[Char], width: Int, height: Int, random: Random): Vector[Vector[Double]] = {
    val cleanImage    = render(letters, width, height, textTop = 10, textLeft = 10)
    val noiseVariance = uniformReal(0.1, 1.0, random)
    cleanImage.map(_.map(pixel => normal(pixel, math.sqrt(noiseVariance), random)))
  }
}

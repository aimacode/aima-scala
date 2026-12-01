package aima.core.probability.programming

import aima.core.probability.programming.RandomDistributions._

import scala.util.Random

/**
 * @author Donato Meoli
 */
final case class Researcher(name: String, professor: Boolean)
final case class Paper(author: Researcher, title: String)
final case class Citation(citedPaper: Paper, text: String)
final case class CitationWorld(researchers: List[Researcher], papers: List[Paper], citations: List[Citation])

/**
  * <pre>
  * type Researcher, Paper, Citation
  * random String Name(Researcher)
  * random String Title(Paper)
  * random Paper PubCited(Citation)
  * random String Text(Citation)
  * random Boolean Professor(Researcher)
  * origin Researcher Author(Paper)
  *
  * #Researcher ~ OM(3, 1)
  * Name(r) ~ NamePrior()
  * Professor(r) ~ Boolean(0.2)
  * #Paper(Author = r) ~ if Professor(r) then OM(1.5, 0.5) else OM(1, 0.5)
  * Title(p) ~ PaperTitlePrior()
  * CitedPaper(c) ~ UniformChoice({Paper p})
  * Text(c) ~ HMMGrammar(Name(Author(CitedPaper(c))), Title(CitedPaper(c)))
  * </pre>
  *
  * Figure 15.5 in the 4th edition (not in the 3rd edition).
  *
  * [[generate]] samples a world of the model with the given number of citations. The book leaves the priors and the
  * grammar unspecified, so NamePrior gives a capitalized surname of 4 to 9 letters, PaperTitlePrior 2 to 6 words of
  * 3 to 8 letters, and the text of a citation, in place of the HMM grammar, is the name of the author and the title,
  * with each letter replaced by a random one with probability 0.02. The number of researchers is OM(3, 1) as in the
  * figure, unless other parameters of OM are given (a smaller world is quicker to sample).
  */
object CitationModel {

  def generate(nCitations: Int, random: Random, researchersOM: (Double, Double) = (3.0, 1.0)): CitationWorld = {
    val nResearchers = math.max(1, orderOfMagnitude(researchersOM._1, researchersOM._2, random))
    val researchers  = List.fill(nResearchers)(Researcher(randomName(random), boolean(0.2, random)))
    val papers = researchers.flatMap { r =>
      val nPapers =
        if (r.professor) orderOfMagnitude(1.5, 0.5, random)
        else orderOfMagnitude(1.0, 0.5, random)
      List.fill(math.max(0, nPapers))(Paper(r, randomTitle(random)))
    }.toVector
    val citations =
      if (papers.isEmpty) Nil
      else
        List.fill(nCitations) {
          val p = uniformChoice(papers, random)
          Citation(p, noisyText(p.author.name + ". " + p.title + ".", 0.02, random))
        }
    CitationWorld(researchers, papers.toList, citations)
  }

  def randomName(random: Random): String = randomWord(4 + random.nextInt(6), random).capitalize

  def randomTitle(random: Random): String =
    List.fill(2 + random.nextInt(5))(randomWord(3 + random.nextInt(6), random)).mkString(" ").capitalize

  /** The text with each letter replaced by a random one with probability pTypo. */
  def noisyText(text: String, pTypo: Double, random: Random): String =
    text.map(c => if (c.isLetter && boolean(pTypo, random)) randomLetter(random) else c)

  private def randomLetter(random: Random): Char = ('a' + random.nextInt(26)).toChar

  private def randomWord(length: Int, random: Random): String = List.fill(length)(randomLetter(random)).mkString
}

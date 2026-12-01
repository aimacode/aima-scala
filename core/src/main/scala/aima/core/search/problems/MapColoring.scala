package aima.core.search.problems

import aima.core.search.csp.CSP

/** Map coloring as a CSP: each region takes a color different from those of the regions it borders on.
 *
 * @author Donato Meoli
  */
object MapColoring {

  def apply(regions: List[String], borders: List[(String, String)], colors: List[String]): CSP[String, String] = {
    val neighbors = regions.map { region =>
      region -> borders.collect {
        case (`region`, other) => other
        case (other, `region`) => other
      }
    }.toMap
    CSP[String, String](
      regions,
      regions.map(region => region -> colors).toMap,
      neighbors,
      (_, color1, _, color2) => color1 != color2
    )
  }

  val australiaRegions: List[String] = List("WA", "NT", "SA", "Q", "NSW", "V", "T")

  val australiaBorders: List[(String, String)] = List(
    "WA"  -> "NT",
    "WA"  -> "SA",
    "NT"  -> "SA",
    "NT"  -> "Q",
    "SA"  -> "Q",
    "SA"  -> "NSW",
    "SA"  -> "V",
    "Q"   -> "NSW",
    "NSW" -> "V"
  )

  /** The map of Australia with three colors (figure 6.1). */
  def australia(colors: List[String] = List("red", "green", "blue")): CSP[String, String] =
    MapColoring(australiaRegions, australiaBorders, colors)

  /** Australia without South Australia, as in the cutset conditioning of section 6.5: its constraint graph is a
    * tree, and Tasmania is a tree of its own.
    */
  def australiaWithoutSA(colors: List[String]): CSP[String, String] =
    MapColoring(
      australiaRegions.filterNot(_ == "SA"),
      australiaBorders.filterNot(border => border._1 == "SA" || border._2 == "SA"),
      colors
    )
}

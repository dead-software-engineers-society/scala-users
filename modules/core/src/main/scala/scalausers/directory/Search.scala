package scalausers.directory

/** Text matching for the search box. */
object Search {

  private val Folded: Map[Char, String] =
    List(
      "a"  -> "áàâäãåā",
      "c"  -> "çćč",
      "d"  -> "đ",
      "e"  -> "éèêëēę",
      "g"  -> "ğ",
      "i"  -> "íìîïī",
      "l"  -> "ł",
      "n"  -> "ñń",
      "o"  -> "óòôöõøō",
      "s"  -> "śš",
      "ss" -> "ß",
      "u"  -> "úùûüū",
      "y"  -> "ýÿ",
      "z"  -> "żźž",
    ).flatMap { case (plain, accented) => accented.map(_ -> plain) }.toMap

  /** Lower case, with no accents on Latin letters, and with each run of white space as one space.
    * So `Krakow` finds `Kraków`, and `sao paulo` finds `São Paulo`.
    */
  def fold(text: String): String =
    text
      .toLowerCase
      .flatMap(c => Folded.getOrElse(c, c.toString))
      .split("\\s+")
      .filter(_.nonEmpty)
      .mkString(" ")

  /** The words of a search text. */
  def words(text: String): List[String] = fold(text).split(' ').toList.filter(_.nonEmpty)
}

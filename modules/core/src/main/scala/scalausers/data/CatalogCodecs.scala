package scalausers.data

import io.circe.{Codec, Decoder, Encoder}

/** Helpers for the circe codecs of the data. The JSON has the same field names as the YAML data file.
  *
  * Each codec is a `given` in the companion of its type, so circe finds it with no import. The refined types
  * (`CountryCode`, `HttpsUrl` and the others) get their codecs from refined4s in their companions.
  */
object CatalogCodecs {

  /** A codec for an enum whose value in the data file is its slug, for example `old-evidence`. */
  def slugCodec[A](what: String, all: List[A])(slug: A => String, fromSlug: String => Option[A]): Codec[A] =
    Codec.from(
      Decoder[String].emap { raw =>
        fromSlug(raw).toRight(s"Unknown $what: [$raw]. The allowed values are: ${all.map(slug).mkString(", ")}.")
      },
      Encoder[String].contramap(slug),
    )
}

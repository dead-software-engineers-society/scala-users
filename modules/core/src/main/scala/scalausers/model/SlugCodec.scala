package scalausers.model

import io.circe.{Codec, Decoder, Encoder}

/* Each circe codec of the data is a `given` in the companion of its type, so circe finds it with no import. The JSON
 * has the same field names as the YAML data file. The refined types get their codecs from refined4s in their
 * companions.
 */

/** A codec for an enum whose value in the data file is its slug, for example `old-evidence`. */
private[model] def slugCodec[A](what: String, all: List[A])(
  slug: A => String,
  fromSlug: String => Option[A]
): Codec[A] =
  Codec.from(
    Decoder[String].emap { raw =>
      fromSlug(raw).toRight(s"Unknown $what: [$raw]. The allowed values are: ${all.map(slug).mkString(", ")}.")
    },
    Encoder[String].contramap(slug),
  )

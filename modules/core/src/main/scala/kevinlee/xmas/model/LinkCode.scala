package kevinlee.xmas.model

import cats.syntax.all.*
import kevinlee.xmas.room.Mulberry32

import java.nio.ByteBuffer
import java.nio.charset.{CodingErrorAction, StandardCharsets}
import java.util.Base64
import scala.util.Try

/** The code of a text in a link. It has only characters that an address does not escape.
  *
  * It is not encryption. The site has no server, so the code that reads a link is public, and a person who tries can
  * read each link. It only stops a standard Base64 decoder from showing the names.
  *
  * The code is Base64 (the kind for addresses) of 4 bytes with the checksum of the text, and then the bytes of the text
  * in UTF-8, each one mixed with a random number. The checksum is the seed of the random numbers. When a part of the
  * code is missing or different, the checksum is wrong, and the code has no text.
  *
  * People keep their links, so a change here must not change what [[decode]] reads. For a different code, use a
  * different parameter in [[Route]].
  */
object LinkCode {

  private val ChecksumBytes: Int = 4

  /** The checksum FNV-1a with 32 bits. */
  private def checksum(bytes: Array[Byte]): Int =
    bytes.foldLeft(0x811c9dc5)((hash, byte) => (hash ^ (byte & 0xff)) * 0x01000193)

  /** Mixes each byte with a random number. The same seed gives the first bytes back. */
  private def mixed(seed: Int, bytes: Array[Byte]): Array[Byte] = {
    val (_, numbers) = Mulberry32(seed).take(bytes.length)
    bytes.zip(numbers).map { case (byte, number) => (byte ^ (number * 256.0).toInt).toByte }
  }

  /** The text of these bytes in UTF-8, or nothing when they are not UTF-8. */
  def strictUtf8(bytes: Array[Byte]): Option[String] =
    Try(
      StandardCharsets
        .UTF_8
        .newDecoder()
        .onMalformedInput(CodingErrorAction.REPORT)
        .onUnmappableCharacter(CodingErrorAction.REPORT)
        .decode(ByteBuffer.wrap(bytes))
        .toString
    ).toOption

  def encode(text: String): String = {
    val bytes = text.getBytes(StandardCharsets.UTF_8)
    val seed  = checksum(bytes)
    Base64
      .getUrlEncoder
      .withoutPadding
      .encodeToString(ByteBuffer.allocate(ChecksumBytes).putInt(seed).array ++ mixed(seed, bytes))
  }

  def decode(code: String): Option[String] =
    for {
      all <- Try(Base64.getUrlDecoder.decode(code)).toOption
      if all.length >= ChecksumBytes
      (first, rest) = all.splitAt(ChecksumBytes)
      seed          = ByteBuffer.wrap(first).getInt
      bytes         = mixed(seed, rest)
      if checksum(bytes) === seed
      text <- strictUtf8(bytes)
    } yield text
}

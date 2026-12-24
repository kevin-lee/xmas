package kevinlee.xmas.gen

import hedgehog.*
import hedgehog.runner.*
import kevinlee.xmas.site.StackLogo

import java.nio.file.{Files, Path, Paths}
import scala.jdk.CollectionConverters.*

/** The browser shows an empty place for a logo with no file, and no compiler finds it. So these tests read the files. */
object StackLogosSpec extends Properties {

  override def tests: List[Test] = List(
    example("each logo has a file", files),
    example("the folder of the logos has only the logos that the site uses", noOthers),
    example("the list of sources has each file of the folder", sources),
  )

  /** The tests run in the root folder of the repository. */
  private val public: Path  = Paths.get("static", "public")
  private val folder: Path  = public.resolve("assets/logos")
  private val list: String  = "sources.txt"
  private val logosInFolder = Files.list(folder).iterator.asScala.map(_.getFileName.toString).filter(_ != list).toList

  def files: Result = StackLogo.all.map(_.path).filterNot(path => Files.isRegularFile(public.resolve(path))) ==== Nil

  def noOthers: Result =
    logosInFolder.sorted ==== StackLogo
      .all
      .map(_.file)
      .filter(_.startsWith("logos/"))
      .map(_.stripPrefix("logos/"))
      .sorted

  def sources: Result = {
    val text  = Files.readString(folder.resolve(list))
    val named = text.linesIterator.map(_.takeWhile(_ != ':')).toSet
    logosInFolder.filterNot(named.contains) ==== Nil
  }
}

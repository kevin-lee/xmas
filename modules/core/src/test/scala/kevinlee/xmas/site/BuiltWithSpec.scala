package kevinlee.xmas.site

import hedgehog.*
import hedgehog.runner.*
import kevinlee.xmas.i18n.Languages

object BuiltWithSpec extends Properties {

  override def tests: List[Test] = List(
    example("Scala 3 and Scala.js are the first items", scalaFirst),
    example("each item has its own name and its own https link, and a text", items),
    example("each item is in 1 group, and no group is empty", groups),
    example("each logo has its own file, and the panel uses each logo", logos),
    example("the host of a link has no scheme, no www and no slash at the end", hosts),
  )

  def scalaFirst: Result =
    BuiltWith.all.take(2).map(item => (item.name, item.group)) ====
      List(("Scala 3", StackGroup.Language), ("Scala.js", StackGroup.Language))

  def items: Result = Result.all(
    List(
      BuiltWith.all.map(_.name).distinct ==== BuiltWith.all.map(_.name),
      BuiltWith.all.map(_.link).distinct ==== BuiltWith.all.map(_.link),
      BuiltWith.all.filterNot(_.link.startsWith("https://")) ==== Nil,
      Languages.sites.flatMap(site => BuiltWith.all.filter(_.about(site.texts.libraries).trim.isEmpty)) ==== Nil,
    )
  )

  def groups: Result = Result.all(
    List(
      BuiltWith.byGroup.map { case (group, _) => group } ==== StackGroup.all,
      BuiltWith.byGroup.filter { case (_, items) => items.isEmpty } ==== Nil,
      BuiltWith.byGroup.flatMap { case (_, items) => items }.map(_.name).sorted ==== BuiltWith.all.map(_.name).sorted,
      StackGroup.all.map(_.code).distinct.length ==== StackGroup.all.length,
    )
  )

  def logos: Result = Result.all(
    List(
      StackLogo.all.map(_.path).distinct ==== StackLogo.all.map(_.path),
      StackLogo.all.diff(StackLogo.GitHub :: BuiltWith.all.map(_.logo)) ==== Nil,
      StackLogo.Cats.path ==== "assets/logos/cats.svg",
    )
  )

  def hosts: Result = {
    def host(link: String): String = StackItem("", StackGroup.Language, link, StackLogo.Code, _ => "").host
    Result.all(
      List(
        host("https://www.scala-lang.org") ==== "scala-lang.org",
        host("https://typelevel.org/cats/") ==== "typelevel.org/cats",
      )
    )
  }
}

package kevinlee.xmas.i18n

import cats.syntax.all.*
import cats.{Eq, Show}

/** The texts of the site in one language. The names are the names in the files in the folder `i18n`. */
final case class SiteTexts(
  page: SiteTexts.Page,
  form: SiteTexts.Form,
  link: SiteTexts.Link,
  gift: SiteTexts.Gift,
  player: SiteTexts.Player,
  builtWith: SiteTexts.BuiltWith,
  libraries: SiteTexts.Libraries,
)

object SiteTexts {

  final case class Page(
    loadingTitle: String,
    loadingNote: String,
    language: String,
    room: String,
  )

  final case class Form(
    title: String,
    lead: String,
    brokenLink: String,
    from: String,
    fromHint: String,
    fromMissing: String,
    to: String,
    toHint: String,
    toMissing: String,
    withoutName: String,
    messageLanguage: String,
    searchLanguage: String,
    noLanguage: String,
    greeting: String,
    submit: String,
  )

  final case class Link(
    ready: Template,
    readyForAnyone: String,
    lead: String,
    qrCode: String,
    address: String,
    copy: String,
    copied: String,
    selected: String,
    saveQrCode: String,
    share: String,
    where: String,
    socialMedia: String,
    socialMediaNote: String,
    privateMessage: String,
    privateMessageNote: String,
    shareTitle: Template,
    shareTitleForAnyone: String,
    visit: String,
    changeNames: String,
  )

  final case class Gift(
    tabTitle: Template,
    tabTitleForAnyone: String,
    heading: Template,
    headingForAnyone: String,
    enter: String,
    menu: String,
    backToLink: String,
    sendYourOwn: String,
    open: String,
    close: String,
  )

  final case class Player(
    name: String,
    play: String,
    pause: String,
    previous: String,
    next: String,
    mode: String,
    shuffle: String,
    inOrder: String,
    seek: String,
    volume: String,
    mute: String,
    unmute: String,
    muted: String,
    unfold: String,
    fold: String,
    openPlaylist: Template,
  )

  /** The badge and the pop-up with the libraries, and the names of their groups. */
  final case class BuiltWith(
    name: String,
    hint: String,
    intro: String,
    source: String,
    close: String,
    languages: String,
    scalaLibraries: String,
    tests: String,
    buildTools: String,
    webLibraries: String,
  )

  /** What the site uses each library, tool or font for. See `BuiltWith` in the package `site`. */
  final case class Libraries(
    scala3: String,
    scalaJs: String,
    tyrian: String,
    cats: String,
    catsEffect: String,
    kittens: String,
    circe: String,
    refined4s: String,
    scalaJsDom: String,
    hedgehog: String,
    sbt: String,
    scalablyTyped: String,
    sbtCrossproject: String,
    sbtDevoops: String,
    sbtGithubPages: String,
    scalafmt: String,
    scalafix: String,
    vite: String,
    vitePluginScalajs: String,
    typescript: String,
    threeJs: String,
    qrcodeGenerator: String,
    gochiHand: String,
    gaegu: String,
    playpenSans: String,
    notoSerif: String,
    kleeOne: String,
    wenkai: String,
    padauk: String,
    kavivanar: String,
    lakkiReddy: String,
    chilanka: String,
  )
}

/** A language that the site itself can use, and not only a message. */
final case class SiteLanguage(language: Language, texts: SiteTexts)

object SiteLanguage {

  given siteLanguageEq: Eq[SiteLanguage] = Eq.by(_.language)

  given siteLanguageShow: Show[SiteLanguage] = Show.show(_.language.show)

  def parse(code: String): Option[SiteLanguage] = Languages.sites.find(_.language.code === code)

  private def parts(code: String): List[String] = code.toLowerCase.split('-').toList

  /** The language of `languages` with the same first part as `wanted` and the most other parts in common. So `zh-TW` gets
    * `zh-Hant-TW` before `zh-Hans`.
    */
  private[i18n] def closest(languages: List[String], wanted: String): Option[String] = {
    val wantedParts = parts(wanted)
    languages
      .filter(code => parts(code).headOption === wantedParts.headOption)
      .maxByOption(code => parts(code).intersect(wantedParts).length)
  }

  /** The language for a visitor: the one that they chose, or the first language of their browser that the site has, or
    * English.
    */
  def choose(stored: Option[String], browser: List[String]): SiteLanguage =
    stored
      .flatMap(parse)
      .orElse(browser.collectFirstSome(closest(Languages.sites.map(_.language.code), _)).flatMap(parse))
      .getOrElse(Languages.English)
}

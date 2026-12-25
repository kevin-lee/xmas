package kevinlee.xmas.view

import kevinlee.xmas.i18n.{Greeting, Language}

/** The ids of the elements that the application finds by id. */
object Ids {

  /** The element that holds the canvas of the 3D room. */
  val Room: String = "room"

  val From: String            = "gift-from"
  val To: String              = "gift-to"
  val WithoutName: String     = "gift-without-name"
  val MessageLanguage: String = "message-language"
  val Wrap: String            = "wrap-gift"
  val SiteLanguage: String    = "site-language"
  val ShareTitle: String      = "share-title"
  val ShareUrl: String        = "share-url"
  val OtherUrl: String        = "other-url"
  val OtherTitle: String      = "other-title"
  val OtherNote: String       = "other-note"

  /** The pop-up with the languages of a message: its title, the search and the list. */
  val LanguagesDialog: String = "languages-dialog"
  val LanguagesTitle: String  = "languages-title"
  val LanguageSearch: String  = "language-search"
  val LanguageList: String    = "language-list"

  /** A language in the list of the pop-up. */
  def messageLanguage(language: Language): String = MessageLanguage + "-" + language.code

  /** The choice of one way to start the message. */
  def greeting(greeting: Greeting): String = "gift-greeting-" + greeting.id

  /** The button that opens and closes the gift. */
  val GiftButton: String = "gift-button"

  /** The button with the Scala logo, the pop-up that it opens, and the title of the pop-up. */
  val BuiltWithButton: String = "built-with-button"
  val BuiltWithDialog: String = "built-with"
  val BuiltWithTitle: String  = "built-with-title"

  /** The music player: the record button that opens it, the key that collapses it, and its body. */
  val PlayerTab: String  = "player-tab"
  val PlayerFold: String = "player-fold"
  val PlayerBody: String = "player-body"
}

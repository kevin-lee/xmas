package kevinlee.xmas.view

import kevinlee.xmas.i18n.{SiteTexts, Template}
import kevinlee.xmas.model.GiftCard

/** The texts of the site that have the name of the receiver, when there is one. */
object Texts {

  private def withReceiver(card: GiftCard, named: Template, anyone: String): String =
    card.to.fold(anyone)(to => named.fill(to.name.value))

  /** The title of the browser tab of a gift. */
  def tabTitleFor(texts: SiteTexts, card: GiftCard): String =
    withReceiver(card, texts.gift.tabTitle, texts.gift.tabTitleForAnyone)

  /** The heading of the welcome screen, and of the gift page with no room. */
  def headingFor(texts: SiteTexts, card: GiftCard): String =
    withReceiver(card, texts.gift.heading, texts.gift.headingForAnyone)

  /** The title of the link in the share sheet of the device. */
  def shareTitleFor(texts: SiteTexts, card: GiftCard): String =
    withReceiver(card, texts.link.shareTitle, texts.link.shareTitleForAnyone)

  /** The title of the page with the link. The sender reads it. */
  def readyFor(texts: SiteTexts, card: GiftCard): String =
    withReceiver(card, texts.link.ready, texts.link.readyForAnyone)
}

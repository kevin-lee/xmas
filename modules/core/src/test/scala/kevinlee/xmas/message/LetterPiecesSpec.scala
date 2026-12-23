package kevinlee.xmas.message

import hedgehog.*
import hedgehog.runner.*
import kevinlee.xmas.XmasGens
import kevinlee.xmas.i18n.Languages
import kevinlee.xmas.model.Graphemes

object LetterPiecesSpec extends Properties {

  override def tests: List[Test] = List(
    example("letters that make 1 shape together stay together in the South Asian scripts", syllables),
    example("a word with a line above its letters is 1 piece, so that nothing cuts the line", lines),
    example("a joined letter is 1 piece in the scripts with no line above the letters", noLines),
    example("a Tamil letter with a dot is alone, but not in the 2 joined shapes", tamil),
    example("a sign that keeps 2 letters apart does not join them", apart),
    example("Arabic letters stay together until a letter that does not join the next one", arabic),
    example("the letters of Urdu, Persian and Shahmukhi join too", otherArabic),
    example("vowel marks do not change where Arabic letters join", arabicMarks),
    example("Hebrew letters, and the letters of the other languages, are alone", alone),
    example("a mark or a space is not a part of a word", marks),
    property("the pieces of a text are the whole text, and no letter is split", keepsAll),
    property("no piece of a message has a space in it", noSpaces),
  )

  private def parts(of: String => List[String])(texts: (String, List[String])*): Result =
    Result.all(texts.toList.map { case (text, pieces) => of(text) ==== pieces })

  private def splits(texts: (String, List[String])*): Result = parts(LetterPieces.split)(texts*)

  def syllables: Result = parts(LetterPieces.smallest)(
    "क्रिसमस"    -> List("क्रि", "स", "म", "स"),
    "हार्दिक"    -> List("हा", "र्दि", "क"),
    "শুভেচ্ছা"   -> List("শু", "ভে", "চ্ছা"),
    "ਕ੍ਰਿਸਮਸ"    -> List("ਕ੍ਰਿ", "ਸ", "ਮ", "ਸ"),
    "હાર્દિક"    -> List("હા", "ર્દિ", "ક"),
    "క్రిస్మస్"  -> List("క్రి", "స్మ", "స్"),
    "ವರ್ಷದ"      -> List("ವ", "ರ್ಷ", "ದ"),
    "പുതുവത്സര"  -> List("പു", "തു", "വ", "ത്സ", "ര"),
    "අවුරුද්දක්" -> List("අ", "වු", "රු", "ද්ද", "ක්"),
    "ශ්‍රී"      -> List("ශ්‍රී"),
  )

  def lines: Result = splits(
    "क्रिसमस की" -> List("क्रिसमस", " ", "की"),
    "रहे।"       -> List("रहे", "।"),
    "नेहा, २"    -> List("नेहा", ",", " ", "२"),
    "শুভেচ্ছা!"  -> List("শুভেচ্ছা", "!"),
    "ਪਿਆਰ ਨਾਲ"   -> List("ਪਿਆਰ", " ", "ਨਾਲ"),
    "नेहाEmma"   -> List("नेहा", "E", "m", "m", "a"),
  )

  def noLines: Result = splits(
    "હાર્દિક"   -> List("હા", "ર્દિ", "ક"),
    "క్రిస్మస్" -> List("క్రి", "స్మ", "స్"),
    "ವರ್ಷದ"     -> List("ವ", "ರ್ಷ", "ದ"),
  )

  def tamil: Result = splits(
    "புத்தாண்டு" -> List("பு", "த்", "தா", "ண்", "டு"),
    "லக்ஷ்மி"    -> List("ல", "க்ஷ்", "மி"),
    "ஸ்ரீ"       -> List("ஸ்ரீ"),
  )

  def apart: Result = Result.all(
    List(
      parts(LetterPieces.smallest)("क्\u200cष" -> List("क्\u200c", "ष")),
      splits("می\u200cکنم"                     -> List("می\u200c", "کنم")),
    )
  )

  def arabic: Result = splits(
    "عيد"   -> List("عيد"),
    "ميلاد" -> List("ميلا", "د"),
    "وعام"  -> List("و", "عا", "م"),
    "محمد"  -> List("محمد"),
    "مليئة" -> List("مليئة"),
    "شيء"   -> List("شي", "ء"),
  )

  def otherArabic: Result = splits(
    "خوشیوں" -> List("خو", "شیو", "ں"),
    "بھرا"   -> List("بھر", "ا"),
    "آرزو"   -> List("آ", "ر", "ز", "و"),
    "تہاڈے"  -> List("تہا", "ڈ", "ے"),
    "گرامی"  -> List("گر", "ا", "می"),
    "پاݨی"   -> List("پا", "ݨی"),
  )

  def arabicMarks: Result = splits("مُحَمَّد" -> List("مُحَمَّد"), "دَرس" -> List("دَ", "ر", "س"))

  def alone: Result = splits(
    "שמח"   -> List("ש", "מ", "ח"),
    "Zoë"   -> List("Z", "o", "ë"),
    "지우"    -> List("지", "우"),
    "ខ្មែរ" -> List("ខ្មែ", "រ"),
  )

  def marks: Result = splits(
    "رہے۔"   -> List("ر", "ہے", "۔"),
    "നേഹ, x" -> List("നേ", "ഹ", ",", " ", "x"),
    "علي،"   -> List("علي", "،"),
    "الـ1"   -> List("ا", "لـ", "1"),
  )

  def keepsAll: Property =
    for {
      name <- XmasGens.genName.forAll
      text   = name.value
      pieces = LetterPieces.split(text)
    } yield Result.all(
      List(
        pieces.mkString ==== text,
        pieces.flatMap(Graphemes.split) ==== Graphemes.split(text),
      )
    )

  def noSpaces: Property =
    for {
      language <- Gen.elementUnsafe(Languages.all).forAll
      texts  = language.message
      pieces =
        List(texts.christmas, texts.newYear, texts.wish, texts.closing).flatMap(text => LetterPieces.split(text.plain))
    } yield pieces.filter(piece => piece.contains(' ') && piece.trim.nonEmpty) ==== Nil

}

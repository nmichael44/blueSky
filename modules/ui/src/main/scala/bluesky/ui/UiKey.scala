package bluesky.ui

import scala.annotation.switch

/** Presentation-agnostic logical key identifiers shared across the LWJGL 3 client and future clients. */
enum UiKey(val tag: Int) derives CanEqual:
  case Q extends UiKey(UiKey.QTag)
  case W extends UiKey(UiKey.WTag)
  case E extends UiKey(UiKey.ETag)
  case R extends UiKey(UiKey.RTag)
  case A extends UiKey(UiKey.ATag)
  case S extends UiKey(UiKey.STag)
  case H extends UiKey(UiKey.HTag)
  case P extends UiKey(UiKey.PTag)
  case F extends UiKey(UiKey.FTag)
  case T extends UiKey(UiKey.TTag)
  case Escape extends UiKey(UiKey.EscapeTag)
  case Digit1 extends UiKey(UiKey.Digit1Tag)
  case Digit2 extends UiKey(UiKey.Digit2Tag)
  case Digit3 extends UiKey(UiKey.Digit3Tag)
  case Digit4 extends UiKey(UiKey.Digit4Tag)
  case Digit5 extends UiKey(UiKey.Digit5Tag)
  case Digit6 extends UiKey(UiKey.Digit6Tag)
  case Digit7 extends UiKey(UiKey.Digit7Tag)
  case Digit8 extends UiKey(UiKey.Digit8Tag)
  case Digit9 extends UiKey(UiKey.Digit9Tag)
  case C extends UiKey(UiKey.CTag)

  def label: String =
    (tag: @switch) match
      case UiKey.QTag      => "Q"
      case UiKey.WTag      => "W"
      case UiKey.ETag      => "E"
      case UiKey.RTag      => "R"
      case UiKey.ATag      => "A"
      case UiKey.STag      => "S"
      case UiKey.HTag      => "H"
      case UiKey.PTag      => "P"
      case UiKey.FTag      => "F"
      case UiKey.TTag      => "T"
      case UiKey.EscapeTag => "ESC"
      case UiKey.Digit1Tag => "1"
      case UiKey.Digit2Tag => "2"
      case UiKey.Digit3Tag => "3"
      case UiKey.Digit4Tag => "4"
      case UiKey.Digit5Tag => "5"
      case UiKey.Digit6Tag => "6"
      case UiKey.Digit7Tag => "7"
      case UiKey.Digit8Tag => "8"
      case UiKey.Digit9Tag => "9"
      case UiKey.CTag      => "C"
      case other           => throw IllegalStateException(s"Unhandled UiKey tag: $other")
  end label

end UiKey

object UiKey:
  inline val QTag = 0
  inline val WTag = 1
  inline val ETag = 2
  inline val RTag = 3
  inline val ATag = 4
  inline val STag = 5
  inline val HTag = 6
  inline val PTag = 7
  inline val FTag = 8
  inline val TTag = 9
  inline val EscapeTag = 10
  inline val Digit1Tag = 11
  inline val Digit2Tag = 12
  inline val Digit3Tag = 13
  inline val Digit4Tag = 14
  inline val Digit5Tag = 15
  inline val Digit6Tag = 16
  inline val Digit7Tag = 17
  inline val Digit8Tag = 18
  inline val Digit9Tag = 19
  inline val CTag = 20

  /** Maps digit keys `Digit1..Digit9` to control group slot `1..9`. */
  def controlGroupSlot(key: UiKey): Option[Int] =
    (key.tag: @switch) match
      case Digit1Tag => Some(1)
      case Digit2Tag => Some(2)
      case Digit3Tag => Some(3)
      case Digit4Tag => Some(4)
      case Digit5Tag => Some(5)
      case Digit6Tag => Some(6)
      case Digit7Tag => Some(7)
      case Digit8Tag => Some(8)
      case Digit9Tag => Some(9)
      case _         => None
  end controlGroupSlot

end UiKey

package bluesky.ui

import scala.annotation.switch

/** Presentation-agnostic logical key identifiers shared across JavaFX, LWJGL 3, and future clients. */
enum UiKey(val tag: Int) derives CanEqual:
  case Q extends UiKey(UiKey.TagQ)
  case W extends UiKey(UiKey.TagW)
  case E extends UiKey(UiKey.TagE)
  case R extends UiKey(UiKey.TagR)
  case A extends UiKey(UiKey.TagA)
  case S extends UiKey(UiKey.TagS)
  case H extends UiKey(UiKey.TagH)
  case P extends UiKey(UiKey.TagP)
  case F extends UiKey(UiKey.TagF)
  case T extends UiKey(UiKey.TagT)
  case Escape extends UiKey(UiKey.TagEscape)
  case Digit1 extends UiKey(UiKey.TagDigit1)
  case Digit2 extends UiKey(UiKey.TagDigit2)
  case Digit3 extends UiKey(UiKey.TagDigit3)
  case Digit4 extends UiKey(UiKey.TagDigit4)
  case Digit5 extends UiKey(UiKey.TagDigit5)
  case Digit6 extends UiKey(UiKey.TagDigit6)
  case Digit7 extends UiKey(UiKey.TagDigit7)
  case Digit8 extends UiKey(UiKey.TagDigit8)
  case Digit9 extends UiKey(UiKey.TagDigit9)

  def label: String =
    (tag: @switch) match
      case UiKey.TagQ      => "Q"
      case UiKey.TagW      => "W"
      case UiKey.TagE      => "E"
      case UiKey.TagR      => "R"
      case UiKey.TagA      => "A"
      case UiKey.TagS      => "S"
      case UiKey.TagH      => "H"
      case UiKey.TagP      => "P"
      case UiKey.TagF      => "F"
      case UiKey.TagT      => "T"
      case UiKey.TagEscape => "ESC"
      case UiKey.TagDigit1 => "1"
      case UiKey.TagDigit2 => "2"
      case UiKey.TagDigit3 => "3"
      case UiKey.TagDigit4 => "4"
      case UiKey.TagDigit5 => "5"
      case UiKey.TagDigit6 => "6"
      case UiKey.TagDigit7 => "7"
      case UiKey.TagDigit8 => "8"
      case UiKey.TagDigit9 => "9"
      case other           => throw IllegalStateException(s"Unhandled UiKey tag: $other")
  end label

end UiKey

object UiKey:
  inline val TagQ = 0
  inline val TagW = 1
  inline val TagE = 2
  inline val TagR = 3
  inline val TagA = 4
  inline val TagS = 5
  inline val TagH = 6
  inline val TagP = 7
  inline val TagF = 8
  inline val TagT = 9
  inline val TagEscape = 10
  inline val TagDigit1 = 11
  inline val TagDigit2 = 12
  inline val TagDigit3 = 13
  inline val TagDigit4 = 14
  inline val TagDigit5 = 15
  inline val TagDigit6 = 16
  inline val TagDigit7 = 17
  inline val TagDigit8 = 18
  inline val TagDigit9 = 19

  /** Maps digit keys `Digit1..Digit9` to control group slot `1..9`. */
  def controlGroupSlot(key: UiKey): Option[Int] =
    (key.tag: @switch) match
      case TagDigit1 => Some(1)
      case TagDigit2 => Some(2)
      case TagDigit3 => Some(3)
      case TagDigit4 => Some(4)
      case TagDigit5 => Some(5)
      case TagDigit6 => Some(6)
      case TagDigit7 => Some(7)
      case TagDigit8 => Some(8)
      case TagDigit9 => Some(9)
      case _         => None
  end controlGroupSlot

end UiKey

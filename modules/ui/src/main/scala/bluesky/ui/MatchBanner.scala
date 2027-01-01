package bluesky.ui

import bluesky.core.model.{ MatchOutcome, PlayerId }
import scala.annotation.switch

/** Colour family of the end-of-match banner, from the viewing player's perspective. */
enum BannerTone(val tag: Int) derives CanEqual:
  case Victory extends BannerTone(BannerTone.VictoryTag)
  case Defeat extends BannerTone(BannerTone.DefeatTag)
  case Draw extends BannerTone(BannerTone.DrawTag)
end BannerTone

object BannerTone:
  inline val VictoryTag = 0
  inline val DefeatTag = 1
  inline val DrawTag = 2
end BannerTone

/** Presentation-agnostic end-of-match banner for the LWJGL client and future clients.
  *
  * @param message     centred banner text (e.g. `VICTORY!`)
  * @param titlePrefix compact window-title prefix including its trailing space (e.g. `[VICTORY!] `)
  * @param tone        colour family to draw the banner in
  */
final case class MatchBanner(message: String, titlePrefix: String, tone: BannerTone) derives CanEqual

object MatchBanner:
  private val VictoryBanner: MatchBanner = MatchBanner("VICTORY!", "[VICTORY!] ", BannerTone.Victory)
  private val DrawBanner: MatchBanner = MatchBanner("DRAW", "[DRAW] ", BannerTone.Draw)

  /** The banner `viewer` should see for `outcome`, or `None` while the match is still `Ongoing`. */
  def forOutcome(outcome: MatchOutcome, viewer: PlayerId): Option[MatchBanner] =
    (outcome.tag: @switch) match
      case MatchOutcome.OngoingTag => None
      case MatchOutcome.WonTag     =>
        val winner: PlayerId = outcome.asInstanceOf[MatchOutcome.Won].winner
        if winner == viewer then Some(VictoryBanner)
        else
          Some(
            MatchBanner(
              s"DEFEAT (Player ${winner.value} Wins)",
              s"[DEFEAT - P${winner.value} WINS] ",
              BannerTone.Defeat,
            ),
          )
      case MatchOutcome.DrawTag => Some(DrawBanner)
      case other                => throw IllegalStateException(s"Unhandled MatchOutcome tag: $other")
  end forOutcome
end MatchBanner

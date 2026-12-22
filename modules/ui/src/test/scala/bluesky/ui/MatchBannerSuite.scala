package bluesky.ui

import bluesky.core.model.{ MatchOutcome, PlayerId }
import munit.FunSuite

final class MatchBannerSuite extends FunSuite:

  private val player1: PlayerId = PlayerId(1)
  private val player2: PlayerId = PlayerId(2)

  test("no banner while the match is Ongoing"):
    assertEquals(MatchBanner.forOutcome(MatchOutcome.Ongoing, player1), None)

  test("Won shows VICTORY to the winner and DEFEAT naming the winner to everyone else"):
    val victory: Option[MatchBanner] = MatchBanner.forOutcome(MatchOutcome.Won(player1), player1)
    assertEquals(victory.map(_.message), Some("VICTORY!"))
    assertEquals(victory.map(_.titlePrefix), Some("[VICTORY!] "))
    assertEquals(victory.map(_.tone), Some(BannerTone.Victory))

    val defeat: Option[MatchBanner] = MatchBanner.forOutcome(MatchOutcome.Won(player1), player2)
    assertEquals(defeat.map(_.message), Some("DEFEAT (Player 1 Wins)"))
    assertEquals(defeat.map(_.titlePrefix), Some("[DEFEAT - P1 WINS] "))
    assertEquals(defeat.map(_.tone), Some(BannerTone.Defeat))

  test("Draw shows the same DRAW banner to every player"):
    val forP1: Option[MatchBanner] = MatchBanner.forOutcome(MatchOutcome.Draw, player1)
    assertEquals(forP1.map(_.message), Some("DRAW"))
    assertEquals(forP1.map(_.titlePrefix), Some("[DRAW] "))
    assertEquals(forP1.map(_.tone), Some(BannerTone.Draw))
    assertEquals(MatchBanner.forOutcome(MatchOutcome.Draw, player2), forP1)

end MatchBannerSuite

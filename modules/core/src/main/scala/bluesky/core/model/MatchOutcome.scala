package bluesky.core.model

/** Lifecycle of a match: still being played, won by a single surviving player, or drawn.
  *
  * A match leaves `Ongoing` at most once; `Won` and `Draw` are terminal.
  */
enum MatchOutcome(val tag: Int) derives CanEqual:
  case Ongoing extends MatchOutcome(MatchOutcome.OngoingTag)
  case Won(winner: PlayerId) extends MatchOutcome(MatchOutcome.WonTag)
  case Draw extends MatchOutcome(MatchOutcome.DrawTag)

  def isOngoing: Boolean = tag == MatchOutcome.OngoingTag
  def isOver: Boolean = tag != MatchOutcome.OngoingTag

  /** The sole surviving player when the match was won, otherwise `None`. */
  def winningPlayer: Option[PlayerId] =
    if tag == MatchOutcome.WonTag then Some(this.asInstanceOf[MatchOutcome.Won].winner) else None
  end winningPlayer
end MatchOutcome

object MatchOutcome:
  inline val OngoingTag = 0
  inline val WonTag = 1
  inline val DrawTag = 2
end MatchOutcome

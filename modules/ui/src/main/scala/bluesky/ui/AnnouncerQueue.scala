package bluesky.ui

import scala.annotation.switch

/** Decides what the announcer says next, so that lines neither talk over each other nor come too late to matter. */
final class AnnouncerQueue:
  import AnnouncerQueue.*

  private var playing: Option[VoiceLine] = None
  private var waiting: Vector[Request] = Vector.empty

  /** Asks for a line. One that is already playing or waiting is not said again. */
  def request(line: VoiceLine, nowNanos: Long): Unit =
    if !playing.contains(line) && !waiting.exists(_.line == line) then
      waiting = waiting :+ Request(line, nowNanos)
  end request

  /** The line to start now, cutting off the current one, or `None` to leave things as they are. Call it every frame.
    *
    * @param isPlaying whether the line returned last is still being spoken
    */
  def next(nowNanos: Long, isPlaying: Boolean): Option[VoiceLine] =
    if !isPlaying then playing = None
    waiting = waiting.filter(request => nowNanos - request.sinceNanos <= maxWaitNanos(request.line.group))
    val chosen: Option[VoiceLine] =
      waiting
        .minByOption(_.line.group.tag)
        .map(_.line)
        .filter(line => playing.forall(canInterrupt(line, _)))
    chosen.foreach: line =>
      waiting = waiting.filterNot(_.line == line)
      playing = Some(line)
    chosen
  end next

end AnnouncerQueue

object AnnouncerQueue:
  private inline val MatchWaitNanos = 10_000_000_000L
  private inline val AlarmWaitNanos = 3_000_000_000L
  private inline val RefusalWaitNanos = 300_000_000L
  private inline val NoticeWaitNanos = 5_000_000_000L

  private final case class Request(line: VoiceLine, sinceNanos: Long)

  private def maxWaitNanos(group: VoiceGroup): Long =
    (group.tag: @switch) match
      case VoiceGroup.MatchTag   => MatchWaitNanos
      case VoiceGroup.AlarmTag   => AlarmWaitNanos
      case VoiceGroup.RefusalTag => RefusalWaitNanos
      case VoiceGroup.NoticeTag  => NoticeWaitNanos
      case other                 => throw IllegalStateException(s"The announcer does not speak VoiceGroup tag: $other")
  end maxWaitNanos

  /** Match results and alarms cut off anything less important, and a refusal replaces the refusal before it. */
  private def canInterrupt(line: VoiceLine, current: VoiceLine): Boolean =
    if line.group == VoiceGroup.Refusal then current.group == VoiceGroup.Refusal
    else line.group != VoiceGroup.Notice && line.group.tag < current.group.tag
  end canInterrupt

end AnnouncerQueue

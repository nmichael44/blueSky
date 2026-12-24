package bluesky.ui

import bluesky.core.model.{ UnitKindId, UnitKinds }
import scala.collection.immutable.IntMap

/** Languages the voice lines have been recorded in. `code` is what the `--voice` flag and the sound folders use. */
enum VoiceLanguage(val tag: Int, val code: String) derives CanEqual:
  case English extends VoiceLanguage(VoiceLanguage.EnglishTag, "en")
  case Greek extends VoiceLanguage(VoiceLanguage.GreekTag, "el")
end VoiceLanguage

object VoiceLanguage:
  inline val EnglishTag = 0
  inline val GreekTag = 1

  def fromCode(code: String): Option[VoiceLanguage] = values.find(_.code == code)
end VoiceLanguage

/** What a voice line is about. All but `Response` are spoken by the announcer, lower tags first. */
enum VoiceGroup(val tag: Int) derives CanEqual:
  /** The match starts or ends. */
  case Match extends VoiceGroup(VoiceGroup.MatchTag)

  /** Something bad happened that the player may not have seen. */
  case Alarm extends VoiceGroup(VoiceGroup.AlarmTag)

  /** Why the game did not do what the player just asked for. */
  case Refusal extends VoiceGroup(VoiceGroup.RefusalTag)

  /** Something is finished or used up. */
  case Notice extends VoiceGroup(VoiceGroup.NoticeTag)

  /** A unit answers the player. */
  case Response extends VoiceGroup(VoiceGroup.ResponseTag)
end VoiceGroup

object VoiceGroup:
  inline val MatchTag = 0
  inline val AlarmTag = 1
  inline val RefusalTag = 2
  inline val NoticeTag = 3
  inline val ResponseTag = 4
end VoiceGroup

/** One thing the game can say, in one or more variants.
  *
  * @param id      its section in `tools/voices/<language>.txt`
  * @param inOrder whether the variants play in the order they were written, instead of shuffled
  */
final case class VoiceLine(id: String, group: VoiceGroup, inOrder: Boolean, gain: Float) derives CanEqual

/** Everything one kind of unit says. */
final case class UnitVoice(
  ready: VoiceLine,
  select: VoiceLine,
  move: VoiceLine,
  attack: VoiceLine,
  annoyed: VoiceLine,
):
  def lines: Vector[VoiceLine] = Vector(ready, select, move, attack, annoyed)
end UnitVoice

object VoiceLine:
  private inline val FullGain = 1.0f
  private inline val WorkerReadyGain = 0.55f

  val MatchStart: VoiceLine = line("match_start", VoiceGroup.Match)
  val Victory: VoiceLine = line("victory", VoiceGroup.Match)
  val Defeat: VoiceLine = line("defeat", VoiceGroup.Match)
  val Draw: VoiceLine = line("draw", VoiceGroup.Match)

  val ArmyUnderAttack: VoiceLine = line("army_under_attack", VoiceGroup.Alarm)
  val WorkersUnderAttack: VoiceLine = line("workers_under_attack", VoiceGroup.Alarm)
  val BaseUnderAttack: VoiceLine = line("base_under_attack", VoiceGroup.Alarm)
  val BuildingLost: VoiceLine = line("building_lost", VoiceGroup.Alarm)
  val ConstructionFailed: VoiceLine = line("construction_failed", VoiceGroup.Alarm)
  val ConstructionPaused: VoiceLine = line("construction_paused", VoiceGroup.Alarm)
  val ConnectionLost: VoiceLine = line("connection_lost", VoiceGroup.Alarm)
  val GamesDiverged: VoiceLine = line("games_diverged", VoiceGroup.Alarm)

  val NotEnoughMinerals: VoiceLine = line("not_enough_minerals", VoiceGroup.Refusal)
  val NotEnoughGas: VoiceLine = line("not_enough_gas", VoiceGroup.Refusal)
  val NotEnoughSupply: VoiceLine = line("not_enough_supply", VoiceGroup.Refusal)
  val BuildingRequired: VoiceLine = line("building_required", VoiceGroup.Refusal)
  val CannotBuildHere: VoiceLine = line("cannot_build_here", VoiceGroup.Refusal)
  val RefineryNeedsGeyser: VoiceLine = line("refinery_needs_geyser", VoiceGroup.Refusal)
  val SiteUnreachable: VoiceLine = line("site_unreachable", VoiceGroup.Refusal)
  val WorkerNeeded: VoiceLine = line("worker_needed", VoiceGroup.Refusal)
  val RefineryRequired: VoiceLine = line("refinery_required", VoiceGroup.Refusal)
  val WorkerBusy: VoiceLine = line("worker_busy", VoiceGroup.Refusal)
  val FogLocked: VoiceLine = line("fog_locked", VoiceGroup.Refusal)

  val BuildingComplete: VoiceLine = line("building_complete", VoiceGroup.Notice)
  val SupplyBlocked: VoiceLine = line("supply_blocked", VoiceGroup.Notice)
  val MineralsDepleted: VoiceLine = line("minerals_depleted", VoiceGroup.Notice)
  val GeyserDepleted: VoiceLine = line("geyser_depleted", VoiceGroup.Notice)
  val WorkersIdle: VoiceLine = line("workers_idle", VoiceGroup.Notice)
  val WaitingForPlayer: VoiceLine = line("waiting_for_player", VoiceGroup.Notice)

  val WorkerBuild: VoiceLine = line("worker_build", VoiceGroup.Response)

  private val Worker: UnitVoice = unitVoice("worker", WorkerReadyGain)

  /** Voices by `UnitKindId`. Buildings have none. */
  val OfUnits: IntMap[UnitVoice] = IntMap(
    UnitKinds.Worker.value -> Worker,
    UnitKinds.Marine.value -> unitVoice("marine", FullGain),
    UnitKinds.Scout.value -> unitVoice("scout", FullGain),
    UnitKinds.ArtilleryTank.value -> unitVoice("tank", FullGain),
  )

  val All: Vector[VoiceLine] =
    Vector(
      MatchStart,
      Victory,
      Defeat,
      Draw,
      ArmyUnderAttack,
      WorkersUnderAttack,
      BaseUnderAttack,
      BuildingLost,
      ConstructionFailed,
      ConstructionPaused,
      ConnectionLost,
      GamesDiverged,
      NotEnoughMinerals,
      NotEnoughGas,
      NotEnoughSupply,
      BuildingRequired,
      CannotBuildHere,
      RefineryNeedsGeyser,
      SiteUnreachable,
      WorkerNeeded,
      RefineryRequired,
      WorkerBusy,
      FogLocked,
      BuildingComplete,
      SupplyBlocked,
      MineralsDepleted,
      GeyserDepleted,
      WorkersIdle,
      WaitingForPlayer,
      WorkerBuild,
    ) ++ OfUnits.valuesIterator.flatMap(_.lines)

  def ofUnit(kind: UnitKindId): Option[UnitVoice] = OfUnits.get(kind.value)

  private def line(id: String, group: VoiceGroup): VoiceLine =
    VoiceLine(id, group, inOrder = false, gain = FullGain)
  end line

  private def unitVoice(name: String, readyGain: Float): UnitVoice =
    UnitVoice(
      ready = VoiceLine(s"${name}_ready", VoiceGroup.Notice, inOrder = false, gain = readyGain),
      select = line(s"${name}_select", VoiceGroup.Response),
      move = line(s"${name}_move", VoiceGroup.Response),
      attack = line(s"${name}_attack", VoiceGroup.Response),
      annoyed = VoiceLine(s"${name}_annoyed", VoiceGroup.Response, inOrder = true, gain = FullGain),
    )
  end unitVoice

end VoiceLine

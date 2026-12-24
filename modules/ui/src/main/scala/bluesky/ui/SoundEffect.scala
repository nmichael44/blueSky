package bluesky.ui

/** A sound without words, made by `tools/sounds`.
  *
  * @param id       its sound files are called `<id>_1.ogg`, `<id>_2.ogg` and so on
  * @param variants how many of them there are
  */
enum SoundEffect(val tag: Int, val id: String, val variants: Int) derives CanEqual:
  /** The player chose the place for a new building. */
  case ConstructionOrdered extends SoundEffect(SoundEffect.ConstructionOrderedTag, "construction_ordered", 3)
end SoundEffect

object SoundEffect:
  inline val ConstructionOrderedTag = 0
end SoundEffect

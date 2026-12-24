package bluesky.renderergl

import bluesky.ui.{ VoiceLanguage, VoiceLine }
import munit.FunSuite

final class SoundPlayerSuite extends FunSuite:
  private inline val MinSeconds = 0.3
  private inline val MaxSeconds = 8.0

  VoiceLanguage.values.foreach: language =>
    test(s"every '${language.code}' voice line has sound files that decode to a sensible length"):
      val files: Map[String, Vector[String]] = SoundPlayer.clipFiles(language)
      assertEquals(files.keySet, VoiceLine.All.map(_.id).toSet)
      assertSensibleLengths(files)

  test("every sound effect has sound files that decode to a sensible length"):
    assertSensibleLengths(SoundPlayer.effectFiles)

  test("all languages have the same variants"):
    val variants: Array[Map[String, Int]] =
      VoiceLanguage.values.map(language => SoundPlayer.clipFiles(language).view.mapValues(_.size).toMap)
    assertEquals(variants.toSet.size, 1)

  private def assertSensibleLengths(files: Map[String, Vector[String]]): Unit =
    files.valuesIterator.flatten.foreach: path =>
      val seconds: Double =
        SoundPlayer.decode(path)((samples, sampleRate) => samples.remaining().toDouble / sampleRate)
      assert(seconds >= MinSeconds && seconds <= MaxSeconds, s"$path lasts $seconds seconds")
  end assertSensibleLengths

end SoundPlayerSuite

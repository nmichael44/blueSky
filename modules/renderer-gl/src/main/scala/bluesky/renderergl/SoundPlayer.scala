package bluesky.renderergl

import bluesky.ui.{ AnnouncerQueue, SoundEffect, VoiceGroup, VoiceLanguage, VoiceLine }
import java.io.InputStream
import java.nio.{ ByteBuffer, ShortBuffer }
import java.nio.charset.StandardCharsets
import org.lwjgl.openal.{ AL, ALC, ALCCapabilities }
import org.lwjgl.openal.AL10.*
import org.lwjgl.openal.ALC10.*
import org.lwjgl.stb.STBVorbis.stb_vorbis_decode_memory
import org.lwjgl.system.{ MemoryStack, MemoryUtil }
import org.lwjgl.system.MemoryUtil.NULL
import org.lwjgl.system.libc.LibCStdlib
import scala.collection.mutable
import scala.util.Random

/** Plays voice lines and sound effects through OpenAL. The announcer, units answering the player, and effects can be
  * heard at the same time, but only one of each.
  *
  * All methods must be called from the thread that opened it.
  */
final class SoundPlayer private (
  device: Long,
  context: Long,
  voices: Map[String, Vector[Int]],
  effects: Map[String, Vector[Int]],
):
  import SoundPlayer.*

  private val announcer: Int = alGenSources()
  private val responder: Int = alGenSources()
  private val effector: Int = alGenSources()
  private val queue: AnnouncerQueue = new AnnouncerQueue()
  private val random: Random = new Random()
  private val lastVariants = mutable.HashMap.empty[String, Int]

  /** The announcer speaks when it is their turn, a unit at once. Without a language, nobody speaks. */
  def say(line: VoiceLine): Unit =
    if voices.nonEmpty then
      if line.group == VoiceGroup.Response then speak(responder, line)
      else queue.request(line, System.nanoTime())
  end say

  def play(effect: SoundEffect): Unit =
    start(effector, effect.id, effects(effect.id), inOrder = false, FullGain)
  end play

  /** Call it every frame. Muted lines go on silently, so that nothing old is said when the sound comes back. */
  def update(muted: Boolean): Unit =
    alListenerf(AL_GAIN, if muted then 0.0f else 1.0f)
    val isPlaying: Boolean = alGetSourcei(announcer, AL_SOURCE_STATE) == AL_PLAYING
    queue.next(System.nanoTime(), isPlaying).foreach(speak(announcer, _))
  end update

  def dispose(): Unit =
    Vector(announcer, responder, effector).foreach: source =>
      alSourceStop(source)
      alDeleteSources(source)
    (voices.valuesIterator ++ effects.valuesIterator).flatten.foreach(buffer => alDeleteBuffers(buffer))
    closeDevice(device, context)
  end dispose

  private def speak(source: Int, line: VoiceLine): Unit =
    start(source, line.id, voices(line.id), line.inOrder, line.gain)
  end speak

  private def start(source: Int, id: String, variants: Vector[Int], inOrder: Boolean, gain: Float): Unit =
    val chosen: Int = nextVariant(id, variants.size, inOrder)
    lastVariants.update(id, chosen)
    alSourceStop(source)
    alSourcei(source, AL_BUFFER, variants(chosen))
    alSourcef(source, AL_GAIN, gain)
    alSourcePlay(source)
  end start

  /** Any variant but the last one, or the one after it when the order matters. */
  private def nextVariant(id: String, count: Int, inOrder: Boolean): Int =
    lastVariants.get(id) match
      case None                     => if inOrder then 0 else random.nextInt(count)
      case Some(last) if count == 1 => last
      case Some(last) if inOrder    => (last + 1) % count
      case Some(last)               => (last + 1 + random.nextInt(count - 1)) % count
  end nextVariant

end SoundPlayer

object SoundPlayer:
  private inline val IndexFile = "index.txt"
  private inline val FullGain = 1.0f

  /** Opens the default audio device, or returns `None` with a message when there is none: the game also works without
    * sound. Missing or broken sound files fail at startup, never mid-game. Without a `language` there are only effects.
    */
  def open(language: Option[VoiceLanguage]): Option[SoundPlayer] =
    val voiceFiles: Map[String, Vector[String]] = language.fold(Map.empty)(clipFiles)
    val device: Long = alcOpenDevice(null.asInstanceOf[ByteBuffer])
    val context: Long = if device == NULL then NULL else alcCreateContext(device, null.asInstanceOf[Array[Int]])
    if context == NULL then
      if device != NULL then alcCloseDevice(device)
      System.err.println("No audio device found, so there will be no sound")
      None
    else
      var opened: Option[SoundPlayer] = None
      try
        alcMakeContextCurrent(context)
        val capabilities: ALCCapabilities = ALC.createCapabilities(device).nn
        AL.createCapabilities(capabilities)
        // Nothing comes from a place on the map yet.
        alDistanceModel(AL_NONE)
        opened = Some(new SoundPlayer(device, context, loadAll(voiceFiles), loadAll(effectFiles)))
        opened
      finally if opened.isEmpty then closeDevice(device, context)
  end open

  /** The sound files of every voice line, by line id, as listed in the index that `tools/voices` writes. */
  private[renderergl] def clipFiles(language: VoiceLanguage): Map[String, Vector[String]] =
    val folder: String = s"/voices/${language.code}"
    val index: String = String(readResource(s"$folder/$IndexFile"), StandardCharsets.UTF_8)
    val names: Vector[String] = index.linesIterator.filter(_.nonEmpty).map(_.takeWhile(_ != ' ')).toVector
    val files: Map[String, Vector[String]] =
      names.groupMap(name => name.take(name.lastIndexOf('_')))(name => s"$folder/$name.ogg")
    val missing: Vector[String] = VoiceLine.All.map(_.id).filterNot(files.contains)
    if missing.nonEmpty then
      throw IllegalStateException(s"No '${language.code}' voice for: ${missing.mkString(", ")}")
    files
  end clipFiles

  private[renderergl] val effectFiles: Map[String, Vector[String]] =
    SoundEffect.values
      .map(effect => effect.id -> Vector.tabulate(effect.variants)(i => s"/sounds/${effect.id}_${i + 1}.ogg"))
      .toMap

  private[renderergl] def readResource(path: String): Array[Byte] =
    val stream: InputStream | Null = getClass.getResourceAsStream(path)
    if stream eq null then throw IllegalStateException(s"Missing sound resource: $path")
    try stream.readAllBytes().nn
    finally stream.close()
  end readResource

  /** Decodes an Ogg Vorbis file and hands the samples to `use` together with the sample rate. */
  private[renderergl] def decode[A](path: String)(use: (ShortBuffer, Int) => A): A =
    val bytes: Array[Byte] = readResource(path)
    val encoded: ByteBuffer = MemoryUtil.memAlloc(bytes.length).nn
    val stack: MemoryStack = MemoryStack.stackPush().nn
    try
      encoded.put(bytes).flip()
      val channels = stack.mallocInt(1)
      val sampleRate = stack.mallocInt(1)
      val samples: ShortBuffer | Null = stb_vorbis_decode_memory(encoded, channels, sampleRate)
      if samples eq null then throw IllegalStateException(s"Not an Ogg Vorbis file: $path")
      try
        if channels.get(0) != 1 then throw IllegalStateException(s"Sounds must be mono: $path")
        use(samples, sampleRate.get(0))
      finally LibCStdlib.free(samples)
    finally
      stack.pop()
      MemoryUtil.memFree(encoded)
  end decode

  private def loadAll(files: Map[String, Vector[String]]): Map[String, Vector[Int]] =
    files.view.mapValues(_.map(load)).toMap
  end loadAll

  private def load(path: String): Int =
    decode(path): (samples, sampleRate) =>
      val buffer: Int = alGenBuffers()
      alBufferData(buffer, AL_FORMAT_MONO16, samples, sampleRate)
      buffer
  end load

  private def closeDevice(device: Long, context: Long): Unit =
    alcMakeContextCurrent(NULL)
    alcDestroyContext(context)
    alcCloseDevice(device)
  end closeDevice

end SoundPlayer

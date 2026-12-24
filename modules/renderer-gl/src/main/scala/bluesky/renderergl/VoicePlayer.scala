package bluesky.renderergl

import bluesky.ui.{ AnnouncerQueue, VoiceGroup, VoiceLanguage, VoiceLine }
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

/** Speaks voice lines through OpenAL: one voice for the announcer, and one for units answering the player.
  *
  * All methods must be called from the thread that opened it.
  */
final class VoicePlayer private (device: Long, context: Long, clips: Map[String, Vector[Int]]):
  import VoicePlayer.*

  private val announcer: Int = alGenSources()
  private val responder: Int = alGenSources()
  private val queue: AnnouncerQueue = new AnnouncerQueue()
  private val random: Random = new Random()
  private val lastVariants = mutable.HashMap.empty[String, Int]

  /** The announcer speaks when it is their turn, a unit at once. */
  def say(line: VoiceLine): Unit =
    if line.group == VoiceGroup.Response then play(responder, line)
    else queue.request(line, System.nanoTime())
  end say

  /** Call it every frame. Muted lines go on silently, so that nothing old is said when the sound comes back. */
  def update(muted: Boolean): Unit =
    alListenerf(AL_GAIN, if muted then 0.0f else 1.0f)
    val isPlaying: Boolean = alGetSourcei(announcer, AL_SOURCE_STATE) == AL_PLAYING
    queue.next(System.nanoTime(), isPlaying).foreach(play(announcer, _))
  end update

  def dispose(): Unit =
    Vector(announcer, responder).foreach: source =>
      alSourceStop(source)
      alDeleteSources(source)
    clips.valuesIterator.flatten.foreach(buffer => alDeleteBuffers(buffer))
    closeDevice(device, context)
  end dispose

  private def play(source: Int, line: VoiceLine): Unit =
    val variants: Vector[Int] = clips(line.id)
    val chosen: Int = nextVariant(line, variants.size)
    lastVariants.update(line.id, chosen)
    alSourceStop(source)
    alSourcei(source, AL_BUFFER, variants(chosen))
    alSourcef(source, AL_GAIN, line.gain)
    alSourcePlay(source)
  end play

  /** Any variant but the last one, or the one after it when the order matters. */
  private def nextVariant(line: VoiceLine, count: Int): Int =
    lastVariants.get(line.id) match
      case None                       => if line.inOrder then 0 else random.nextInt(count)
      case Some(last) if count == 1   => last
      case Some(last) if line.inOrder => (last + 1) % count
      case Some(last)                 => (last + 1 + random.nextInt(count - 1)) % count
  end nextVariant

end VoicePlayer

object VoicePlayer:
  private inline val IndexFile = "index.txt"

  /** Opens the default audio device, or returns `None` with a message when there is none: the game also works without
    * sound. Missing or broken sound files fail at startup, never mid-game.
    */
  def open(language: VoiceLanguage): Option[VoicePlayer] =
    val files: Map[String, Vector[String]] = clipFiles(language)
    val device: Long = alcOpenDevice(null.asInstanceOf[ByteBuffer])
    val context: Long = if device == NULL then NULL else alcCreateContext(device, null.asInstanceOf[Array[Int]])
    if context == NULL then
      if device != NULL then alcCloseDevice(device)
      System.err.println("No audio device found, so there will be no voices")
      None
    else
      var opened: Option[VoicePlayer] = None
      try
        alcMakeContextCurrent(context)
        val capabilities: ALCCapabilities = ALC.createCapabilities(device).nn
        AL.createCapabilities(capabilities)
        // Voices do not come from a place on the map.
        alDistanceModel(AL_NONE)
        opened = Some(new VoicePlayer(device, context, files.view.mapValues(_.map(load)).toMap))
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

  private[renderergl] def readResource(path: String): Array[Byte] =
    val stream: InputStream | Null = getClass.getResourceAsStream(path)
    if stream eq null then throw IllegalStateException(s"Missing voice resource: $path")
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
        if channels.get(0) != 1 then throw IllegalStateException(s"Voices must be mono: $path")
        use(samples, sampleRate.get(0))
      finally LibCStdlib.free(samples)
    finally
      stack.pop()
      MemoryUtil.memFree(encoded)
  end decode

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

end VoicePlayer

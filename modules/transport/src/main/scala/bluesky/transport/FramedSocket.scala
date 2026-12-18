package bluesky.transport

import bluesky.protocol.{ BinaryCodec, ClientMessage, CodecError, ServerMessage }
import cats.Monad
import cats.syntax.flatMap.*
import cats.syntax.functor.*
import fs2.Chunk
import fs2.io.net.Socket
import scala.annotation.switch

/** Length-prefixed binary framing over an `fs2.io.net.Socket[F]`.
  *
  * Delegates all header and payload wire-format encoding/decoding to pure `BinaryCodec`.
  */
object FramedSocket:
  private inline val Zero = 0

  /** Reads one length-prefixed payload frame. Returns `None` on clean EOF before the header. */
  def readFrame[F[_]: { Monad as monad }](socket: Socket[F]): F[Option[Either[CodecError, Array[Byte]]]] =
    readExact(socket, BinaryCodec.FrameHeaderBytes).flatMap: res =>
      (res.tag: @switch) match
        case ReadResult.TagCleanEof =>
          monad.pure(None)
        case ReadResult.TagTruncated =>
          monad.pure(Some(Left(CodecError.UnexpectedEof("frame header"))))
        case ReadResult.TagComplete =>
          val header: Array[Byte] = res.asInstanceOf[ReadResult.Complete].bytes
          BinaryCodec.decodeFrameHeader(header) match
            case Left(err) =>
              monad.pure(Some(Left(err)))
            case Right(validLen) =>
              readExact(socket, validLen).map: payloadRes =>
                if payloadRes.tag == ReadResult.TagComplete then
                  Some(Right(payloadRes.asInstanceOf[ReadResult.Complete].bytes))
                else Some(Left(CodecError.UnexpectedEof("frame payload")))
        case other =>
          throw IllegalStateException(s"Unhandled ReadResult tag: $other")
  end readFrame

  /** Reads and decodes one `ClientMessage` frame. Returns `None` on clean EOF. */
  def readClientMessage[F[_]: { Monad }](socket: Socket[F]): F[Option[Either[CodecError, ClientMessage]]] =
    readFrame(socket).map(_.map(_.flatMap(BinaryCodec.decodeClientPayload)))
  end readClientMessage

  /** Reads and decodes one `ServerMessage` frame. Returns `None` on clean EOF. */
  def readServerMessage[F[_]: { Monad }](socket: Socket[F]): F[Option[Either[CodecError, ServerMessage]]] =
    readFrame(socket).map(_.map(_.flatMap(BinaryCodec.decodeServerPayload)))
  end readServerMessage

  /** Encodes and writes one length-prefixed `ServerMessage` frame. */
  def writeServerMessage[F[_]](socket: Socket[F], message: ServerMessage): F[Unit] =
    socket.write(Chunk.array(BinaryCodec.encodeServerFrame(message)))
  end writeServerMessage

  /** Encodes and writes one length-prefixed `ClientMessage` frame. */
  def writeClientMessage[F[_]](socket: Socket[F], message: ClientMessage): F[Unit] =
    socket.write(Chunk.array(BinaryCodec.encodeClientFrame(message)))
  end writeClientMessage

  private enum ReadResult(val tag: Int):
    case CleanEof extends ReadResult(ReadResult.TagCleanEof)
    case Truncated extends ReadResult(ReadResult.TagTruncated)
    case Complete(bytes: Array[Byte]) extends ReadResult(ReadResult.TagComplete)
  end ReadResult

  private object ReadResult:
    inline val TagCleanEof = 0
    inline val TagTruncated = 1
    inline val TagComplete = 2
  end ReadResult

  private def readExact[F[_]: { Monad as monad }](socket: Socket[F], count: Int): F[ReadResult] =
    val buffer: Array[Byte] = new Array[Byte](count)

    def loop(offset: Int): F[ReadResult] =
      if offset >= count then monad.pure(ReadResult.Complete(buffer))
      else
        socket.read(count - offset).flatMap:
          case None =>
            if offset == Zero then monad.pure(ReadResult.CleanEof)
            else monad.pure(ReadResult.Truncated)
          case Some(chunk) =>
            chunk.copyToArray(buffer, offset)
            loop(offset + chunk.size)
    end loop

    loop(Zero)
  end readExact

end FramedSocket

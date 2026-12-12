package bluesky.engine

import bluesky.protocol.{ BinaryCodec, ClientMessage, CodecError, ServerMessage }
import cats.Monad
import cats.syntax.flatMap.*
import cats.syntax.functor.*
import fs2.Chunk
import fs2.io.net.Socket
import scala.annotation.switch

/** Client-side length-prefixed big-endian framing over `fs2.io.net.Socket[F]`. */
private[engine] object EngineFramedSocket:
  private inline val Zero = 0
  private inline val ByteMask = 0xff
  private inline val Shift24 = 24
  private inline val Shift16 = 16
  private inline val Shift8 = 8
  private inline val Idx0 = 0
  private inline val Idx1 = 1
  private inline val Idx2 = 2
  private inline val Idx3 = 3

  def readServerMessage[F[_]: { Monad as monad }](socket: Socket[F]): F[Option[Either[CodecError, ServerMessage]]] =
    readFrame(socket).map(_.map(_.flatMap(BinaryCodec.decodeServerPayload)))
  end readServerMessage

  def writeClientMessage[F[_]](socket: Socket[F], message: ClientMessage): F[Unit] =
    socket.write(Chunk.array(BinaryCodec.encodeClientFrame(message)))
  end writeClientMessage

  private def readFrame[F[_]: { Monad as monad }](socket: Socket[F]): F[Option[Either[CodecError, Array[Byte]]]] =
    readExact(socket, BinaryCodec.FrameHeaderBytes).flatMap: res =>
      (res.tag: @switch) match
        case ReadResult.TagCleanEof =>
          monad.pure(None)
        case ReadResult.TagTruncated =>
          monad.pure(Some(Left(CodecError.UnexpectedEof("frame header"))))
        case ReadResult.TagComplete =>
          val header: Array[Byte] = res.asInstanceOf[ReadResult.Complete].bytes
          val length: Int =
            ((header(Idx0) & ByteMask) << Shift24) |
              ((header(Idx1) & ByteMask) << Shift16) |
              ((header(Idx2) & ByteMask) << Shift8) |
              (header(Idx3) & ByteMask)
          BinaryCodec.validateFrameLength(length) match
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

end EngineFramedSocket

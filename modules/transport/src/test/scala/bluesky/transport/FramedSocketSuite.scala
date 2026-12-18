package bluesky.transport

import bluesky.core.model.{ PlayerId, Tick }
import bluesky.protocol.*
import cats.effect.{ Deferred, IO }
import cats.syntax.foldable.*
import com.comcast.ip4s.{ host, port }
import fs2.Chunk
import fs2.io.net.{ Network, Socket, SocketOption }
import munit.CatsEffectSuite

final class FramedSocketSuite extends CatsEffectSuite:
  private inline val SampleNonce1 = 101L
  private inline val SampleNonce2 = 202L
  private inline val SampleRulesHash = 0xabcdef0123456789L
  private inline val TruncatedHeaderByteCount = 2
  private inline val TruncatedPayloadKeepBytes = 3
  private val ZeroByte: Byte = 0
  private val OneByte: Byte = 1
  private val OversizedHighByte: Byte = 0x10
  private inline val SingleConnection = 1L

  /** Opens a connected loopback `(serverSide, clientSide)` TCP socket pair for the duration of `use`. */
  private def withSocketPair[A](use: (Socket[IO], Socket[IO]) => IO[A]): IO[A] =
    Network[IO]
      .serverResource(
        address = Some(host"127.0.0.1"),
        port = Some(port"0"),
        options = List(SocketOption.noDelay(true)),
      )
      .use: (addr, incoming) =>
        for
          ready <- Deferred[IO, Socket[IO]]
          done <- Deferred[IO, Unit]
          serverFiber <- incoming
            .take(SingleConnection)
            .evalMap(srv => ready.complete(srv) >> done.get)
            .compile
            .drain
            .start
          result <- Network[IO]
            .client(addr, options = List(SocketOption.noDelay(true)))
            .use(client => ready.get.flatMap(server => use(server, client)))
            .guarantee(done.complete(()).void >> serverFiber.joinWithNever)
        yield result
  end withSocketPair

  test("round-trips ClientMessage and ServerMessage over TCP"):
    val clientMsg: ClientMessage = ClientMessage.Hello(ProtocolVersion.Current, "Alice", SampleRulesHash)
    val serverMsg: ServerMessage = ServerMessage.RoomCreated(RoomCode("ABC123"), PlayerId(1))

    withSocketPair: (server, client) =>
      for
        _ <- FramedSocket.writeClientMessage(client, clientMsg)
        receivedClient <- FramedSocket.readClientMessage(server)
        _ <- FramedSocket.writeServerMessage(server, serverMsg)
        receivedServer <- FramedSocket.readServerMessage(client)
      yield
        assertEquals(receivedClient, Some(Right(clientMsg)))
        assertEquals(receivedServer, Some(Right(serverMsg)))

  test("reassembles fragmented frames sent one byte at a time"):
    val msg: ClientMessage = ClientMessage.SubmitTurn(Tick(7L), Vector.empty, Some(SampleRulesHash))
    val wireBytes: Array[Byte] = BinaryCodec.encodeClientFrame(msg)

    withSocketPair: (server, client) =>
      for
        writer <- wireBytes.toVector.traverse_(b => client.write(Chunk.singleton(b))).start
        received <- FramedSocket.readClientMessage(server)
        _ <- writer.joinWithNever
      yield assertEquals(received, Some(Right(msg)))

  test("separates coalesced frames written in a single chunk"):
    val msg1: ServerMessage = ServerMessage.Pong(SampleNonce1)
    val msg2: ServerMessage = ServerMessage.Pong(SampleNonce2)
    val combined: Array[Byte] = BinaryCodec.encodeServerFrame(msg1) ++ BinaryCodec.encodeServerFrame(msg2)

    withSocketPair: (server, client) =>
      for
        _ <- server.write(Chunk.array(combined))
        first <- FramedSocket.readServerMessage(client)
        second <- FramedSocket.readServerMessage(client)
      yield
        assertEquals(first, Some(Right(msg1)))
        assertEquals(second, Some(Right(msg2)))

  test("returns None on clean EOF before frame header"):
    withSocketPair: (server, client) =>
      for
        _ <- client.endOfOutput
        received <- FramedSocket.readClientMessage(server)
      yield assertEquals(received, None)

  test("reports UnexpectedEof on truncated frame header"):
    withSocketPair: (server, client) =>
      for
        _ <- client.write(Chunk.array(Array.fill(TruncatedHeaderByteCount)(ZeroByte)))
        _ <- client.endOfOutput
        received <- FramedSocket.readClientMessage(server)
      yield assertEquals(received, Some(Left(CodecError.UnexpectedEof("frame header"))))

  test("reports codec error on empty or oversized frame length header without reading payload"):
    val emptyHeader: Array[Byte] = Array(ZeroByte, ZeroByte, ZeroByte, ZeroByte)
    val oversizedHeader: Array[Byte] = Array(ZeroByte, OversizedHighByte, ZeroByte, OneByte)

    withSocketPair: (server, client) =>
      for
        _ <- client.write(Chunk.array(emptyHeader))
        emptyRes <- FramedSocket.readClientMessage(server)
        _ <- client.write(Chunk.array(oversizedHeader))
        oversizedRes <- FramedSocket.readClientMessage(server)
      yield
        assertEquals(emptyRes, Some(Left(CodecError.EmptyFrame)))
        assertEquals(
          oversizedRes,
          Some(Left(CodecError.FrameTooLarge(BinaryCodec.MaxFrameBytes + 1, BinaryCodec.MaxFrameBytes))),
        )

  test("reports UnexpectedEof on truncated frame payload"):
    val fullFrame: Array[Byte] = BinaryCodec.encodeClientFrame(ClientMessage.Ping(SampleNonce1))
    val truncated: Array[Byte] = fullFrame.take(BinaryCodec.FrameHeaderBytes + TruncatedPayloadKeepBytes)

    withSocketPair: (server, client) =>
      for
        _ <- client.write(Chunk.array(truncated))
        _ <- client.endOfOutput
        received <- FramedSocket.readClientMessage(server)
      yield assertEquals(received, Some(Left(CodecError.UnexpectedEof("frame payload"))))

end FramedSocketSuite

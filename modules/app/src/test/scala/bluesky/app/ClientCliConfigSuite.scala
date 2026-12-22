package bluesky.app

import bluesky.protocol.RoomCode
import com.comcast.ip4s.{ SocketAddress, ipv4, port }
import java.nio.file.Path
import munit.FunSuite

final class ClientCliConfigSuite extends FunSuite:

  test("empty args defaults to LocalSkirmish"):
    assertEquals(ClientCliConfig.parse(Nil), Right(LaunchMode.LocalSkirmish()))

  test("parses --scenario for local skirmish and --create"):
    assertEquals(
      ClientCliConfig.parse(List("--scenario", "custom-arena")),
      Right(LaunchMode.LocalSkirmish("custom-arena")),
    )
    assertEquals(
      ClientCliConfig.parse(List("--create", "--name", "Alice", "--scenario", "custom-arena")),
      Right(LaunchMode.HostRoom(ClientCliConfig.DefaultServerAddress, "Alice", "custom-arena")),
    )
    assert(ClientCliConfig.parse(List("--scenario", "   ")).isLeft)

  test("parses --create with custom --server and --name"):
    val args: List[String] = List("--server", "192.168.1.10:8888", "--create", "--name", "Alice")
    assertEquals(
      ClientCliConfig.parse(args),
      Right(LaunchMode.HostRoom(SocketAddress(ipv4"192.168.1.10", port"8888"), "Alice")),
    )

  test("parses --join with default server and uppercases room code"):
    val args: List[String] = List("--join", "ab12cd", "--name", "Bob")
    assertEquals(
      ClientCliConfig.parse(args),
      Right(LaunchMode.JoinRoom(ClientCliConfig.DefaultServerAddress, RoomCode("AB12CD"), "Bob")),
    )

  test("rejects conflicting --create and --join, malformed --server, and --server without mode"):
    assert(ClientCliConfig.parse(List("--create", "--join", "XYZ123")).isLeft)
    assert(ClientCliConfig.parse(List("--server", "not-a-host-port", "--create")).isLeft)
    assert(ClientCliConfig.parse(List("--server", "127.0.0.1:7777")).isLeft)
    assert(ClientCliConfig.parse(List("--unknown")).isLeft)

  test("parses --replay-dir (opt-in) and --verify flags and rejects invalid combinations"):
    assertEquals(LaunchMode.LocalSkirmish().replayDir, None)
    assertEquals(
      ClientCliConfig.parse(List("--replay-dir", "my-replays")),
      Right(LaunchMode.LocalSkirmish(replayDir = Some(Path.of("my-replays").nn))),
    )
    val replayDir: Path = Path.of("replays").nn
    assertEquals(
      ClientCliConfig.parse(List("--replay-dir", "replays", "--create", "--name", "Alice")),
      Right(LaunchMode.HostRoom(ClientCliConfig.DefaultServerAddress, "Alice", replayDir = Some(replayDir))),
    )
    assertEquals(
      ClientCliConfig.parse(List("--verify", "replays/match.bsrep")),
      Right(LaunchMode.VerifyReplay(Path.of("replays/match.bsrep").nn)),
    )
    assertEquals(
      ClientCliConfig.parse(List("--inspect", "replays/match.bsrep")),
      Right(LaunchMode.InspectReplay(Path.of("replays/match.bsrep").nn)),
    )
    assert(ClientCliConfig.parse(List("--replay-dir", "   ")).isLeft)
    assert(ClientCliConfig.parse(List("--verify", "replays/match.bsrep", "--create")).isLeft)
    assert(ClientCliConfig.parse(List("--verify", "replays/match.bsrep", "--replay-dir", "replays")).isLeft)
    assert(ClientCliConfig.parse(List("--verify", "replays/match.bsrep", "--inspect", "replays/match.bsrep")).isLeft)
    assert(ClientCliConfig.parse(List("--inspect", "replays/match.bsrep", "--create")).isLeft)
    assert(ClientCliConfig.parse(List("--inspect", "   ")).isLeft)
    assert(ClientCliConfig.parse(List("--verify", "   ")).isLeft)

  test("parses --renderer fx|gl for local and networked modes and rejects invalid combinations"):
    assertEquals(
      ClientCliConfig.parse(List("--renderer", "gl")),
      Right(LaunchMode.LocalSkirmish(renderer = RendererKind.OpenGl)),
    )
    assertEquals(
      ClientCliConfig.parse(List("--renderer", "OpenGL", "--create", "--name", "Alice")),
      Right(LaunchMode.HostRoom(ClientCliConfig.DefaultServerAddress, "Alice", renderer = RendererKind.OpenGl)),
    )
    assertEquals(
      ClientCliConfig.parse(List("--renderer", "fx")),
      Right(LaunchMode.LocalSkirmish(renderer = RendererKind.JavaFx)),
    )
    assert(ClientCliConfig.parse(List("--renderer", "vulkan")).isLeft)
    assert(ClientCliConfig.parse(List("--verify", "replays/match.bsrep", "--renderer", "gl")).isLeft)

  test("parses --gl-debug only together with --renderer gl"):
    assertEquals(
      ClientCliConfig.parse(List("--renderer", "gl", "--gl-debug")),
      Right(LaunchMode.LocalSkirmish(renderer = RendererKind.OpenGl, glDebug = true)),
    )
    assertEquals(
      ClientCliConfig.parse(List("--gl-debug", "--renderer", "gl", "--join", "ab12cd", "--name", "Bob")),
      Right(
        LaunchMode.JoinRoom(
          ClientCliConfig.DefaultServerAddress,
          RoomCode("AB12CD"),
          "Bob",
          renderer = RendererKind.OpenGl,
          glDebug = true,
        ),
      ),
    )
    assertEquals(LaunchMode.LocalSkirmish().glDebug, false)
    assert(ClientCliConfig.parse(List("--gl-debug")).isLeft)
    assert(ClientCliConfig.parse(List("--gl-debug", "--renderer", "fx")).isLeft)
    assert(ClientCliConfig.parse(List("--verify", "replays/match.bsrep", "--gl-debug")).isLeft)

end ClientCliConfigSuite

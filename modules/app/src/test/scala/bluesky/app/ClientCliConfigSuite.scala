package bluesky.app

import bluesky.protocol.RoomCode
import com.comcast.ip4s.{ SocketAddress, ipv4, port }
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

end ClientCliConfigSuite

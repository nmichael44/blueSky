package bluesky.build

import java.io.{ BufferedReader, File, InputStreamReader }
import java.nio.charset.StandardCharsets
import java.nio.file.Path
import java.util.concurrent.{ CompletableFuture, TimeUnit }
import scala.util.matching.Regex

/** Launches a local Relay Server + two networked clients (Alice & Bob) for one-command `sbt runAll`.
  *
  * Both clients start with `--window`, so that they do not cover each other.
  * Extra `clientArgs` are appended to both clients' command lines, e.g. `sbt "runAll --gl-debug"`.
  */
object RunAllLauncher:
  private inline val StartupTimeoutSeconds = 20L
  private inline val ServerMainClass = "bluesky.server.ServerMain"
  private inline val ClientMainClass = "bluesky.app.Main"
  private inline val LoopbackHost = "127.0.0.1"
  private inline val EphemeralPort = "0"
  private inline val Player1Name = "Alice"
  private inline val Player2Name = "Bob"
  private inline val WindowFlag = "--window"

  private val ListenAddressPattern: Regex = """listening on (\S+)""".r
  private val RoomCodePattern: Regex = """Created room:\s+([A-Z0-9]+)""".r

  def launch(
    serverClasspath: Seq[Path],
    serverJvmOptions: Seq[String],
    appClasspath: Seq[Path],
    appJvmOptions: Seq[String],
    clientArgs: Seq[String],
    log: sbt.util.Logger,
  ): Unit =
    val javaBin: String = resolveJavaExecutable
    val serverCp: String = joinClasspath(serverClasspath)
    val appCp: String = joinClasspath(appClasspath)

    var serverProc: Option[Process] = None
    var p1Proc: Option[Process] = None
    var p2Proc: Option[Process] = None

    try
      val addressFuture: CompletableFuture[String] = CompletableFuture[String]()
      log.info("[runAll] Starting BlueSky Lightweight Relay Server...")
      val srv: Process = startJvm(
        javaBin = javaBin,
        classpath = serverCp,
        jvmOptions = serverJvmOptions,
        mainClass = ServerMainClass,
        args = Seq("--host", LoopbackHost, "--port", EphemeralPort),
      )
      serverProc = Some(srv)
      pipeOutput(srv, "[server]", log): line =>
        ListenAddressPattern.findFirstMatchIn(line).foreach(m => addressFuture.complete(m.group(1)))

      val boundAddress: String = awaitOrFail(addressFuture, srv, "Relay Server startup")
      log.info(s"[runAll] Relay Server ready at $boundAddress. Launching Player 1 ($Player1Name)...")

      val roomCodeFuture: CompletableFuture[String] = CompletableFuture[String]()
      val p1: Process = startJvm(
        javaBin = javaBin,
        classpath = appCp,
        jvmOptions = appJvmOptions,
        mainClass = ClientMainClass,
        args = Seq("--server", boundAddress, "--create", "--name", Player1Name, WindowFlag) ++ clientArgs,
      )
      p1Proc = Some(p1)
      pipeOutput(p1, "[player1]", log): line =>
        RoomCodePattern.findFirstMatchIn(line).foreach(m => roomCodeFuture.complete(m.group(1)))

      val roomCode: String = awaitOrFail(roomCodeFuture, p1, "Player 1 room creation")
      log.info(s"[runAll] Room $roomCode created. Launching Player 2 ($Player2Name)...")

      val p2: Process = startJvm(
        javaBin = javaBin,
        classpath = appCp,
        jvmOptions = appJvmOptions,
        mainClass = ClientMainClass,
        args = Seq("--server", boundAddress, "--join", roomCode, "--name", Player2Name, WindowFlag) ++ clientArgs,
      )
      p2Proc = Some(p2)
      pipeOutput(p2, "[player2]", log)(_ => ())

      log.info(s"[runAll] Match launched in room $roomCode. Close both game windows to stop the server.")
      p1.waitFor()
      p2.waitFor()
      ()
    finally
      log.info("[runAll] Shutting down processes...")
      stopQuietly(p2Proc)
      stopQuietly(p1Proc)
      stopQuietly(serverProc)
  end launch

  private def resolveJavaExecutable: String =
    val javaHome: String = System.getProperty("java.home")
    val isWindows: Boolean = System.getProperty("os.name").toLowerCase.startsWith("windows")
    val exeName: String = if isWindows then "java.exe" else "java"
    Path.of(javaHome, "bin", exeName).toAbsolutePath.toString
  end resolveJavaExecutable

  private def joinClasspath(entries: Seq[Path]): String =
    entries.map(_.toAbsolutePath.toString).mkString(File.pathSeparator)
  end joinClasspath

  private def startJvm(
    javaBin: String,
    classpath: String,
    jvmOptions: Seq[String],
    mainClass: String,
    args: Seq[String],
  ): Process =
    val cmd: java.util.List[String] = new java.util.ArrayList[String]()
    cmd.add(javaBin)
    jvmOptions.foreach(cmd.add)
    cmd.add(mainClass)
    args.foreach(cmd.add)
    val pb: ProcessBuilder = ProcessBuilder(cmd)
    pb.redirectErrorStream(true)
    pb.environment().put("CLASSPATH", classpath)
    pb.start()
  end startJvm

  private def pipeOutput(
    process: Process,
    prefix: String,
    log: sbt.util.Logger,
  )(onLine: String => Unit): Unit =
    val readerThread: Thread = new Thread(
      () =>
        val reader: BufferedReader = BufferedReader(InputStreamReader(process.getInputStream, StandardCharsets.UTF_8))
        var line: String = reader.readLine()
        while line != null do
          log.info(s"$prefix $line")
          onLine(line)
          line =
            reader.readLine()
      ,
      s"runAll-pipe-$prefix",
    )
    readerThread.setDaemon(true)
    readerThread.start()
  end pipeOutput

  private def awaitOrFail(
    future: CompletableFuture[String],
    process: Process,
    stage: String,
  ): String =
    try future.get(StartupTimeoutSeconds, TimeUnit.SECONDS)
    catch
      case ex: Exception =>
        val exitInfo: String =
          if !process.isAlive then s" (process exited with code ${process.exitValue()})"
          else " (timed out)"
        throw RuntimeException(s"[runAll] Failed waiting for $stage$exitInfo", ex)
  end awaitOrFail

  private def stopQuietly(procOpt: Option[Process]): Unit =
    procOpt.foreach: p =>
      if p.isAlive then
        p.destroy()
        if !p.waitFor(2L, TimeUnit.SECONDS) then p.destroyForcibly()
  end stopQuietly

end RunAllLauncher

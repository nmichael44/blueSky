package bluesky.app

import cats.effect.{ IO, IOApp }

object Main extends IOApp.Simple:

  private inline val StartupBanner = "BlueSky RTS Engine initialized."

  val run: IO[Unit] =
    IO.println(StartupBanner)
  end run

end Main

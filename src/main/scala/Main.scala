import Interpreters.{configAlg, ioConsole, libraryAlg}
import LibraryDomain.initialConfig
import Monad.syntax._

object Main extends App {
  private val config = initialConfig

  implicit val ioMonadInstance: Monad[IO] = IO.ioMonad
  implicit val library: Algebras.LibraryAlg[IO] = libraryAlg(config)
  implicit val configInterpreter: Algebras.ConfigAlg[IO] = configAlg(config)

  LibraryApp.run[IO]().unsafeRun()
}

object parseInt {
  def unapply(value: String): Option[Int] =
    value.toIntOption

  def apply(value: String): Option[Int] =
    value.toIntOption
}

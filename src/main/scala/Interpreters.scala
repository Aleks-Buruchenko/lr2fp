import Algebras._
import LibraryDomain._

object Interpreters {
  implicit val ioConsole: ConsoleAlg[IO] = new ConsoleAlg[IO] {
    override def putStr(value: String): IO[Unit] = IO.delay(print(value))
    override def putStrLn(value: String): IO[Unit] = IO.delay(println(value))
    override val readLine: IO[String] = IO.delay(Option(scala.io.StdIn.readLine()).getOrElse(""))
  }

  def libraryAlg[F[_]](config: LibraryConfig)(implicit M: Monad[F]): LibraryAlg[F] =
    new LibraryAlg[F] {
      override def borrowBook(readerName: String, book: String, state: LibraryState): F[Writer[Log, Either[String, Receipt]]] =
        M.pure(LibraryDomain.borrowBook(readerName, book, config).run(state)._2)

      override def returnBook(
          readerName: String,
          book: String,
          extraDays: Int,
          state: LibraryState
      ): F[Writer[Log, Either[String, Receipt]]] =
        M.pure(
          advanceDays(extraDays)
            .flatMap(_ => LibraryDomain.returnBook(readerName, book, config))
            .run(state)
            ._2
        )
    }

  def configAlg[F[_]](config: LibraryConfig)(implicit M: Monad[F]): ConfigAlg[F] =
    new ConfigAlg[F] {
      override def askConfig: F[LibraryConfig] = M.pure(config)
      override def isRestricted(book: String): F[Boolean] = M.pure(config.restrictedBooks.contains(book))
      override def dueDate(today: Int): F[Int] = M.pure(today + config.loanPeriodDays)
      override def fine(daysLate: Int): F[Int] = M.pure(math.max(daysLate, 0) * config.finePerDay)
      override def canBorrow(reader: ReaderProfile, book: String): F[Boolean] =
        M.pure(!config.restrictedBooks.contains(book) && reader.borrowedCount < config.maxBooksPerReader)
    }

  type ConfigReader[A] = Reader[LibraryConfig, A]

  implicit val configAlgReader: ConfigAlg[ConfigReader] = new ConfigAlg[ConfigReader] {
    override def askConfig: ConfigReader[LibraryConfig] = Reader.ask[LibraryConfig]
    override def isRestricted(book: String): ConfigReader[Boolean] = Reader(cfg => cfg.restrictedBooks.contains(book))
    override def dueDate(today: Int): ConfigReader[Int] = Reader(cfg => today + cfg.loanPeriodDays)
    override def fine(daysLate: Int): ConfigReader[Int] = Reader(cfg => math.max(daysLate, 0) * cfg.finePerDay)
    override def canBorrow(reader: ReaderProfile, book: String): ConfigReader[Boolean] =
      for {
        restricted <- isRestricted(book)
        config <- askConfig
      } yield !restricted && reader.borrowedCount < config.maxBooksPerReader
  }
}

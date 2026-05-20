object Algebras {
  trait ConsoleAlg[F[_]] {
    def putStr(value: String): F[Unit]
    def putStrLn(value: String): F[Unit]
    def readLine: F[String]
  }

  object ConsoleAlg {
    def apply[F[_]](implicit instance: ConsoleAlg[F]): ConsoleAlg[F] = instance
  }

  trait ConfigAlg[F[_]] {
    def askConfig: F[LibraryDomain.LibraryConfig]
    def isRestricted(book: String): F[Boolean]
    def dueDate(today: Int): F[Int]
    def fine(daysLate: Int): F[Int]
    def canBorrow(reader: LibraryDomain.ReaderProfile, book: String): F[Boolean]
  }

  object ConfigAlg {
    def apply[F[_]](implicit instance: ConfigAlg[F]): ConfigAlg[F] = instance
  }

  trait LibraryAlg[F[_]] {
    def borrowBook(
        readerName: String,
        book: String,
        state: LibraryDomain.LibraryState
    ): F[Writer[LibraryDomain.Log, Either[String, LibraryDomain.Receipt]]]

    def returnBook(
        readerName: String,
        book: String,
        extraDays: Int,
        state: LibraryDomain.LibraryState
    ): F[Writer[LibraryDomain.Log, Either[String, LibraryDomain.Receipt]]]
  }

  object LibraryAlg {
    def apply[F[_]](implicit instance: LibraryAlg[F]): LibraryAlg[F] = instance
  }
}

import Algebras._
import LibraryDomain._
import Monad.syntax._

object LibraryApp {
  def run[F[_]]()(implicit
      M: Monad[F],
      console: ConsoleAlg[F],
      library: LibraryAlg[F],
      configAlg: ConfigAlg[F]
  ): F[Unit] =
    for {
      _ <- console.putStrLn("Библиотека: команды borrow или return")
      _ <- console.putStrLn("Для возврата в начальном состоянии у читателя уже есть книга 'The Hobbit'.")
      _ <- console.putStr("Имя читателя: ")
      readerName <- console.readLine
      state = initialState(readerName)
      profile = ReaderProfile(readerName, booksBorrowedBy(readerName, state))
      _ <- console.putStr("Команда (borrow/return): ")
      command <- console.readLine.map(_.trim.toLowerCase)
      _ <- console.putStr("Название книги: ")
      book <- console.readLine
      hint <- LibraryTagless.borrowLimitHintF(profile, book)
      _ <- console.putStrLn(hint)
      result <- runCommand(command, readerName, book, state)
      _ <- console.putStrLn("")
      _ <- console.putStrLn("Чек:")
      _ <- result.value match {
        case Left(error) => console.putStrLn(error)
        case Right(receipt) => console.putStrLn(receipt.render)
      }
      _ <- console.putStrLn("")
      _ <- console.putStrLn("Лог:")
      _ <- console.putStrLn(result.log.mkString("\n"))
    } yield ()

  private def runCommand[F[_]](
      command: String,
      readerName: String,
      book: String,
      state: LibraryState
  )(implicit M: Monad[F], console: ConsoleAlg[F], library: LibraryAlg[F]): F[Writer[Log, Either[String, Receipt]]] =
    command match {
      case "borrow" =>
        library.borrowBook(readerName, book, state)

      case "return" =>
        for {
          _ <- console.putStr("Сколько дней прошло с текущего дня перед возвратом? ")
          daysText <- console.readLine
          extraDays = parseInt(daysText).getOrElse(0)
          result <- library.returnBook(readerName, book, extraDays, state)
        } yield result

      case other =>
        val message = s"Неизвестная команда: $other"
        M.pure(Writer(Vector(message), Left(message)))
    }

  private def booksBorrowedBy(readerName: String, state: LibraryState): Int =
    state.borrowed.values.flatten.count(_.reader == readerName)
}

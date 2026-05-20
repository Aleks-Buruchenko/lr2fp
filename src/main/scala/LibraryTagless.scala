import Algebras.ConfigAlg
import LibraryDomain._
import Monad.syntax._

object LibraryTagless {
  def isRestrictedF[F[_]](book: String)(implicit C: ConfigAlg[F], M: Monad[F]): F[Boolean] =
    C.isRestricted(book)

  def dueDateF[F[_]](today: Int)(implicit C: ConfigAlg[F], M: Monad[F]): F[Int] =
    C.dueDate(today)

  def fineF[F[_]](daysLate: Int)(implicit C: ConfigAlg[F], M: Monad[F]): F[Int] =
    C.fine(daysLate)

  def canBorrowF[F[_]](reader: ReaderProfile, book: String)(implicit C: ConfigAlg[F], M: Monad[F]): F[Boolean] =
    C.canBorrow(reader, book)

  def borrowLimitHintF[F[_]](reader: ReaderProfile, book: String)(implicit C: ConfigAlg[F], M: Monad[F]): F[String] =
    for {
      allowed <- canBorrowF(reader, book)
      config <- C.askConfig
    } yield
      if (allowed) s"Лимит: до ${config.maxBooksPerReader} книг, сейчас у читателя ${reader.borrowedCount}."
      else s"Выдача '$book' недоступна (лимит ${config.maxBooksPerReader} или restricted)."
}

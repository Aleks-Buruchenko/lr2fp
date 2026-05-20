import Monoid.vectorStringMonoid

object LibraryDomain {
  type Log = Vector[String]

  final case class ReaderProfile(name: String, borrowedCount: Int)
  final case class BorrowRecord(reader: String, dueDay: Int)
  final case class LibraryConfig(
      maxBooksPerReader: Int,
      loanPeriodDays: Int,
      finePerDay: Int,
      restrictedBooks: Set[String]
  )
  final case class LibraryState(
      catalog: Map[String, Int],
      borrowed: Map[String, List[BorrowRecord]],
      currentDay: Int
  )
  final case class Receipt(lines: Vector[String]) {
    def render: String = lines.mkString("\n")
  }

  def isRestricted(book: String): Reader[LibraryConfig, Boolean] =
    Reader(config => config.restrictedBooks.contains(book))

  def dueDate(today: Int): Reader[LibraryConfig, Int] =
    Reader(config => today + config.loanPeriodDays)

  def fine(daysLate: Int): Reader[LibraryConfig, Int] =
    Reader(config => math.max(daysLate, 0) * config.finePerDay)

  def canBorrow(reader: ReaderProfile, book: String): Reader[LibraryConfig, Boolean] =
    for {
      restricted <- isRestricted(book)
      config <- Reader.ask[LibraryConfig]
    } yield !restricted && reader.borrowedCount < config.maxBooksPerReader

  def nextDay: State[LibraryState, Int] =
    State { state =>
      val next = state.copy(currentDay = state.currentDay + 1)
      (next, next.currentDay)
    }

  def addCopies(book: String, amount: Int): State[LibraryState, Int] =
    State { state =>
      val current = state.catalog.getOrElse(book, 0)
      val updatedCount = current + amount
      val nextState = state.copy(catalog = state.catalog.updated(book, updatedCount))
      (nextState, updatedCount)
    }

  def borrowBook(readerName: String, book: String, config: LibraryConfig): State[LibraryState, Writer[Log, Either[String, Receipt]]] =
    State { state =>
      val borrowedCount = booksBorrowedBy(readerName, state)
      val profile = ReaderProfile(readerName, borrowedCount)
      val available = state.catalog.getOrElse(book, 0)
      val allowed = canBorrow(profile, book).run(config)

      if (available <= 0) {
        val log = Vector(s"Выдача отклонена: книги '$book' нет в наличии.")
        val receipt = Receipt(Vector(s"Читатель: $readerName", s"Операция: borrow", "Результат: отказ", s"Причина: '$book' нет в наличии"))
        (state, Writer(log, Left(receipt.render)))
      } else if (!allowed) {
        val restricted = isRestricted(book).run(config)
        val reason =
          if (restricted) s"книга '$book' запрещена к выдаче"
          else s"достигнут лимит книг: ${config.maxBooksPerReader}"
        val log = Vector(s"Выдача отклонена: $reason.")
        val receipt = Receipt(Vector(s"Читатель: $readerName", s"Операция: borrow", "Результат: отказ", s"Причина: $reason"))
        (state, Writer(log, Left(receipt.render)))
      } else {
        val returnDay = dueDate(state.currentDay).run(config)
        val record = BorrowRecord(readerName, returnDay)
        val nextCatalog = state.catalog.updated(book, available - 1)
        val nextBorrowed = state.borrowed.updated(book, record :: state.borrowed.getOrElse(book, Nil))
        val nextState = state.copy(catalog = nextCatalog, borrowed = nextBorrowed)
        val log = Vector(
          s"Выдача одобрена: '$book' для читателя $readerName.",
          s"Дата возврата: день $returnDay."
        )
        val receipt = Receipt(
          Vector(
            s"Читатель: $readerName",
            s"Операция: borrow",
            "Результат: успешно",
            s"Книга: $book",
            s"Вернуть до дня: $returnDay"
          )
        )
        (nextState, Writer(log, Right(receipt)))
      }
    }

  def returnBook(readerName: String, book: String, config: LibraryConfig): State[LibraryState, Writer[Log, Either[String, Receipt]]] =
    State { state =>
      val records = state.borrowed.getOrElse(book, Nil)
      val (matching, remaining) = extractReaderRecord(readerName, records)

      matching match {
        case None =>
          val log = Vector(s"Возврат отклонен: у читателя $readerName нет книги '$book'.")
          val receipt = Receipt(Vector(s"Читатель: $readerName", s"Операция: return", "Результат: отказ", s"Причина: '$book' не числится за читателем"))
          (state, Writer(log, Left(receipt.render)))

        case Some(record) =>
          val daysLate = state.currentDay - record.dueDay
          val fineAmount = fine(daysLate).run(config)
          val overdueLine =
            if (daysLate > 0) s"Просрочка: $daysLate дн."
            else "Просрочка: нет"
          val log = Vector(
            s"Книга '$book' возвращена читателем $readerName в день ${state.currentDay}.",
            overdueLine,
            s"Штраф: $fineAmount."
          )
          val nextCatalog = state.catalog.updated(book, state.catalog.getOrElse(book, 0) + 1)
          val nextBorrowed =
            if (remaining.isEmpty) state.borrowed - book
            else state.borrowed.updated(book, remaining)
          val nextState = state.copy(catalog = nextCatalog, borrowed = nextBorrowed)
          val receipt = Receipt(
            Vector(
              s"Читатель: $readerName",
              "Операция: return",
              "Результат: успешно",
              s"Книга: $book",
              s"День возврата: ${state.currentDay}",
              overdueLine,
              s"Штраф: $fineAmount"
            )
          )
          (nextState, Writer(log, Right(receipt)))
      }
    }

  def advanceDays(days: Int): State[LibraryState, Int] =
    if (days <= 0) State.get[LibraryState].map(_.currentDay)
    else nextDay.flatMap(_ => advanceDays(days - 1))

  def initialConfig: LibraryConfig =
    LibraryConfig(
      maxBooksPerReader = 3,
      loanPeriodDays = 14,
      finePerDay = 5,
      restrictedBooks = Set("Rare Manuscript", "First Folio")
    )

  def initialState(readerName: String): LibraryState =
    LibraryState(
      catalog = Map(
        "The Hobbit" -> 0,
        "Dune" -> 3,
        "War and Peace" -> 1,
        "Rare Manuscript" -> 1
      ),
      borrowed = Map(
        "The Hobbit" -> List(BorrowRecord(readerName, dueDay = 14))
      ),
      currentDay = 14
    )

  private def booksBorrowedBy(readerName: String, state: LibraryState): Int =
    state.borrowed.values.flatten.count(_.reader == readerName)

  private def extractReaderRecord(readerName: String, records: List[BorrowRecord]): (Option[BorrowRecord], List[BorrowRecord]) =
    records match {
      case Nil => (None, Nil)
      case head :: tail if head.reader == readerName => (Some(head), tail)
      case head :: tail =>
        val (found, rest) = extractReaderRecord(readerName, tail)
        (found, head :: rest)
    }
}

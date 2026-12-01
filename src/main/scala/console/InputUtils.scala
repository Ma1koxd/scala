package console

import console.InputErrorPrinter.printInputErrorIO
import model.{InputError, Priority}
import io_monade.IO

import java.time.{LocalDate, LocalTime}
import scala.io.StdIn.readLine

object InputUtils {
  // при запуске читаем одну строку
  // пустая строка даёт Some(""), а конец ввода -> None
  def readLineIO(): IO[Option[String]] = IO.delay {
    Option(readLine())
  }

  // при запуске читаем строку и разбираем её переданным парсером
  // если ввод закончился, возвращаем Right(None)
  // первый map задаёт, как обработать результат чтения при запуске IO
  // Поэтому внутри метода нам не приходится вызывать run().
  // парсер возвращает результат в Right или ошибку в Left
  // второй map оборачивает значение из Right в Some, а ошибку передаёт дальше
  def readParsedResultIO[A](parse: String => Either[InputError, A]): IO[Either[InputError, Option[A]]] = {
    readLineIO().map {
      case Some(input) =>
        parse(input).map(value => Some(value))
      case None =>
        Right(None)
    }
  }

  // читаем одну строку для выбора пункта меню
  def readIntResultIO(): IO[Either[InputError, Option[Int]]] = {
    readParsedResultIO(InputParser.parseInt)
  }

  // при ошибке выводим сообщение и читаем следующую строку
  // заканчиваем чтение, когда получили значение или ввод завершился
  def readParsedOptionIO[A](parse: String => Either[InputError, A]): IO[Option[A]] = {
    IO.delay {
      val readValue = readParsedResultIO(parse)
      var result = Option.empty[A]
      var reading = true

      while (reading) {
        readValue.run() match {
          case Right(value) =>
            result = value
            reading = false
          case Left(error) =>
            printInputErrorIO(error).run()
        }
      }

      result
    }
  }

  def readIntOption(): IO[Option[Int]] = {
    readParsedOptionIO(InputParser.parseInt)
  }

  def readDoubleOption(): IO[Option[Double]] = {
    readParsedOptionIO(InputParser.parseDouble)
  }

  def readDateOption(): IO[Option[LocalDate]] = {
    readParsedOptionIO(InputParser.parseDate)
  }

  def readTimeOption(): IO[Option[LocalTime]] = {
    readParsedOptionIO(InputParser.parseTime)
  }

  def readPriorityOption(): IO[Option[Priority]] = {
    readParsedOptionIO(InputParser.parsePriority)
  }

  def readBooleanOption(): IO[Option[Boolean]] = {
    readParsedOptionIO(InputParser.parseBoolean)
  }
}

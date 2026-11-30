package console

import console.InputErrorPrinter.{printInputError, printInputErrorIO}
import model.{InputError, Priority}
import io_monade.IO

import java.time.{LocalDate, LocalTime}
import scala.io.StdIn.readLine

object InputUtils {
  // читаем строку, при завершении ввода возвращаем None
  def readLineOption(): Option[String] = {
    Option(readLine())
  }

  // откладываем чтение строки до вызова run()
  def readLineIO(): IO[Option[String]] = {
    IO.delay(readLineOption())
  }

  // при запуске читаем строку и разбираем её переданным парсером
  // если ввод закончился, возвращаем Right(None)
  // первый map нужен чтобы что сделать со строкой, когда чтение выполнится.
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

  // читаем одну строку и разбираем её переданным парсером
  def readParsedResult[A](parse: String => Either[InputError, A]): Either[InputError, Option[A]] = {
    readLineOption()
      .map(input => parse(input).map(value => Some(value)))
      .getOrElse(Right(None))
  }

  def readIntResult(): Either[InputError, Option[Int]] = {
    readParsedResult(InputParser.parseInt)
  }

  // повторяем ввод при ошибке разбора
  // возвращаем Some(value), когда значение получено, или None, если ввод завершён
  def readParsedOption[A](parse: String => Either[InputError, A]): Option[A] = {
    var result = Option.empty[A]
    var reading = true

    while (reading) {
      readParsedResult(parse) match {
        case Right(value) =>
          result = value
          reading = false
        case Left(error) =>
          printInputError(error)
      }
    }

    result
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

  def readIntOption(): Option[Int] = {
    readParsedOption(InputParser.parseInt)
  }

  def readDoubleOption(): Option[Double] = {
    readParsedOption(InputParser.parseDouble)
  }

  def readDateOption(): Option[LocalDate] = {
    readParsedOption(InputParser.parseDate)
  }

  def readTimeOption(): Option[LocalTime] = {
    readParsedOption(InputParser.parseTime)
  }

  def readPriorityOption(): Option[Priority] = {
    readParsedOption(InputParser.parsePriority)
  }

  def readBooleanOption(): Option[Boolean] = {
    readParsedOption(InputParser.parseBoolean)
  }
}

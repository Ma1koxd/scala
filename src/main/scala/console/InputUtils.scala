package console

import console.InputErrorPrinter.printInputErrorIO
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

  // запускаем одну попытку чтения и возвращаем результат разбора
  def readParsedResult[A](parse: String => Either[InputError, A]): Either[InputError, Option[A]] = {
    readParsedResultIO(parse).run()
  }

  def readIntResult(): Either[InputError, Option[Int]] = {
    readParsedResult(InputParser.parseInt)
  }

  // запускаем чтение для методов, которые пока возвращают Option
  def readParsedOption[A](parse: String => Either[InputError, A]): Option[A] = {
    readParsedOptionIO(parse).run()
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

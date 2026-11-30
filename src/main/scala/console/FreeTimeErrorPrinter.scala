package console

import model.FreeTimeError
import io_monade.IO

object FreeTimeErrorPrinter {
  def printFreeTimeError(error: FreeTimeError): IO[Unit] = IO.delay {
    error match {
      case FreeTimeError.INVALID_TIME_RANGE =>
        println("Ошибка: время окончания должно быть позже времени начала.")
      case FreeTimeError.OVERLAPPING_SLOT =>
        println("Ошибка: свободное время пересекается с уже существующим промежутком.")
      case FreeTimeError.SLOT_NOT_FOUND(_, _) =>
        println("Такой промежуток свободного времени не найден.")
    }
  }
}
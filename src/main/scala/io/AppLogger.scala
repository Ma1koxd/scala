package io

import model.StorageError

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, StandardOpenOption}
import java.time.LocalDateTime
import scala.util.control.NonFatal
import io_monade.IO

object AppLogger {
  // при запуске получаем текущее время и дописываем сообщение в лог
  // после записи и закрытия файла возвращаем Right(()), при ошибке -> Left
  def logResult(fileName: String, message: String): IO[Either[StorageError, Unit]] = IO.delay {
    try {
      val writer = Files.newBufferedWriter(
        Path.of(fileName),
        StandardCharsets.UTF_8,
        StandardOpenOption.CREATE,
        StandardOpenOption.APPEND
      )

      try {
        writer.write("[" + LocalDateTime.now() + "] " + message)
        writer.newLine()
      } finally {
        writer.close()
      }

      Right(())
    } catch {
      case NonFatal(exception) =>
        Left(StorageError.FILE_WRITE_FAILED(fileName, exception.toString))
    }
  }
}
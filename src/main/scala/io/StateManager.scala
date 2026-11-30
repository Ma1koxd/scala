package io

import model.{AppState, StorageError}
import io_monade.IO
import upickle.default.{read, writeTo}

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, NoSuchFileException, Path}
import scala.util.control.NonFatal // нужна, чтобы пропускать критические сбои

object StateManager {
  def parseStateResult(text: String, fileName: String): Either[StorageError, AppState] = {
    try {
      // Option превращает null от библиотеки uPickle в None
      // toRight возвращает полученное состояние или ошибку формата для None
      Option(read[AppState](text))
        .toRight(StorageError.INVALID_STATE_FORMAT(
          fileName,
          "Ожидался объект состояния, получено null"
        ))
    } catch {
      case NonFatal(exception) =>
        Left(StorageError.INVALID_STATE_FORMAT(fileName, exception.toString))
    }
  }

  // при вызове run() записываем состояние в файл
  // после записи и закрытия файла получаем Right(()), при ошибке -> Left(FILE_WRITE_FAILED)
  def saveStateResult(state: AppState, fileName: String): IO[Either[StorageError, Unit]] = IO.delay {
    try {
      val writer = Files.newBufferedWriter(Path.of(fileName), StandardCharsets.UTF_8)

      try {
        writeTo(state, writer, indent = 2)
      } finally {
        writer.close()
      }

      Right(())
    } catch {
      case NonFatal(exception) =>
        Left(StorageError.FILE_WRITE_FAILED(fileName, exception.toString))
    }
  }

  // при вызове run() читаем сохранённое состояние
  // если файла нет, получаем Right(None), если загрузился -> Right(Some(state))
  // при ошибке чтения или формата получаем Left с причиной
  def loadStateResult(fileName: String): IO[Either[StorageError, Option[AppState]]] = IO.delay {
    try {
      val text = Files.readString(Path.of(fileName), StandardCharsets.UTF_8)

      parseStateResult(text, fileName).map(state => Some(state))
    } catch {
      // у нас в программе при первом запуске нету еще файла сохранения
      // поэтому мы исключаем этот вариант событий как ошибку
      case _: NoSuchFileException =>
        Right(None)
      // сюда попадают почти все ошибки, кроме фатальных (например, нехватка памяти там)
      case NonFatal(exception) =>
        Left(StorageError.FILE_READ_FAILED(fileName, exception.toString))
    }
  }
}

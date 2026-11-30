package console

import model.StorageError
import io_monade.IO

object StorageErrorPrinter {
  def printStorageError(error: StorageError): IO[Unit] = IO.delay {
    error match {
      case StorageError.FILE_READ_FAILED(fileName, details) =>
        println("Ошибка чтения файла " + fileName + ": " + details)
      case StorageError.INVALID_STATE_FORMAT(fileName, details) =>
        println("Некорректный формат файла состояния " + fileName + ": " + details)
      case StorageError.INVALID_CONFIG_FORMAT(fileName, details) =>
        println("Некорректный формат файла конфигурации " + fileName + ": " + details)
      case StorageError.FILE_WRITE_FAILED(fileName, details) =>
        println("Ошибка записи файла " + fileName + ": " + details)
      case StorageError.DIRECTORY_CREATION_FAILED(directoryName, details) =>
        println("Ошибка создания папки " + directoryName + ": " + details)
    }
  }
}
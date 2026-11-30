package menu

import model.InputError
import io_monade.IO

trait MenuView {
  // IO[Either[InputError, Option[Int]]] = читаем одну строку и пытаемся получить номер пункта,
  // Right(Some()) -> получили число, Right(None) -> ввод закончился,
  // Left() -> строку не удалось разобрать как целое число
  // IO[Unit] в меню = действие при запуске что-то напечатает и завершится со значением ()
  def showMenu(menu: MenuContainer, canGoBack: Boolean): IO[Unit]
  def readChoice(): IO[Either[InputError, Option[Int]]]
  def showInvalidChoice(): IO[Unit]
  def showInvalidInput(): IO[Unit]
}
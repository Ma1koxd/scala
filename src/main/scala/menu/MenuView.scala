package menu

import model.InputError
import io_monade.IO

trait MenuView {
  def showMenu(menu: MenuContainer, canGoBack: Boolean): Unit
  def readChoice(): IO[Either[InputError, Option[Int]]]
  def showInvalidChoice(): Unit
  def showInvalidInput(): Unit
}
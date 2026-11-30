package menu

import console.InputUtils.readIntResultIO
import model.InputError
import io_monade.IO

class ConsoleMenuView extends MenuView {
  override def showMenu(menu: MenuContainer, canGoBack: Boolean): IO[Unit] = {
    IO.delay {
      println("\n" + menu.name)

      for ((item, index) <- menu.items.zipWithIndex) {
        println((index + 1).toString + ". " + item.name)
      }

      if (canGoBack) {
        println("0. Назад")
      } else {
        println("0. Выход")
      }
    }
  }

  override def readChoice(): IO[Either[InputError, Option[Int]]] = {
    readIntResultIO()
  }

  override def showInvalidChoice(): IO[Unit] = {
    IO.delay(println("Ошибка: такого пункта меню нет."))
  }

  override def showInvalidInput(): IO[Unit] = {
    IO.delay(println("Ошибка: введите число."))
  }
}
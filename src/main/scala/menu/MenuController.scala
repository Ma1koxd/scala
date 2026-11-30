package menu

import io_monade.IO

class MenuController(view: MenuView) {
  private var running = false

  def stop(): Unit = {
    running = false
  }

  def getSelectedItem(menu: MenuContainer, choice: Int): Option[MenuNode] = {
    if (choice >= 1 && choice <= menu.items.length) {
      Some(menu.items(choice - 1))
    } else {
      None
    }
  }

  def handleNode(node: MenuNode): MenuResult = {
    node match {
      case item: MenuItem =>
        item.action()
        MenuResult.Stay
      case container: MenuContainer =>
        MenuResult.Open(container)
    }
  }

  def processChoice(menu: MenuContainer, choice: Int): MenuResult = {
    getSelectedItem(menu, choice) match {
      case Some(node) =>
        handleNode(node)
      case None =>
        MenuResult.Invalid
    }
  }

  // при запуске действия открываем начальное меню и начинаем читать выбор пользователя
  def run(startMenu: MenuContainer): IO[Unit] = IO.delay {
    var currentMenu = startMenu
    var previousMenus = List.empty[MenuContainer]
    running = true

    while (running) {
      // соединяем показ меню и чтение выбора в одно действие
      // при вызове run() сначала выводится меню, затем читается ответ
      val showAndRead = view.showMenu(currentMenu, previousMenus.nonEmpty)
        .flatMap(_ => view.readChoice())

      showAndRead.run() match {
        case Right(Some(0)) =>
          previousMenus match {
            case previousMenu :: remainingMenus =>
              currentMenu = previousMenu
              previousMenus = remainingMenus

            case Nil =>
              running = false
          }
        case Right(Some(choice)) =>
          processChoice(currentMenu, choice) match {
            case MenuResult.Stay =>
            case MenuResult.Open(menu) =>
              previousMenus = currentMenu :: previousMenus
              currentMenu = menu
            case MenuResult.Invalid =>
              view.showInvalidChoice().run()
          }
        case Left(_) =>
          view.showInvalidInput().run()
        case Right(None) =>
          running = false
      }
    }
  }
}
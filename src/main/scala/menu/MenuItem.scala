package menu

import io_monade.IO

case class MenuItem(
                     name: String,
                     action: IO[Unit]
                   ) extends MenuNode
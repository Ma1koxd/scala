package console

import console.InputUtils.{readDateOption, readTimeOption}
import model.FreeTimeSlot
import io_monade.IO

object FreeTimeInput {
  // В for по очереди читаем дату, время начала и время окончания.
  // Если на каком-то шаге ввод закончился, получаем None и пропускаем остальное.
  // Когда все три значения получены, yield создаёт интервал, и метод возвращает Some(интервал).
  // при вызове run() начинаем спрашивать дату и время интервала
  def readFreeTimeSlot(): IO[Option[FreeTimeSlot]] = IO.delay {
    println("Введите дату свободного времени (ГГГГ-ММ-ДД):")

    for {
      date <- readDateOption().run()
      startTime <- {
        println("Введите время начала (ЧЧ:ММ):")
        readTimeOption().run()
      }
      endTime <- {
        println("Введите время окончания (ЧЧ:ММ):")
        readTimeOption().run()
      }
    } yield FreeTimeSlot(date, startTime, endTime)
  }
}
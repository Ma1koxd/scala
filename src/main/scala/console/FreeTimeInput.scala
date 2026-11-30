package console

import console.InputUtils.{readDateOption, readTimeOption}
import model.FreeTimeSlot

object FreeTimeInput {
  // В for по очереди читаем дату, время начала и время окончания.
  // Если на каком-то шаге ввод закончился, получаем None и пропускаем остальное.
  // Когда все три значения получены, yield создаёт интервал, и метод возвращает Some(интервал).
  def readFreeTimeSlot(): Option[FreeTimeSlot] = {
    println("Введите дату свободного времени (ГГГГ-ММ-ДД):")

    for {
      date <- readDateOption()
      startTime <- {
        println("Введите время начала (ЧЧ:ММ):")
        readTimeOption()
      }
      endTime <- {
        println("Введите время окончания (ЧЧ:ММ):")
        readTimeOption()
      }
    } yield FreeTimeSlot(date, startTime, endTime)
  }
}
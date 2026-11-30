package console

import model.FreeTimeSlot
import io_monade.IO

object FreeTimePrinter {

  def printFreeTimeSlot(slot: FreeTimeSlot): IO[Unit] = IO.delay {
    println("Дата: " + slot.date)
    println("Начало: " + slot.startTime)
    println("Окончание: " + slot.endTime)
    println("Продолжительность: " + slot.durationMinutes + " минут\n")
  }

  def printFreeTimeSlots(freeTimeSlots: List[FreeTimeSlot]): IO[Unit] = IO.delay {
    if (freeTimeSlots.isEmpty) {
      println("Свободное время не задано.\n")
    } else {
      println("\nСвободное время:\n")

      for (slot <- freeTimeSlots) {
        printFreeTimeSlot(slot).run()
      }

      printTotalFreeTime(freeTimeSlots).run()
    }
  }

  def printTotalFreeTime(freeTimeSlots: List[FreeTimeSlot]): IO[Unit] = IO.delay {
    // map создаёт список продолжительностей интервалов в минутах
    // sum складывает эти значения; для пустого списка результат - 0L
    val totalMinutes = freeTimeSlots.map(slot => slot.durationMinutes).sum

    println("Общее свободное время: " + totalMinutes + " минут")
  }
}
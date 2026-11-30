package console

import model.ScheduledBlock
import io_monade.IO

object ScheduledBlockPrinter {
  def printScheduledBlock(block: ScheduledBlock): IO[Unit] = IO.delay {
    println("ID задачи: " + block.taskId)
    println("Дата: " + block.date)
    println("Начало: " + block.startTime)
    println("Окончание: " + block.endTime)
    println("Продолжительность: " + block.durationMinutes + " минут\n")
  }

  def printSchedule(blocks: List[ScheduledBlock]): IO[Unit] = IO.delay {
    if (blocks.isEmpty) {
      println("Расписание пусто.\n")
    } else {
      println("\nРасписание: \n")
      for (block <- blocks) {
        printScheduledBlock(block).run()
      }
    }
  }
}

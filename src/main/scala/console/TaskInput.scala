package console

import console.InputUtils.{readBooleanOption, readDateOption, readDoubleOption, readIntOption, readLineIO, readPriorityOption}
import console.TaskErrorPrinter.printTaskError
import model.{Task, TaskError}
import io_monade.IO

import java.time.LocalDate

object TaskInput {
  def readTotalHoursOption(): IO[Option[Double]] = IO.delay {
    println("Введите трудоёмкость в часах:")
    var totalHours = readDoubleOption().run()

    while (totalHours.exists(hours => hours <= 0)) {
      printTaskError(TaskError.INVALID_TOTAL_HOURS).run()
      println("Введите трудоёмкость в часах:")
      totalHours = readDoubleOption().run()
    }

    totalHours
  }

  def readCompletedHoursOption(totalHours: Double): IO[Option[Double]] = IO.delay {
    println("Сколько часов уже выполнено:")
    var completedHours = readDoubleOption().run()

    while (completedHours.exists(hours => hours < 0 || hours > totalHours)) {
      if (completedHours.exists(hours => hours < 0)) {
        printTaskError(TaskError.NEGATIVE_COMPLETED_HOURS).run()
      } else {
        printTaskError(TaskError.COMPLETED_HOURS_EXCEED_TOTAL).run()
      }

      println("Сколько часов уже выполнено:")
      completedHours = readDoubleOption().run()
    }

    completedHours
  }

  def readDeadlineOption(startDate: LocalDate): IO[Option[LocalDate]] = IO.delay {
    println("Введите дату срока (ГГГГ-ММ-ДД): ")
    var deadline = readDateOption().run()

    while (deadline.exists(date => date.isBefore(startDate))) {
      printTaskError(TaskError.DEADLINE_BEFORE_START).run()
      println("Введите дату срока (ГГГГ-ММ-ДД): ")
      deadline = readDateOption().run()
    }

    deadline
  }

  def readMinBlockMinutesOption(): IO[Option[Int]] = IO.delay {
    println("Введите минимальную продолжительность блока в минутах: ")
    var minutes = readIntOption().run()

    while (minutes.exists(value => value <= 0)) {
      printTaskError(TaskError.INVALID_MIN_BLOCK_MINUTES).run()
      println("Введите минимальную продолжительность блока в минутах: ")
      minutes = readIntOption().run()
    }

    minutes
  }

  // собираем задачу, последовательно читая её поля через Option
  // внутри for каждый шаг даёт Some(значение) или None, если ввод закончился
  // запись name <- readLineIO().run() означает, что если мы получили Some("Учёба"),
  // переменная name содержит строку "Учёба", затем считывается трудоёмкость и т.д.
  // если любой шаг вернул None, остальные шаги for и блок yield пропускаются
  // например, если трудоёмкость не получена, часы выполнения и даты уже не спрашиваем
  // readTaskOption(id) готовит диалог, а run() начинает чтение полей
  // если ввод закончился раньше, run() возвращает None и остальные вопросы пропускаются
  // когда все значения получены, выполняется yield, т.е. вычисляем статус и создаём Task
  // результат всей цепочки при этом - Some(созданная задача)
  // Some(false) тоже содержит полученный ответ - «нет», поэтому цепочка продолжается
  // для неделимого дела блок вычисляется; Some(...) передаёт это число в цепочку Option
  // for/yield - это буквально запись той же последовательности flatMap и map, но удобнее
  def readTaskOption(id: Int): IO[Option[Task]] = IO.delay {
    println("Введите название дела:")

    for {
      name <- readLineIO().run()
      totalHours <- readTotalHoursOption().run()
      completedHours <- readCompletedHoursOption(totalHours).run()
      startDate <- {
        println("Введите дату начала (ГГГГ-ММ-ДД): ")
        readDateOption().run()
      }
      deadline <- readDeadlineOption(startDate).run()
      priority <- {
        println("Выберите приоритет выполнения:\n1)Низкий\n2)Средний\n3)Высокий\n4)Наивысший")
        readPriorityOption().run()
      }
      canSplit <- {
        println("Можно ли разделять дело на блоки?\n1)Да\n2)Нет")
        readBooleanOption().run()
      }
      minBlockMinutes <- if (canSplit) {
        readMinBlockMinutesOption().run()
      } else {
        Some(((totalHours - completedHours) * 60).toInt)
      }
    } yield {
      val status = Task.getInitialStatus(totalHours, completedHours)

      Task(
        id,
        name,
        totalHours,
        completedHours,
        startDate,
        deadline,
        priority,
        canSplit,
        minBlockMinutes,
        status
      )
    }
  }
}
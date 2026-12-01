package console

import console.InputErrorPrinter.printInputErrorIO
import console.InputUtils.{readBooleanOption, readDateOption, readDoubleOption, readIntOption, readLineIO, readPriorityOption}
import console.TaskErrorPrinter.printTaskError
import console.TaskPrinter.printTask
import model.{Task, TaskEditAction, TaskError}
import service.TaskManager.{changeCompletedHoursResult, changeDeadlineResult, changeMinBlockMinutesResult, changeName, changePriority, changeStartDateResult, changeTotalHoursResult, disableSplittingResult, enableSplittingResult, replaceTask}
import io_monade.IO

object TaskEditor {
  // готовим действие, которое при запуске откроет редактор и вернёт обновлённый список
  def editTask(tasks: List[Task], onEndOfInput: () => Unit): IO[List[Task]] = {
    IO.delay(runEditor(tasks, onEndOfInput))
  }

  // editTask откладывает запуск диалога через IO.delay, а сам диалог выполняется в runEditor
  // если ввод закончился посередине выполнения, return updatedTasks сразу выходит из runEditor
  // и возвращает список со всеми изменениями, которые пользователь уже успел внести
  def runEditor(tasks: List[Task], onEndOfInput: () => Unit): List[Task] = {
    var updatedTasks = tasks

    if (updatedTasks.isEmpty) {
      println("Список дел пуст.\n")
    } else {
      println("Введите ID дела для изменения: ")
      val id = readIntOption().run() match {
        case Some(value) =>
          value
        case None =>
          onEndOfInput()
          return updatedTasks
      }

      val foundTask = updatedTasks.find(task => task.id == id)
      foundTask match {
        case Some(task) =>
          println("Найдено дело: ")
          printTask(task).run()

          var currentTask = task
          var editing = true
          while (editing) {
            println("Что изменить?\n" +
              "\t1) Название\n" +
              "\t2) Трудоёмкость\n" +
              "\t3) Выполненные часы\n" +
              "\t4) Дата начала\n" +
              "\t5) Дедлайн\n" +
              "\t6) Приоритет\n" +
              "\t7) Возможность разделения на блоки\n" +
              "\t8) Минимальная продолжительность блока\n" +
              "\t0) Завершить изменение")
            val editActionResult = readIntOption().run() match {
              case Some(choice) =>
                TaskEditActionParser.parse(choice)
              case None =>
                onEndOfInput()
                return updatedTasks
            }
            editActionResult match {
              case Right(TaskEditAction.CHANGE_NAME) =>
                println("Введите новое название: ")
                val newName = readLineIO().run() match {
                  case Some(value) =>
                    value
                  case None =>
                    onEndOfInput()
                    return updatedTasks
                }
                val updatedTask = changeName(currentTask, newName)

                updatedTasks = replaceTask(updatedTasks, updatedTask)
                currentTask = updatedTask

                println("Название изменено успешно.")
                println("Измененное дело: ")
                printTask(updatedTask).run()
              case Right(TaskEditAction.CHANGE_TOTAL_HOURS) =>
                println("Введите новую трудоёмкость в часах: ")
                var totalHoursOption = readDoubleOption().run()

                while (totalHoursOption.exists(hours =>
                  hours <= 0 || hours < currentTask.completedHours
                )) {
                  if (totalHoursOption.exists(hours => hours <= 0)) {
                    println("Ошибка: трудоёмкость должна быть больше нуля.")
                  } else {
                    println("Ошибка: трудоёмкость не может быть меньше уже выполненного количества часов.")
                  }

                  println("Введите новую трудоёмкость в часах: ")
                  totalHoursOption = readDoubleOption().run()
                }

                val newTotalHours = totalHoursOption match {
                  case Some(value) =>
                    value
                  case None =>
                    onEndOfInput()
                    return updatedTasks
                }

                changeTotalHoursResult(currentTask, newTotalHours) match {
                  // опять же проверка на валидность, если все круто, все происходит как было
                  // изначально в лр0, далее заменим все исходные однотипные проверки на это
                  case Right(validTask) =>
                    updatedTasks = replaceTask(updatedTasks, validTask)
                    currentTask = validTask

                    println("Трудоёмкость изменена успешно.")
                    println("Измененное дело: ")
                    printTask(validTask).run()
                  // если проверка провалилась, то пользователю выводится причина ошибки
                  case Left(error) =>
                    printTaskError(error).run()
                }
              case Right(TaskEditAction.CHANGE_COMPLETED_HOURS) =>
                println("Введите количество выполненных часов: ")
                var completedHoursOption = readDoubleOption().run()

                while (completedHoursOption.exists(hours =>
                  hours < 0 || hours > currentTask.totalHours
                )) {
                  if (completedHoursOption.exists(hours => hours < 0)) {
                    println("Ошибка: количество выполненных часов не может быть отрицательным.")
                  } else {
                    println("Ошибка: количество выполненных часов не может превышать общую трудоёмкость.")
                  }

                  println("Введите количество выполненных часов: ")
                  completedHoursOption = readDoubleOption().run()
                }

                val newCompletedHours = completedHoursOption match {
                  case Some(value) =>
                    value
                  case None =>
                    onEndOfInput()
                    return updatedTasks
                }

                changeCompletedHoursResult(currentTask, newCompletedHours) match {
                  case Right(validTask) =>
                    updatedTasks = replaceTask(updatedTasks, validTask)
                    currentTask = validTask

                    println("Выполненные часы изменены успешно.")
                    println("Измененное дело: ")
                    printTask(validTask).run()
                  case Left(error) =>
                    printTaskError(error).run()
                }
              case Right(TaskEditAction.CHANGE_START_DATE) =>
                println("Введите новую дату начала (ГГГГ-ММ-ДД): ")
                var startDateOption = readDateOption().run()

                while (startDateOption.exists(date => date.isAfter(currentTask.deadline))) {
                  println("Ошибка: дата начала не может быть позже дедлайна.")
                  println("Введите новую дату начала (ГГГГ-ММ-ДД): ")
                  startDateOption = readDateOption().run()
                }

                val newStartDate = startDateOption match {
                  case Some(value) =>
                    value
                  case None =>
                    onEndOfInput()
                    return updatedTasks
                }

                changeStartDateResult(currentTask, newStartDate) match {
                  case Right(validTask) =>
                    updatedTasks = replaceTask(updatedTasks, validTask)
                    currentTask = validTask

                    println("Дата начала изменена успешно.")
                    println("Измененное дело: ")
                    printTask(validTask).run()
                  case Left(error) =>
                    printTaskError(error).run()
                }
              case Right(TaskEditAction.CHANGE_DEADLINE) =>
                println("Введите новый дедлайн (ГГГГ-ММ-ДД): ")
                var deadlineOption = readDateOption().run()

                while (deadlineOption.exists(date => date.isBefore(currentTask.startDate))) {
                  println("Ошибка: дедлайн не может быть раньше даты начала.")
                  println("Введите новый дедлайн (ГГГГ-ММ-ДД): ")
                  deadlineOption = readDateOption().run()
                }

                val newDeadline = deadlineOption match {
                  case Some(value) =>
                    value
                  case None =>
                    onEndOfInput()
                    return updatedTasks
                }

                changeDeadlineResult(currentTask, newDeadline) match {
                  case Right(validTask) =>
                    updatedTasks = replaceTask(updatedTasks, validTask)
                    currentTask = validTask

                    println("Дедлайн изменен успешно.")
                    println("Измененное дело: ")
                    printTask(validTask).run()
                  case Left(error) =>
                    printTaskError(error).run()
                }
              case Right(TaskEditAction.CHANGE_PRIORITY) =>
                println("Выберите новый приоритет:\n" +
                  "1) Низкий\n" +
                  "2) Средний\n" +
                  "3) Высокий\n" +
                  "4) Наивысший")

                val newPriority = readPriorityOption().run() match {
                  case Some(value) =>
                    value
                  case None =>
                    onEndOfInput()
                    return updatedTasks
                }

                val updatedTask = changePriority(currentTask, newPriority)

                updatedTasks = replaceTask(updatedTasks, updatedTask)
                currentTask = updatedTask

                println("Приоритет изменен успешно.")
                println("Измененное дело: ")
                printTask(updatedTask).run()
              case Right(TaskEditAction.CHANGE_CAN_SPLIT) =>
                println("Можно ли разделять дело на блоки?\n" +
                  "1) Да\n" +
                  "2) Нет")
                val newCanSplit = readBooleanOption().run() match {
                  case Some(value) =>
                    value
                  case None =>
                    onEndOfInput()
                    return updatedTasks
                }

                val splittingResult =
                  if (newCanSplit) {
                    println("Введите минимальную продолжительность блока в минутах: ")
                    var minutesOption = readIntOption().run()

                    while (minutesOption.exists(value => value <= 0)) {
                      println("Ошибка: минимальная продолжительность блока должна быть больше нуля.")
                      println("Введите минимальную продолжительность блока в минутах: ")
                      minutesOption = readIntOption().run()
                    }

                    val minutes = minutesOption match {
                      case Some(value) =>
                        value
                      case None =>
                        onEndOfInput()
                        return updatedTasks
                    }

                    enableSplittingResult(currentTask, minutes)
                  } else {
                    disableSplittingResult(currentTask)
                  }

                splittingResult match {
                  case Right(validTask) =>
                    updatedTasks = replaceTask(updatedTasks, validTask)
                    currentTask = validTask

                    println("Возможность разделения на блоки изменена успешно.")
                    println("Измененное дело: ")
                    printTask(validTask).run()
                  case Left(error) =>
                    printTaskError(error).run()
                }
              case Right(TaskEditAction.CHANGE_MIN_BLOCK_MINUTES) =>
                if (currentTask.canSplit) {
                  println("Введите новую минимальную продолжительность блока в минутах: ")
                  var minBlockMinutesOption = readIntOption().run()

                  while (minBlockMinutesOption.exists(value => value <= 0)) {
                    println("Ошибка: минимальная продолжительность блока должна быть больше нуля.")
                    println("Введите новую минимальную продолжительность блока в минутах: ")
                    minBlockMinutesOption = readIntOption().run()
                  }

                  val newMinBlockMinutes = minBlockMinutesOption match {
                    case Some(value) =>
                      value
                    case None =>
                      onEndOfInput()
                      return updatedTasks
                  }

                  changeMinBlockMinutesResult(currentTask, newMinBlockMinutes) match {
                    case Right(validTask) =>
                      updatedTasks = replaceTask(updatedTasks, validTask)
                      currentTask = validTask

                      println("Минимальная продолжительность блока изменена успешно.")
                      println("Измененное дело: ")
                      printTask(validTask).run()
                    case Left(error) =>
                      printTaskError(error).run()
                  }
                } else {
                  printTaskError(TaskError.TASK_NOT_SPLITTABLE(currentTask.id)).run()
                }
              case Right(TaskEditAction.FINISH_EDITING) =>
                println("Изменение завершено.")
                editing = false
              case Left(error) =>
                printInputErrorIO(error).run()
            }
          }
        case None =>
          println("Дело с таким ID не найдено.")
      }
    }

    updatedTasks
  }
}
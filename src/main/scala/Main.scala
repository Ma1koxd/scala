import console.FreeTimeErrorPrinter.printFreeTimeError
import console.FreeTimeInput.readFreeTimeSlot
import io.AppLogger.logResult
import io.ConfigManager.{defaultConfig, loadConfigResult}
import service.FreeTimeManager.{addFreeTimeSlotResult, deleteFreeTimeSlotResult}
import console.FreeTimePrinter.printFreeTimeSlots
import console.InputUtils.{readDateOption, readIntOption, readTimeOption}
import io.ReportManager.{buildReport, saveReportResult}
import console.ScheduledBlockPrinter.printSchedule
import console.StorageErrorPrinter.printStorageError
import console.TaskEditor.editTask
import console.TaskErrorPrinter.printTaskError
import console.TaskInput.readTaskOption
import service.Scheduler.scheduleAllTasks
import service.TaskManager.{addTaskResult, cancelTaskResult, deleteTaskResult}
import console.TaskPrinter.{printTask, printTasks}
import io.StateManager.{loadStateResult, saveStateResult}
import menu.{ConsoleMenuView, MenuContainer, MenuController, MenuItem}
import model.{AppAction, AppState, FreeTimeSlot, ScheduledBlock, Task, TaskStatus}
import io_monade.IO

object Main {
  // при запуске записываем сообщение в лог
  // если запись не удалась, выводим причину ошибки
  def log(fileName: String, message: String): IO[Unit] = {
    logResult(fileName, message).flatMap {
      case Right(()) =>
        IO.delay(())
      case Left(error) =>
        printStorageError(error)
    }
  }

  def main(args: Array[String]): Unit = {
    program().run()
  }

  // готовим запуск приложения: загрузку файлов, работу меню и сохранение при выходе
  // все эти действия начинаются при вызове run()
  def program(): IO[Unit] = IO.delay {
    var tasks = List.empty[Task]
    var freeTimeSlots = List.empty[FreeTimeSlot]
    var schedule = List.empty[ScheduledBlock]
    var remainingFreeTimeSlots = List.empty[FreeTimeSlot]
    var nextId = 1
    var config = defaultConfig

    loadConfigResult("config.json").run() match {
      case Right(Some(loadedConfig)) =>
        config = loadedConfig
        println("Конфигурация успешно загружена.")
      case Right(None) =>
        println("Файл конфигурации не найден. Используются настройки по умолчанию.")
      case Left(error) =>
        printStorageError(error).run()
        println("Используются настройки по умолчанию.")
    }

    log(config.logFile, "Программа запущена").run()
    log(config.logFile, "Конфигурация приложения применена").run()

    loadStateResult(config.stateFile).run() match {
      case Right(Some(state)) =>
        tasks = state.tasks
        freeTimeSlots = state.freeTimeSlots
        nextId = state.nextId
        println("Состояние успешно загружено.")
        log(config.logFile, "Состояние программы загружено").run()
      case Right(None) =>
        println("Файл состояния не найден.")
        log(config.logFile, "Состояние программы не загружено").run()
      case Left(error) =>
        printStorageError(error).run()
        log(config.logFile, "Состояние программы не загружено").run()
    }

    remainingFreeTimeSlots = freeTimeSlots

    val view = new ConsoleMenuView()
    val controller = new MenuController(view)

    // раздел с действиями для задач

    def addTaskAction(): IO[Unit] = IO.delay {
      println("Добавление дела")

      readTaskOption(nextId).run() match {
        case Some(task) =>
          addTaskResult(tasks, task) match {
            case Right(updatedTasks) =>
              tasks = updatedTasks
              nextId = nextId + 1
              println("Дело успешно добавлено.")
              log(config.logFile, "Добавлено дело ID: " + task.id).run()
            case Left(error) =>
              printTaskError(error).run()
          }
        case None =>
          controller.stop()
      }

      schedule = List.empty[ScheduledBlock]
      remainingFreeTimeSlots = freeTimeSlots
    }

    def showTasksAction(): IO[Unit] = {
      // берём текущий список дел в момент выбора пункта меню
      IO.delay(tasks).flatMap(printTasks)
    }

    def editTaskAction(): IO[Unit] = IO.delay {
      val oldTasks = tasks
      tasks = editTask(tasks, () => controller.stop()).run()
      // проверяем, изменились ли выполненные часы хотя бы у одного дела
      // find возвращает Option, внутренний exists сравнивает часы найденного дела,
      // а если дело не найдено, возвращает false
      val completedHoursChanged = oldTasks.exists(oldTask =>
        tasks.find(task => task.id == oldTask.id)
          .exists(updatedTask => updatedTask.completedHours != oldTask.completedHours)
      )

      if (completedHoursChanged) {
        log(config.logFile, "Изменено количество выполненных часов дела").run()
      }

      if (tasks != oldTasks) {
        log(config.logFile, "Дело изменено").run()
      }

      schedule = List.empty[ScheduledBlock]
      remainingFreeTimeSlots = freeTimeSlots
    }

    def deleteTaskAction(): IO[Unit] = IO.delay {
      if (tasks.isEmpty) {
        println("Список дел пуст.\n")
      } else {
        println("Введите ID дела для удаления: ")

        readIntOption().run() match {
          case Some(id) =>
            deleteTaskResult(tasks, id) match {
              case Right(updatedTasks) =>
                tasks = updatedTasks
                println("Дело успешно удалено.")
                log(config.logFile, "Дело удалено").run()
              case Left(error) =>
                printTaskError(error).run()
            }
          case None =>
            controller.stop()
        }
      }

      schedule = List.empty[ScheduledBlock]
      remainingFreeTimeSlots = freeTimeSlots
    }

    def cancelTaskAction(): IO[Unit] = IO.delay {
      if (tasks.isEmpty) {
        println("Список дел пуст.")
      } else {
        println("Введите ID дела для отмены:")

        readIntOption().run() match {
          case Some(id) =>
            cancelTaskResult(tasks, id) match {
              case Right(updatedTasks) =>
                tasks = updatedTasks
                println("Дело отменено.")
                log(config.logFile, "Дело отменено").run()
              case Left(error) =>
                printTaskError(error).run()
            }
          case None =>
            controller.stop()
        }
      }

      schedule = List.empty[ScheduledBlock]
      remainingFreeTimeSlots = freeTimeSlots
    }

    // раздел с действиями для свободного времени

    def addFreeTimeAction(): IO[Unit] = IO.delay {
      readFreeTimeSlot().run() match {
        case Some(slot) =>
          addFreeTimeSlotResult(freeTimeSlots, slot) match {
            case Right(updatedFreeTimeSlots) =>
              freeTimeSlots = updatedFreeTimeSlots
              println("Свободное время добавлено успешно.")
              log(config.logFile, "Добавлен интервал свободного времени").run()
            case Left(error) =>
              printFreeTimeError(error).run()
          }
        case None =>
          controller.stop()
      }

      schedule = List.empty[ScheduledBlock]
      remainingFreeTimeSlots = freeTimeSlots
    }

    def showFreeTimeAction(): IO[Unit] = {
      IO.delay(remainingFreeTimeSlots).flatMap(printFreeTimeSlots)
    }

    def deleteFreeTimeAction(): IO[Unit] = IO.delay {
      if (freeTimeSlots.isEmpty) {
        println("Свободное время не задано.")
      } else {
        println("Введите дату свободного времени для удаления (ГГГГ-ММ-ДД): ")

        // slotKey - это Option с парой даты и времени, None означает завершение ввода
        val slotKey = readDateOption().run().flatMap(date => {
          println("Введите время начала удаляемого промежутка (ЧЧ:ММ): ")
          readTimeOption().run().map(startTime => (date, startTime))
        })

        slotKey match {
          case Some((date, startTime)) =>
            deleteFreeTimeSlotResult(freeTimeSlots, date, startTime) match {
              case Right(updatedFreeTimeSlots) =>
                freeTimeSlots = updatedFreeTimeSlots
                println("Свободное время успешно удалено.")
                log(config.logFile, "Удалён интервал свободного времени").run()
              case Left(error) =>
                printFreeTimeError(error).run()
            }
          case None =>
            controller.stop()
        }
      }

      schedule = List.empty[ScheduledBlock]
      remainingFreeTimeSlots = freeTimeSlots
    }

    // раздел действий с расписанием

    def buildScheduleAction(): IO[Unit] = IO.delay {
      println("Введите текущую дату планирования (ГГГГ-ММ-ДД):")
      readDateOption().run() match {
        case Some(currentDate) =>
          log(config.logFile, "Начато построение расписания на дату: " + currentDate).run()

          val result = scheduleAllTasks(tasks, freeTimeSlots, currentDate)
          schedule = result.blocks
          remainingFreeTimeSlots = result.remainingFreeTimeSlots
          log(config.logFile, "Построение расписания завершено. Создано блоков: " + schedule.length).run()
          printSchedule(schedule).run()

          if (result.unplacedTasks.nonEmpty) {
            val totalUnplacedMinutes = result.unplacedTasks.map(task => task.remainingMinutes).sum
            val totalUnplacedHours = totalUnplacedMinutes / 60.0
            log(config.logFile, "Не удалось разместить дел: " + result.unplacedTasks.length
              + ", не размещено часов: " + totalUnplacedHours).run()

            println("\nПлан построен не полностью.")
            println("Не удалось разместить задач: " + result.unplacedTasks.length)
            println("Не размещено работы: " + totalUnplacedHours + " часов")
            println("\nНе удалось разместить следующие задачи: \n")

            for (task <- result.unplacedTasks) {
              printTask(task).run()
            }
          }

          val overdueTasks = result.updatedTasks.filter(task =>
            task.status == TaskStatus.OVERDUE
          )

          if (overdueTasks.nonEmpty) {
            log(config.logFile, "Обнаружено просроченных дел: " + overdueTasks.length).run()
            println("\nПросроченные задачи:\n")

            for (task <- overdueTasks) {
              printTask(task).run()
            }
          }

          println("Оставшееся свободное время после составления расписания:")

          if (remainingFreeTimeSlots.isEmpty) {
            println("Свободного времени не осталось.\n")
          } else {
            printFreeTimeSlots(remainingFreeTimeSlots).run()
          }

          tasks = result.updatedTasks
        case None =>
          controller.stop()
      }
    }

    def showScheduleAction(): IO[Unit] = {
      IO.delay(schedule).flatMap(printSchedule)
    }

    // работа с конфигурацией

    def reloadConfigAction(): IO[Unit] = IO.delay {
      loadConfigResult("config.json").run() match {
        case Right(Some(loadedConfig)) =>
          config = loadedConfig
          println("Конфигурация успешно загружена.")
        case Right(None) =>
          println("Файл конфигурации не найден. Сохраняются текущие настройки.")
        case Left(error) =>
          printStorageError(error).run()
          println("Сохраняются текущие настройки.")
      }

      log(config.logFile, "Выполнена попытка перезагрузки конфигурации").run()
    }

    // работа с отчетом

    def createReportAction(): IO[Unit] = IO.delay {
      val report = buildReport(
        tasks,
        schedule,
        remainingFreeTimeSlots
      )

      saveReportResult(config.reportDirectory, report).run() match {
        case Right(file) =>
          println("Отчёт успешно создан: " + file)
          log(config.logFile, "Создан текстовый отчёт").run()
        case Left(error) =>
          printStorageError(error).run()
          log(config.logFile, "Ошибка при создании текстового отчёта").run()
      }
    }

    // выход из проги

    def exitAction(): IO[Unit] = IO.delay {
      val state = AppState(
        tasks,
        freeTimeSlots,
        nextId
      )

      saveStateResult(state, config.stateFile).run() match {
        case Right(()) =>
          println("Состояние сохранено успешно.")
          log(config.logFile, "Состояние программы сохранено").run()
        case Left(error) =>
          printStorageError(error).run()
          log(config.logFile, "Ошибка при сохранении состояния программы").run()
      }

      log(config.logFile, "Программа завершена").run()
    }

    // пункты меню передают действия, представленные через ADT, в handleAppAction,
    // который вызывает нужный нам сценарий
    def handleAppAction(action: AppAction): IO[Unit] = {
      action match {
        case AppAction.ADD_TASK =>
          addTaskAction()
        case AppAction.SHOW_TASKS =>
          showTasksAction()
        case AppAction.EDIT_TASK =>
          editTaskAction()
        case AppAction.DELETE_TASK =>
          deleteTaskAction()
        case AppAction.CANCEL_TASK =>
          cancelTaskAction()
        case AppAction.ADD_FREE_TIME =>
          addFreeTimeAction()
        case AppAction.SHOW_FREE_TIME =>
          showFreeTimeAction()
        case AppAction.DELETE_FREE_TIME =>
          deleteFreeTimeAction()
        case AppAction.BUILD_SCHEDULE =>
          buildScheduleAction()
        case AppAction.SHOW_SCHEDULE =>
          showScheduleAction()
        case AppAction.RELOAD_CONFIG =>
          reloadConfigAction()
        case AppAction.CREATE_REPORT =>
          createReportAction()
      }
    }

    // переписываем менюшки, чтобы действия были явно описанными через ADT
    val tasksMenu = MenuContainer(
      "Работа с делами", List(
        MenuItem("Добавить дело", handleAppAction(AppAction.ADD_TASK)),
        MenuItem("Показать дела", handleAppAction(AppAction.SHOW_TASKS)),
        MenuItem("Изменить дело", handleAppAction(AppAction.EDIT_TASK)),
        MenuItem("Удалить дело", handleAppAction(AppAction.DELETE_TASK)),
        MenuItem("Отменить дело", handleAppAction(AppAction.CANCEL_TASK))
      )
    )

    val freeTimeMenu = MenuContainer(
      "Свободное время", List(
        MenuItem("Добавить свободное время", handleAppAction(AppAction.ADD_FREE_TIME)),
        MenuItem("Показать свободное время", handleAppAction(AppAction.SHOW_FREE_TIME)),
        MenuItem("Удалить свободное время", handleAppAction(AppAction.DELETE_FREE_TIME))
      )
    )

    val scheduleMenu = MenuContainer(
      "Расписание", List(
        MenuItem("Составить расписание", handleAppAction(AppAction.BUILD_SCHEDULE)),
        MenuItem("Показать расписание", handleAppAction(AppAction.SHOW_SCHEDULE))
      )
    )

    val mainMenu = MenuContainer(
      "Главное меню", List(
        tasksMenu,
        freeTimeMenu,
        scheduleMenu,
        MenuItem("Перезагрузить конфигурацию", handleAppAction(AppAction.RELOAD_CONFIG)),
        MenuItem("Создать отчёт", handleAppAction(AppAction.CREATE_REPORT))
      )
    )

    // когда меню завершится, сохраняем текущее состояние и записываем завершение в лог
    // _ здесь -> это (), результат работы меню. Для сохранения важно,
    // когда меню закончилось: flatMap запускает exitAction именно после этого.
    val menuProgram = controller.run(mainMenu)
    menuProgram.flatMap(_ => exitAction()).run()
  }
}
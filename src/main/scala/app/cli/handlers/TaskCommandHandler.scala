package app.cli.handlers

import app.{AppError, AppState, CommandError}
import app.cli.{CliCommand, CliCommandResult}

object TaskCommandHandler:
  def handles(command: CliCommand): Boolean =
    command match
      case _: CliCommand.ReserveTask |
          _: CliCommand.EditTaskDescription |
          _: CliCommand.EditTaskStart |
          _: CliCommand.EditTaskDivision |
          _: CliCommand.EditTaskDuration |
          _: CliCommand.EditTaskPriority |
          _: CliCommand.EditTaskEnd |
          _: CliCommand.CancelTask |
          _: CliCommand.ProgressTask => true
      case _ => false

  // ЛР1: List[String] заменён на CliCommand.
  def handle(state: AppState, command: CliCommand): Either[AppError, CliCommandResult] =
    command match
      case CliCommand.ReserveTask(name, allowed) =>
        state.editTaskReserve(name, allowed)
          .map(result(name, s"Reserve usage for '$name': ${if allowed then "on" else "off"}",
            s"Reserve permission changed: $name -> $allowed"))
      case CliCommand.EditTaskDescription(name, description) =>
        state.editTaskDescription(name, description)
          .map(result(name, s"Task description edited: $name", s"Task changed: description, $name"))
      case CliCommand.EditTaskStart(name, date) =>
        state.editTaskStartDate(name, date)
          .map(result(name, s"Task start date edited: $name", s"Task changed: start date, $name"))
      case CliCommand.EditTaskDivision(name, duration, divisible) =>
        state.editTaskDivision(name, divisible, duration)
          .map(result(name, s"Task division edited: $name", s"Task changed: block/divisibility, $name"))
      case CliCommand.EditTaskDuration(name, duration) =>
        state.editTaskDuration(name, duration)
          .map(result(name, s"Task edited: $name", s"Task duration edited: $name"))
      case CliCommand.EditTaskPriority(name, priority) =>
        state.editTaskPriority(name, priority)
          .map(result(name, s"Task priority edited: $name", s"Task priority edited: $name"))
      case CliCommand.EditTaskEnd(name, date) =>
        state.editTaskEndDate(name, date)
          .map(result(name, s"Task deadline edited: $name", s"Task deadline edited: $name"))
      case CliCommand.CancelTask(name) =>
        state.cancelTask(name)
          .map(result(name, s"Task cancelled: $name", s"Task cancelled: $name"))
      case CliCommand.ProgressTask(name, duration) =>
        state.updateTaskProgress(name, duration)
          .map(result(name, s"Progress updated for task: $name",
            s"Progress recorded for task: $name, duration: $duration"))
      case _ =>
        Left(CommandError("Unsupported task command"))

  private def result(
                     name: String,
                     message: String,
                     log: String
                   )(state: AppState): CliCommandResult =
    CliCommandResult(state, Some(message), Some(log))

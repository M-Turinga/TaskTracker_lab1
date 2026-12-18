package app.cli.handlers

import app.{AppError, AppState, CommandError}
import app.cli.{CliCommand, CliCommandResult}

object BusyCommandHandler:
  def handles(command: CliCommand): Boolean =
    command match
      case _: CliCommand.EditBusyDescription |
          _: CliCommand.EditBusyTime |
          _: CliCommand.EditBusyDate => true
      case _ => false

  // ЛР1: строки времени и дат заменены на LocalTime и LocalDate.
  def handle(state: AppState, command: CliCommand): Either[AppError, CliCommandResult] =
    command match
      case CliCommand.EditBusyDescription(name, description) =>
        state.editBusyDescription(name, description)
          .map(result(name, s"Busy description edited: $name",
            s"Busy interval changed: description, $name"))
      case CliCommand.EditBusyDate(name, date) =>
        state.editBusyDate(name, date).map { updated =>
          CliCommandResult(
            updated,
            Some(s"Busy date edited: $name"),
            Some(s"Busy interval changed: date, $name"),
            updated.warnings.size > state.warnings.size
          )
        }
      case CliCommand.EditBusyTime(name, start, end, overnight) =>
        state.editBusyTime(name, start, end, overnight)
          .map(result(name, s"Busy interval edited: $name",
            s"Busy interval changed: time, $name"))
      case _ =>
        Left(CommandError("Unsupported busy command"))

  private def result(
                     name: String,
                     message: String,
                     log: String
                   )(state: AppState): CliCommandResult =
    CliCommandResult(state, Some(message), Some(log))

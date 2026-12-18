package app.cli.handlers

import app.{AppError, AppState, CommandError}
import app.cli.{CliCommand, CliCommandResult}

object RoutineCommandHandler:
  def handles(command: CliCommand): Boolean =
    command match
      case _: CliCommand.EditRoutineDescription |
          _: CliCommand.EditRoutineDays |
          _: CliCommand.EditRoutineDisabled => true
      case _ => false

  def handle(state: AppState, command: CliCommand): Either[AppError, CliCommandResult] =
    command match
      case CliCommand.EditRoutineDescription(name, description) =>
        state.editRoutineDescription(name, description).map { updated =>
          CliCommandResult(
            updated,
            Some(s"Routine description edited: $name"),
            Some(s"Routine changed: description, $name")
          )
        }
      case CliCommand.EditRoutineDays(name, days, start, end) =>
        for
          afterDays <- state.editRoutineDays(name, days)
          updated <- afterDays.editRoutinePeriod(name, start, end)
        yield CliCommandResult(
          updated,
          Some(s"Routine period and days edited: $name"),
          Some(s"Routine changed: days and period, $name")
        )
      case CliCommand.EditRoutineDisabled(name, disabled) =>
        state.editRoutineDisabled(name, disabled).map { updated =>
          CliCommandResult(
            updated,
            Some(s"Routine ${if disabled then "disabled" else "enabled"}: $name"),
            Some(s"Routine changed: disabled ${if disabled then "on" else "off"}, $name")
          )
        }
      case _ =>
        Left(CommandError("Unsupported routine command"))

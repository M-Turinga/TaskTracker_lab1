package app.cli.handlers

import app.{AppError, AppState, CommandError}
import app.cli.{CliCommand, CliCommandResult, CliOutput}

object PlanCommandHandler:
  def handles(command: CliCommand): Boolean =
    command match
      case _: CliCommand.BuildPlan |
          CliCommand.RebuildPlan |
          _: CliCommand.MarkDayUnavailable |
          _: CliCommand.ShowDay |
          _: CliCommand.ShowWeek |
          CliCommand.ShowPeriod |
          _: CliCommand.ShowSchedule => true
      case _ => false

  // ЛР1: разбор дат в handler заменён на поля CliCommand.
  def handle(state: AppState, command: CliCommand): Either[AppError, CliCommandResult] =
    command match
      case CliCommand.BuildPlan(period) =>
        state.buildPlan(period).map { updated =>
          CliCommandResult(
            updated,
            Some(s"Plan built. Days: ${days(updated)}"),
            Some(s"Plan building completed: ${days(updated)} days")
          )
        }
      case CliCommand.RebuildPlan =>
        state.rebuildPlan.map { updated =>
          CliCommandResult(
            updated,
            Some("Plan rebuilt"),
            Some(s"Plan rebuild completed: ${days(updated)} days")
          )
        }
      case CliCommand.MarkDayUnavailable(day) =>
        Right(CliCommandResult(
          state.markDayUnavailable(day),
          Some(s"Day marked as unavailable: $day")
        ))
      case CliCommand.ShowDay(day) =>
        CliOutput.showDay(state, day)
        Right(CliCommandResult(state))
      case CliCommand.ShowWeek(day) =>
        CliOutput.showWeek(state, day)
        Right(CliCommandResult(state))
      case CliCommand.ShowPeriod =>
        CliOutput.showPeriod(state)
        Right(CliCommandResult(state))
      case CliCommand.ShowSchedule(name) =>
        CliOutput.showTaskSchedule(state, name)
        Right(CliCommandResult(state))
      case _ =>
        Left(CommandError("Unsupported planning command"))

  private def days(state: AppState): Int =
    state.plan.map(_.daysWithPlans.size).getOrElse(0)

package app.cli.handlers

import app.cli.{CliCommand, CliCommandResult, CliOutput}
import app.{
  AppError,
  AppState,
  CommandError,
  StateStorage
}
import config.AppConfig

object StateCommandHandler:
  def handles(command: CliCommand): Boolean =
    command match
      case CliCommand.AddDefaults |
          _: CliCommand.RenameMission |
          _: CliCommand.DeleteMission |
          CliCommand.ReloadConfig |
          CliCommand.SaveState |
          CliCommand.LoadState |
          CliCommand.ShowHelp |
          CliCommand.ShowTasks |
          CliCommand.ShowUnplaced |
          CliCommand.ShowOverloaded => true
      case _ => false

  // ЛР1: имя команды и список аргументов заменены CliCommand.
  def handle(state: AppState, command: CliCommand): Either[AppError, CliCommandResult] =
    command match
      case CliCommand.AddDefaults =>
        Right(CliCommandResult(
          state.addDefaultRoutines,
          Some("Default routines added"),
          Some("Default routines added")
        ))
      case CliCommand.RenameMission(oldName, newName) =>
        state.renameMission(oldName, newName)
          .map(result(_, s"Mission renamed: $oldName -> $newName",
            s"Mission renamed: $oldName -> $newName"))
      case CliCommand.DeleteMission(name) =>
        state.removeMission(name)
          .map(result(_, s"Mission deleted: $name", s"Mission deleted: $name"))
      case CliCommand.ReloadConfig =>
        AppConfig.loadDefault.map { config =>
          CliCommandResult(
            state.copy(config = config),
            Some("Configuration reloaded"),
            Some("Configuration reloaded and validated"),
            state.plan.nonEmpty
          )
        }
      case CliCommand.SaveState =>
        StateStorage.save(state, state.config.stateFile)
          .map(_ => CliCommandResult(
            state,
            Some(s"State saved to ${state.config.stateFile}"),
            Some("State saved successfully")
          ))
      case CliCommand.LoadState =>
        StateStorage.load(state.config.stateFile, state.config)
          .map(updated => CliCommandResult(
            updated,
            Some(s"State loaded from ${state.config.stateFile}"),
            Some("State loaded successfully")
          ))
      case CliCommand.ShowHelp =>
        CliOutput.showHelp()
        Right(CliCommandResult(state))
      case CliCommand.ShowTasks =>
        CliOutput.showTasks(state)
        Right(CliCommandResult(state))
      case CliCommand.ShowUnplaced =>
        CliOutput.showUnplaced(state)
        Right(CliCommandResult(state))
      case CliCommand.ShowOverloaded =>
        CliOutput.showOverloaded(state)
        Right(CliCommandResult(state))
      case _ =>
        Left(CommandError("Unsupported state command"))

  private def result(state: AppState, message: String, log: String): CliCommandResult =
    CliCommandResult(state, Some(message), Some(log))

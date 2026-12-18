package app.cli.handlers

import app.cli.{CliCommand, CliCommandResult}
import app.{AppError, AppState, CommandError, ReportGenerator}

object ReportCommandHandler:
  def handles(command: CliCommand): Boolean =
    command == CliCommand.ShowReport

  def handle(state: AppState, command: CliCommand): Either[AppError, CliCommandResult] =
    if command == CliCommand.ShowReport then
      println(ReportGenerator.create(state))
      ReportGenerator.save(state).map(path =>
        CliCommandResult(state, Some(s"Report saved to $path"), Some(s"Report created successfully: $path"))
      )
    else
      Left(CommandError("Usage: report"))

package app.cli

import app.*
import app.cli.handlers.{
  BusyCommandHandler,
  PlanCommandHandler,
  ReportCommandHandler,
  RoutineCommandHandler,
  StateCommandHandler,
  TaskCommandHandler
}
import app.processors.{
  BusyProcessor,
  MissionProcessor,
  RoutineProcessor,
  TaskProcessor
}
import dto.ISchedulableMission

import scala.annotation.tailrec
import scala.io.StdIn

object CliApplication:
  def run(initialState: AppState): Unit =
    var state = initialState
    var running = true

    val processors: Map[MissionCommandKind, MissionProcessor] = Map(
      MissionCommandKind.Task -> new TaskProcessor(),
      MissionCommandKind.Routine -> new RoutineProcessor(),
      MissionCommandKind.Busy -> new BusyProcessor()
    )

    def askToRebuild(): Unit =
      print("Перестроить план? (yes/no)\n")
      val answer = Option(StdIn.readLine()).map(_.trim.toLowerCase).getOrElse("no")
      if answer == "yes" || answer == "y" then
        state.rebuildPlan match
          case Right(updated) =>
            state = updated
            println("Plan rebuilt")
            AppLogger.log(state.config.logFile, "Plan rebuild completed")
          case Left(error) =>
            state = state.copy(plan = None)
            println(s"Plan was not rebuilt: $error")
            AppLogger.log(state.config.logFile, s"Plan rebuild failed: $error")
      else
        state = state.copy(plan = None)
        println("Plan was not rebuilt")
        AppLogger.log(state.config.logFile, "Plan rebuild declined; current plan cleared")

    def applyResult(result: CliCommandResult, previousWarnings: Int): Unit =
      state = result.state
      result.message.foreach(println)
      result.logMessage.foreach(message => AppLogger.log(state.config.logFile, message))
      val newWarnings = state.warnings.drop(previousWarnings)
      newWarnings.foreach { warning =>
        println(s"Warning: $warning")
        AppLogger.log(state.config.logFile, s"Planning warning: $warning")
      }
      if result.rebuildRequired then askToRebuild()

    def handleTypedCommand(
                           command: CliCommand,
                           previousWarnings: Int,
                           input: String
                         ): Unit =
      if command == CliCommand.Exit then
        running = false
        AppLogger.log(state.config.logFile, "Application stopped")
      else
        val handled: Option[Either[AppError, CliCommandResult]] =
          if TaskCommandHandler.handles(command) then
            Some(TaskCommandHandler.handle(state, command))
          else if BusyCommandHandler.handles(command) then
            Some(BusyCommandHandler.handle(state, command))
          else if RoutineCommandHandler.handles(command) then
            Some(RoutineCommandHandler.handle(state, command))
          else if PlanCommandHandler.handles(command) then
            Some(PlanCommandHandler.handle(state, command))
          else if StateCommandHandler.handles(command) then
            Some(StateCommandHandler.handle(state, command))
          else if ReportCommandHandler.handles(command) then
            Some(ReportCommandHandler.handle(state, command))
          else
            None

        handled match
          case Some(Right(result)) =>
            applyResult(result, previousWarnings)
          case Some(Left(error)) =>
            println(s"Error: ${error.message}")
            AppLogger.log(state.config.logFile, s"Command failed: $input; ${error.message}")
          case None =>
            command match
              case CliCommand.AddMission(kind, arguments) =>
                processors(kind).constructMission(arguments) match
                  case Left(error) =>
                    println(s"Error: ${error.message}")
                    AppLogger.log(state.config.logFile, s"Command failed: $input; ${error.message}")
                  case Right(mission) =>
                    state.addMissionChecked(mission) match
                      case Left(error) =>
                        println(s"Error: ${error.message}")
                        AppLogger.log(state.config.logFile, s"Command failed: $input; ${error.message}")
                      case Right(updated) =>
                        state = updated
                        CliOutput.showMission(mission)
                        println(s"Saved in memory. Missions: ${state.missions.size}")
                        AppLogger.log(state.config.logFile, s"Mission added: ${mission.name}")
                        if state.warnings.size > previousWarnings then
                          println(s"Warning: ${state.warnings.last}")
                          askToRebuild()
              case _ =>
                println("Error: Unsupported command")
                AppLogger.log(state.config.logFile, s"Command failed: $input")

    def handleInput(input: String): Unit =
      AppLogger.log(state.config.logFile, s"Command: $input")
      val previousWarnings = state.warnings.size

      // ЛР1: dispatch по строкам заменён на dispatch по CliCommand.
      CliCommandParser.parse(input, processors) match
        case Left(error) =>
          println(s"Error: ${error.message}")
          AppLogger.log(state.config.logFile, s"Command failed: $input; ${error.message}")
        case Right(command) =>
          handleTypedCommand(command, previousWarnings, input)

    @tailrec
    def loop(): Unit =
      if running then
        print("> ")
        Option(StdIn.readLine()) match
          case None =>
            AppLogger.log(state.config.logFile, "Application stopped (EOF)")
          case Some(line) =>
            val input = line.trim
            if input.nonEmpty then handleInput(input)
            loop()

    loop()

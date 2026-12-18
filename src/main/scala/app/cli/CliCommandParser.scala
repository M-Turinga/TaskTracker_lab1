package app.cli

import app.{AppError, CommandError}
import app.processors.{MissionProcessor, ProcessUtils}
import dto.MissionPriority
import dto.datetime.{DateInterval, TimeUtils}

import java.time.LocalDate

object CliCommandParser:
  def parse(
            input: String,
            processors: Map[MissionCommandKind, MissionProcessor]
          ): Either[AppError, CliCommand] =
    val parts = input.trim.split("\\s+").toList

    parts match
      case "task" :: arguments =>
        parseMission(MissionCommandKind.Task, arguments, processors)
      case "routine" :: arguments =>
        parseMission(MissionCommandKind.Routine, arguments, processors)
      case "busy" :: arguments =>
        parseMission(MissionCommandKind.Busy, arguments, processors)
      case "reserve" :: name :: "on" :: Nil =>
        Right(CliCommand.ReserveTask(name, allowed = true))
      case "reserve" :: name :: "off" :: Nil =>
        Right(CliCommand.ReserveTask(name, allowed = false))
      case "edit-task" :: name :: "--desc" :: values if values.nonEmpty =>
        Right(CliCommand.EditTaskDescription(name, values.mkString(" ")))
      case "edit-task" :: name :: "--start" :: value :: Nil =>
        lift(TimeUtils.parseDate(value)).map(CliCommand.EditTaskStart(name, _))
      case "edit-task" :: name :: "--block" :: block :: "--divisible" :: value :: Nil =>
        for
          duration <- lift(TimeUtils.parseDuration(block))
          divisible <- parseOnOff(value)
        yield CliCommand.EditTaskDivision(name, duration, divisible)
      case "edit-task" :: name :: "--dur" :: value :: Nil =>
        lift(TimeUtils.parseDuration(value)).map(CliCommand.EditTaskDuration(name, _))
      case "edit-task" :: name :: "--priority" :: value :: Nil =>
        lift(MissionPriority.parsePriority(value))
          .map(CliCommand.EditTaskPriority(name, _))
      case "edit-task" :: name :: "--end" :: value :: Nil =>
        lift(TimeUtils.parseDate(value)).map(CliCommand.EditTaskEnd(name, _))
      case "cancel" :: name :: Nil =>
        Right(CliCommand.CancelTask(name))
      case "progress" :: name :: value :: Nil =>
        val normalized =
          if value.endsWith("h") || value.endsWith("m") then value else s"${value}h"
        lift(TimeUtils.parseDuration(normalized))
          .map(CliCommand.ProgressTask(name, _))
      case "edit-routine" :: name :: "--desc" :: values if values.nonEmpty =>
        Right(CliCommand.EditRoutineDescription(name, values.mkString(" ")))
      case "edit-routine" :: name :: "--days" :: days ::
          "--start-date" :: start :: "--end-date" :: end :: Nil =>
        for
          parsedDays <- lift(TimeUtils.parseWeekdays(days.replace(",", " ")))
          parsedStart <- lift(TimeUtils.parseDate(start))
          parsedEnd <- lift(TimeUtils.parseDate(end))
        yield CliCommand.EditRoutineDays(name, parsedDays, parsedStart, parsedEnd)
      case "edit-routine" :: name :: "--disabled" :: value :: Nil =>
        parseOnOff(value).map(CliCommand.EditRoutineDisabled(name, _))
      case "edit-busy" :: name :: "--desc" :: values if values.nonEmpty =>
        Right(CliCommand.EditBusyDescription(name, values.mkString(" ")))
      case "edit-busy" :: name :: "--date" :: date :: Nil =>
        lift(TimeUtils.parseDate(date)).map(CliCommand.EditBusyDate(name, _))
      case "edit-busy" :: name :: "--start" :: start :: "--end" :: end :: rest =>
        for
          parsedStart <- lift(TimeUtils.parseTime(start))
          parsedEnd <- lift(TimeUtils.parseTime(end))
          overnight <- parseOvernight(rest)
        yield CliCommand.EditBusyTime(name, parsedStart, parsedEnd, overnight)
      case "plan" :: start :: end :: Nil =>
        for
          parsedStart <- lift(TimeUtils.parseDate(start))
          parsedEnd <- lift(TimeUtils.parseDate(end))
        yield CliCommand.BuildPlan(DateInterval(parsedStart, parsedEnd))
      case "rebuild" :: Nil =>
        Right(CliCommand.RebuildPlan)
      case "unavailable" :: date :: Nil =>
        lift(TimeUtils.parseDate(date)).map(CliCommand.MarkDayUnavailable(_))
      case "day" :: date :: Nil =>
        lift(TimeUtils.parseDate(date)).map(CliCommand.ShowDay(_))
      case "week" :: date :: Nil =>
        lift(TimeUtils.parseDate(date)).map(CliCommand.ShowWeek(_))
      case "period" :: Nil =>
        Right(CliCommand.ShowPeriod)
      case "schedule" :: name :: Nil =>
        Right(CliCommand.ShowSchedule(name))
      case "defaults" :: Nil =>
        Right(CliCommand.AddDefaults)
      case "edit" :: oldName :: "--name" :: newName :: Nil =>
        Right(CliCommand.RenameMission(oldName, newName))
      case "delete" :: name :: Nil =>
        Right(CliCommand.DeleteMission(name))
      case "reload" :: Nil =>
        Right(CliCommand.ReloadConfig)
      case "save" :: Nil =>
        Right(CliCommand.SaveState)
      case "load" :: Nil =>
        Right(CliCommand.LoadState)
      case "help" :: Nil =>
        Right(CliCommand.ShowHelp)
      case "tasks" :: Nil =>
        Right(CliCommand.ShowTasks)
      case "unplaced" :: Nil =>
        Right(CliCommand.ShowUnplaced)
      case "overloaded" :: Nil =>
        Right(CliCommand.ShowOverloaded)
      case "report" :: Nil =>
        Right(CliCommand.ShowReport)
      case "exit" :: Nil =>
        Right(CliCommand.Exit)
      case _ =>
        Left(CommandError("Unknown command or invalid arguments"))

  private def parseMission(
                           kind: MissionCommandKind,
                           arguments: List[String],
                           processors: Map[MissionCommandKind, MissionProcessor]
                         ): Either[AppError, CliCommand] =
    processors
      .get(kind)
      .toRight[AppError](CommandError(s"Processor is not configured for $kind"))
      .flatMap { processor =>
        ProcessUtils.parseArgs(arguments, processor.possibleFlags)
          .map(values => CliCommand.AddMission(kind, values))
      }

  // ЛР1: строковые ошибки утилит заменены на CommandError на границе CLI.
  private def lift[A](result: Either[String, A]): Either[AppError, A] =
    result.left.map(CommandError.apply)

  private def parseOnOff(value: String): Either[AppError, Boolean] =
    value match
      case "on" => Right(true)
      case "off" => Right(false)
      case _ => Left(CommandError("Value must be on or off"))

  private def parseOvernight(values: List[String]): Either[AppError, Boolean] =
    values match
      case Nil => Right(false)
      case "--overnight" :: "on" :: Nil => Right(true)
      case "--overnight" :: "off" :: Nil => Right(false)
      case _ => Left(CommandError("Value for --overnight must be on or off"))

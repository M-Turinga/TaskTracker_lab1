package app.cli

import dto.MissionPriority
import dto.datetime.DateInterval

import java.time.{LocalDate, LocalTime}
import scala.concurrent.duration.FiniteDuration

enum MissionCommandKind:
  case Task
  case Routine
  case Busy

enum CliCommand:
  case AddMission(kind: MissionCommandKind, arguments: Map[String, String])
  case ReserveTask(name: String, allowed: Boolean)
  case EditTaskDescription(name: String, description: String)
  case EditTaskStart(name: String, date: LocalDate)
  case EditTaskDivision(name: String, duration: FiniteDuration, divisible: Boolean)
  case EditTaskDuration(name: String, duration: FiniteDuration)
  case EditTaskPriority(name: String, priority: MissionPriority)
  case EditTaskEnd(name: String, date: LocalDate)
  case CancelTask(name: String)
  case ProgressTask(name: String, duration: FiniteDuration)
  case EditRoutineDescription(name: String, description: String)
  case EditRoutineDays(name: String, days: Set[java.time.DayOfWeek], start: LocalDate, end: LocalDate)
  case EditRoutineDisabled(name: String, disabled: Boolean)
  case EditBusyDescription(name: String, description: String)
  case EditBusyTime(name: String, start: LocalTime, end: LocalTime, overnight: Boolean)
  case EditBusyDate(name: String, date: LocalDate)
  case BuildPlan(period: DateInterval)
  case RebuildPlan
  case MarkDayUnavailable(day: LocalDate)
  case ShowDay(day: LocalDate)
  case ShowWeek(day: LocalDate)
  case ShowPeriod
  case ShowSchedule(name: String)
  case AddDefaults
  case RenameMission(oldName: String, newName: String)
  case DeleteMission(name: String)
  case ReloadConfig
  case SaveState
  case LoadState
  case ShowHelp
  case ShowTasks
  case ShowUnplaced
  case ShowOverloaded
  case ShowReport
  case Exit

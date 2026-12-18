package app.services

import app.{AppError, AppState, InvalidDataError, NotFoundError}
import dto.busy.Busy
import dto.datetime.TimeInterval

import java.time.{LocalDate, LocalTime}

object BusyEditor:
  def editTime(
               state: AppState,
               busyName: String,
               start: LocalTime,
               end: LocalTime,
               allowCrossingMidnight: Boolean
              ): Either[AppError, AppState] =
    if start == end || (end.isBefore(start) && !allowCrossingMidnight) then
       Left(InvalidDataError("Busy interval cannot have zero duration"))
    else
      val (updated, previousBusy) = replaceBusy(state, busyName) { busy =>
        busy.copy(
          concreteTime = TimeInterval(start, end, allowCrossingMidnight)
        )
      }
      updateBusyState(
        state,
        busyName,
        updated,
        previousBusy,
        s"Edited busy interval '$busyName' conflicts with the current plan. Rebuild is required."
      )

  def editDate(
               state: AppState,
               busyName: String,
               date: LocalDate
              ): Either[AppError, AppState] =
    val (updated, previousBusy) = replaceBusy(state, busyName) { busy =>
      busy.copy(date = dto.datetime.DateInterval(date))
    }
    updateBusyState(
      state,
      busyName,
      updated,
      previousBusy,
      s"Edited busy interval '$busyName' conflicts with the current plan. Rebuild is required."
    )

  def editDescription(
                      state: AppState,
                      busyName: String,
                      description: String
                     ): Either[AppError, AppState] =
    val found = state.missions.exists {
      case busy: Busy => busy.name.equalsIgnoreCase(busyName)
      case _ => false
    }
    if !found then
       Left(NotFoundError("busy interval", busyName))
    else
      Right(state.copy(
        missions = state.missions.map {
          case busy: Busy if busy.name.equalsIgnoreCase(busyName) =>
            busy.copy(task = busy.task.copy(description = description))
          case mission =>
            mission
        },
        plan = None
      ))

  private def replaceBusy(
                          state: AppState,
                          busyName: String
                        )(
                          update: Busy => Busy
                        ): (Seq[dto.ISchedulableMission], Option[Busy]) =
    var previousBusy: Option[Busy] = None
    val updated = state.missions.map {
      case busy: Busy if busy.task.name.equalsIgnoreCase(busyName) =>
        previousBusy = Some(busy)
        update(busy)
      case mission =>
        mission
    }
    (updated, previousBusy)

  private def updateBusyState(
                              state: AppState,
                              busyName: String,
                              updated: Seq[dto.ISchedulableMission],
                              previousBusy: Option[Busy],
                              conflictMessage: String
                             ): Either[AppError, AppState] =
    if previousBusy.isEmpty then
       Left(NotFoundError("busy interval", busyName))
    else
      val editedBusy = updated.collectFirst {
        case busy: Busy if busy.name.equalsIgnoreCase(busyName) => busy
      }
      val conflict = for
        currentPlan <- state.plan
        oldBusy <- previousBusy
        newBusy <- editedBusy
      yield BusyConflictService.conflictsWithPlan(
        newBusy,
        BusyConflictService.removeBusyFromPlan(currentPlan, oldBusy)
      )
      val hasConflict = conflict.getOrElse(false)
      val warnings =
        if hasConflict then state.warnings :+ conflictMessage
        else state.warnings

      Right(state.copy(
        missions = updated,
        plan = if hasConflict then state.plan else None,
        warnings = warnings
      ))

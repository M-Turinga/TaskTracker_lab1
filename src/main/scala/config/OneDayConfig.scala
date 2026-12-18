package config

import app.{AppError, ConfigurationError}
import java.time.LocalTime

final case class OneDayConfig(
                               dayStart: LocalTime,
                               dayEnd: LocalTime,
                               maximumTaskHoursPerDay: Int,
                               minimumTaskBlockMinutes: Int,
                               maximumTaskBlockMinutes: Int,
                               breakAfterMinutes: Int,
                               breakDurationMinutes: Int,
                               dailyReserveMinutes: Int,
                               deadlineReserveDays: Int,
                               periodReserveMinutes: Int = 0
                             )

object OneDayConfig:
  // ЛР1: ошибка конфигурации заменена с String на ConfigurationError.
  def validateConfig(config: OneDayConfig): Either[AppError, Unit] =
    val valid =
      config.dayStart.isBefore(config.dayEnd) &&
        config.maximumTaskHoursPerDay > 0 &&
        config.minimumTaskBlockMinutes > 0 &&
        config.maximumTaskBlockMinutes >=
          config.minimumTaskBlockMinutes &&
        config.breakAfterMinutes > 0 &&
        config.breakDurationMinutes >= 0 &&
        config.dailyReserveMinutes >= 0 &&
        config.periodReserveMinutes >= 0 &&
        config.deadlineReserveDays >= 0 &&
        config.maximumTaskHoursPerDay <= 24 &&
        config.maximumTaskHoursPerDay * 60 >=
          config.minimumTaskBlockMinutes

    Either.cond(
      valid,
      (),
      ConfigurationError("Invalid planning configuration")
    )

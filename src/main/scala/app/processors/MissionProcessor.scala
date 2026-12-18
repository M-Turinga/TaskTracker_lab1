package app.processors

import app.{AppError, MissionError}
import dto.ISchedulableMission

trait MissionProcessor:
  val possibleFlags: Set[String]

  protected def construct(map: Map[String, String]): Either[String, ISchedulableMission]

  // ЛР1: String-аргументы заменены на Map[String, String].
  def constructMission(
                         arguments: Map[String, String]
                       ): Either[AppError, ISchedulableMission] =
    construct(arguments).left.map(MissionError.apply)

  // ЛР1: ошибки создания заменены с String на AppError.
  def process(inputStr: String): Either[AppError, ISchedulableMission] = {
    ProcessUtils.process(
      inputStr,
      possibleFlags,
      arguments => construct(arguments).left.map(MissionError.apply)
    )
  }

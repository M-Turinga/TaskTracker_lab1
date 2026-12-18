package app

// ЛР1: строковые ошибки заменены на варианты AppError.
sealed trait AppError:
  def message: String

case class CommandError(message: String) extends AppError
case class AlreadyExistsError(entity: String, name: String) extends AppError:
  def message: String = s"$entity already exists: $name"
case class NotFoundError(entity: String, name: String) extends AppError:
  def message: String = s"$entity not found: $name"
case class InvalidDataError(message: String) extends AppError
case class MissionError(message: String) extends AppError
case class PlanningError(message: String) extends AppError
case class StorageError(message: String) extends AppError
case class ConfigurationError(message: String) extends AppError
case class ReportError(message: String) extends AppError

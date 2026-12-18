package app

import config.AppConfig
import io.circe.parser.parse

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import scala.util.Try

object StateStorage:
  // ЛР1: ошибки хранения заменены с String на StorageError.
  def save(state: AppState, path: String): Either[AppError, Unit] =
    Try {
      val file = Path.of(path)
      // ЛР1: проверка null заменена на Option.
      Option(file.getParent).foreach(parent => Files.createDirectories(parent))
      Files.writeString(
        file,
        StateJsonCodec.encode(state).spaces2,
        StandardCharsets.UTF_8
      )
      ()
    }.toEither.left.map(error => StorageError(s"Cannot save state: ${error.getMessage}"))

  def load(path: String, config: AppConfig): Either[AppError, AppState] =
    Try(Files.readString(Path.of(path), StandardCharsets.UTF_8))
      .toEither.left.map(error => StorageError(s"Cannot load state: ${error.getMessage}"))
      .flatMap { text =>
        parse(text)
          .left.map(error => StorageError(s"Invalid state JSON: ${error.getMessage}"))
          .flatMap { json =>
            StateJsonCodec.decode(json, config)
              .flatMap { state =>
                StateValidator.validate(state)
                  .map(_ => state)
      }
      }
      }

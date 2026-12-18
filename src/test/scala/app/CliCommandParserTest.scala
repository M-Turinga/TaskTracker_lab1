package app

import app.cli.{CliCommand, CliCommandParser, MissionCommandKind}
import app.processors.{BusyProcessor, MissionProcessor, RoutineProcessor, TaskProcessor}
import org.scalatest.funsuite.AnyFunSuite

import java.time.LocalDate
import scala.concurrent.duration.Duration

class CliCommandParserTest extends AnyFunSuite:

  private val processors: Map[MissionCommandKind, MissionProcessor] = Map(
    MissionCommandKind.Task -> new TaskProcessor,
    MissionCommandKind.Routine -> new RoutineProcessor,
    MissionCommandKind.Busy -> new BusyProcessor
  )

  test("parses task editing into a typed command"):
    val result = CliCommandParser.parse(
      "edit-task Study --dur 2h",
      processors
    )

    assert(result == Right(CliCommand.EditTaskDuration("Study", Duration(2, "hours"))))

  test("parses planning dates into a typed command"):
    val result = CliCommandParser.parse(
      "plan 2026-10-20 2026-10-25",
      processors
    )

    result match
      case Right(CliCommand.BuildPlan(period)) =>
        assert(period.startDate == LocalDate.parse("2026-10-20"))
        assert(period.endDate == LocalDate.parse("2026-10-25"))
      case _ =>
        fail("Expected a typed planning command")

  test("returns CommandError for an unknown command"):
    val result = CliCommandParser.parse("unknown", processors)

    assert(result.left.toOption.exists(_.isInstanceOf[CommandError]))

  test("returns CommandError for an invalid date"):
    val result = CliCommandParser.parse(
      "plan invalid 2026-10-25",
      processors
    )

    assert(result.left.toOption.exists(_.isInstanceOf[CommandError]))

  test("returns CommandError for an unknown mission flag"):
    val result = CliCommandParser.parse(
      "task --unknown value",
      processors
    )

    assert(result.left.toOption.exists(_.isInstanceOf[CommandError]))

  test("returns MissionError from a mission processor"):
    val result = processors(MissionCommandKind.Task).process(
      "-n Study -p normal -s 2026-10-20 --dur invalid"
    )

    assert(result.left.toOption.exists(_.isInstanceOf[MissionError]))

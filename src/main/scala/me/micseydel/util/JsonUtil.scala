package me.micseydel.util

import cats.data.NonEmptyList
import spray.json.{DefaultJsonProtocol, DeserializationException, JsArray, JsNull, JsNumber, JsString, JsValue, JsonFormat, RootJsonFormat, deserializationError, enrichAny}

import java.nio.file.Path
import java.time.format.DateTimeFormatter
import java.time.{DateTimeException, Instant, LocalDate, ZoneId, ZonedDateTime}

object JsonUtil {
  object CommonJsonProtocol extends DefaultJsonProtocol {
    implicit object LocalDateTypeJsonFormat extends RootJsonFormat[LocalDate] {
      def write(e: LocalDate): JsString = JsString(e.toString)

      def read(value: JsValue): LocalDate = value match {
        case JsString(s) => LocalDate.parse(s)
        case _ => throw DeserializationException(s"An ISO local date")
      }
    }
  }

  implicit object ZonedDateTimeJsonFormat extends RootJsonFormat[ZonedDateTime] {
    private val dateTimeFormatter: DateTimeFormatter = DateTimeFormatter.ofPattern("yyyy-MM-dd'T'HH:mm:ss.SSS")

    def write(obj: ZonedDateTime): JsValue = JsString(obj.format(DateTimeFormatter.ISO_ZONED_DATE_TIME))

    def read(value: JsValue): ZonedDateTime = value match {
      case JsString(s) =>
        try {
          try {
            ZonedDateTime.parse(s, DateTimeFormatter.ISO_ZONED_DATE_TIME)
          } catch {
            case _: java.time.format.DateTimeParseException =>
              try {
                ZonedDateTime.parse(s, dateTimeFormatter.withZone(ZoneId.systemDefault()))
              } catch {
                case _: java.time.format.DateTimeParseException =>
                  ZonedDateTime.parse(s)
              }
          }
        } catch {
          case e: Throwable => deserializationError(s"No format strings succeeded for $s", e)
        }
      case JsNumber(value) =>
        try {
          TimeUtil.pythonEpocheToZonedDateTime(value.longValue)
        } catch {
          case e: DateTimeException =>
            throw DeserializationException(s"Failed to extract ZonedDateTime from value $value", e)
        }
      case _ =>
        throw DeserializationException("Expected a string or epoch number")
    }
  }

  implicit object PathJsonFormat extends RootJsonFormat[Path] {
    def write(t: Path): JsString = JsString(t.toString)

    def read(value: JsValue): Path = value match {
      case JsString(s) => Path.of(s)
      case _ => throw DeserializationException("Expected a string")
    }
  }

  object OptionalJsonFormat {
    def apply[Item](itemFormat: JsonFormat[Item]): JsonFormat[Option[Item]] = new JsonFormat[Option[Item]] {

      override def write(optionItem: Option[Item]): JsValue = optionItem match {
        case Some(item) => itemFormat.write(item)
        case None => JsNull
      }

      override def read(json: JsValue): Option[Item] = json match {
        case JsNull => None
        case other => Some(itemFormat.read(other))
      }
    }
  }

  def nonEmptyListJsonFormat[T]()(implicit listJsonFormat: JsonFormat[List[T]], jsonFormat: JsonFormat[T]): JsonFormat[NonEmptyList[T]] = new JsonFormat[NonEmptyList[T]] {
    def write(m: NonEmptyList[T]): JsValue = {
      JsArray(m.toList.toVector.map(_.toJson))
    }

    def read(value: JsValue): NonEmptyList[T] = {
      value.convertTo[List[T]] match {
        case head :: tail => NonEmptyList(head, tail)
        case Nil => throw DeserializationException("list was empty")
      }
    }
  }
}

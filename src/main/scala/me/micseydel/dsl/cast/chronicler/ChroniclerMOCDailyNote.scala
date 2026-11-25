package me.micseydel.dsl.cast.chronicler

import me.micseydel.actor.notifications.NotificationCenterManager
import me.micseydel.actor.notifications.NotificationCenterManager.{Notification, NotificationId}
import me.micseydel.dsl.Tinker.Ability
import me.micseydel.dsl.cast.chronicler.ChroniclerMOC.{NoteState, TranscribedMobileNoteEntry}
import me.micseydel.dsl.tinkerer.NoteMakingTinkerer
import me.micseydel.dsl.{Operator, Tinker, TinkerColor, TinkerContext}
import me.micseydel.vault.NoteId
import me.micseydel.vault.persistence.NoteRef
import org.joda.time.Days
import org.slf4j.Logger

import java.time.format.DateTimeFormatter
import java.time.temporal.ChronoUnit
import java.time.{LocalDate, ZonedDateTime}
import scala.util.{Failure, Success}

object ChroniclerMOCDailyNote {
  sealed trait Message {
    def time: ZonedDateTime
  }

  case class ReceiveMidnight(time: ZonedDateTime) extends Message

  sealed trait MarkdownMutatingMessage extends Message

  case class AddNote(noteEntry: TranscribedMobileNoteEntry) extends MarkdownMutatingMessage {
    override def time: ZonedDateTime = noteEntry.time
  }

  case class ListenerAcknowledgement(noteRef: NoteId, forDay: LocalDate, timeOfAck: ZonedDateTime, details: String, setState: Option[NoteState]) extends MarkdownMutatingMessage {
    override def time: ZonedDateTime = timeOfAck
  }

  // behavior

  def apply(forDate: LocalDate)(implicit Tinker: Tinker): Ability[Message] = {
    val noteName = s"$BaseNoteName (${forDate.format(DateTimeFormatter.ISO_LOCAL_DATE)})"
    NoteMakingTinkerer(noteName, TinkerColor.random(), "👨‍💻") { (context, noteRef) =>
      implicit val tc: TinkerContext[?] = context

      context.system.operator !! Operator.SubscribeMidnight(context.messageAdapter(ReceiveMidnight))

      context.actorContext.log.info(s"Starting daily transcriptions note for $forDate")
      behavior(forDate, noteRef)
    }
  }

  private def behavior(forDate: LocalDate, noteRef: NoteRef)(implicit Tinker: Tinker): Ability[Message] =
    Tinker.receive { (context, message) =>
      implicit val tc: TinkerContext[?] = context
      implicit val l: Logger = context.actorContext.log
      l.info(s"Received PostInitMessage of type ${message.getClass.getCanonicalName}")

      message match {
        case message: MarkdownMutatingMessage =>
          (noteRef.readMarkdownSafer() match {
            case NoteRef.Contents(Success(markdown)) =>
              val latestMarkdown = ChroniclerMOCDailyMarkdown.updatedMarkdown(forDate, markdown, message)
              Success(latestMarkdown)
            case NoteRef.Contents(f@Failure(exception)) => f
            case NoteRef.FileDoesNotExist =>
              Success(ChroniclerMOCDailyMarkdown.updatedMarkdown(forDate, "", message))
          }).flatMap(noteRef.setMarkdown)

          Tinker.steadily

        case ReceiveMidnight(midnight) =>
          val daysBetween = ChronoUnit.DAYS.between(forDate, midnight.toLocalDate)

          daysBetween match {
            case 0 =>
              context.actorContext.log.info(s"[CANARY]  ignoring same-day midnight $midnight for $forDate")
            case 1 =>
              val notesWithoutAck = noteRef.readMarkdownSafer() match {
                case NoteRef.FileDoesNotExist =>
                  context.actorContext.log.warn(s"[CANARY] No transcriptions for $forDate?")
                  false
                case NoteRef.Contents(s) =>
                  s match {
                    case Failure(exception) =>
                      context.actorContext.log.warn(s"[CANARY] Unexpected failure for $forDate", exception)
                      false
                    case Success(markdown) =>
                      // FIXME: this should look at the section and verify that the contents contains at least one entry that hasn't already been manually resolved
                      val hasNotesWithoutAck = markdown.contains("# Notes without acknowledgements")
                      context.actorContext.log.info(s"[CANARY] markdown of length ${markdown.length} hasNotesWithoutAck=$hasNotesWithoutAck for midnight $midnight")
                      hasNotesWithoutAck
                  }
              }

              if (notesWithoutAck) {
                val formatter = DateTimeFormatter.ofPattern("yyyyMMdd")
                val id = formatter.format(midnight)
                val notificationId = s"withoutack-$id"
                context.actorContext.log.info(s"[CANARY] creating notification $notificationId for midnight $midnight")
                val notification = Notification(midnight, s"- [[Transcribed mobile notes (${midnight.minusDays(1).toLocalDate})#Notes without acknowledgements]]", None, NotificationId(notificationId), Nil)
                context.system.notifier !! NotificationCenterManager.NewNotification(notification)
              } else {
                context.actorContext.log.info(s"[CANARY] no notes without ack, so not sending any notification")
              }
            case other =>
              context.actorContext.log.info(s"[CANARY] ignoring midnight $midnight for day $forDate ($other)")
          }

          Tinker.steadily
      }
    }

  // model

  sealed trait DataPointState {
    def prefix: String
  }

  case object Todo extends DataPointState {
    override def prefix: String = "[ ] "
  }

  case object Completed extends DataPointState {
    override def prefix: String = "[x] "
  }

  case object StruckThrough extends DataPointState {
    override def prefix: String = "~~"
  }

  // constants

  private val BaseNoteName = "Transcribed mobile notes"
}

package me.micseydel.actor.google

import akka.actor.typed.scaladsl.Behaviors
import cats.data.Validated.{Invalid, Valid}
import cats.data.ValidatedNel
import cats.implicits.catsSyntaxValidatedId
import com.google.api.client.auth.oauth2.{Credential, TokenResponseException}
import com.google.api.client.googleapis.javanet.GoogleNetHttpTransport
import com.google.api.client.json.gson.GsonFactory
import com.google.api.services.gmail.Gmail
import com.google.api.services.gmail.model.{Message, MessagePart, ModifyMessageRequest}
import me.micseydel.Common
import me.micseydel.actor.FolderWatcherActor.Ping
import me.micseydel.actor.google.GmailActor.Email
import me.micseydel.actor.google.GoogleAuthManager.GoogleApplicationName
import me.micseydel.actor.google.TinkerGmailService.{InboxLabel, UnreadLabel}
import me.micseydel.actor.notifications.NotificationCenterManager.{NewNotification, Notification, NotificationId}
import me.micseydel.dsl.*
import me.micseydel.dsl.Tinker.Ability
import me.micseydel.dsl.cast.TimeKeeper
import me.micseydel.dsl.tinkerer.AttentiveNoteMakingTinkerer
import me.micseydel.vault.Note
import me.micseydel.vault.persistence.NoteRef
import org.slf4j.Logger

import java.time.format.{DateTimeFormatter, DateTimeParseException}
import java.time.{ZoneId, ZonedDateTime}
import java.util
import java.util.Base64
import scala.concurrent.duration.*
import scala.concurrent.{ExecutionContextExecutor, Future}
import scala.jdk.CollectionConverters.*
import scala.util.{Failure, Success, Try}

object GmailActor {
  sealed trait Message

  case class Subscribe(subscriber: SpiritRef[Seq[Email]]) extends Message

  // FIXME: NEEDS TESTING
  case class ArchiveEmail(userId: String, messageId: String) extends Message

  private case object HeartBeat extends Message

  private case class ReceiveInbox(emails: Try[Seq[Email]]) extends Message

  final case class ReceivePing(ping: Ping) extends Message

  //

  private val formatterUnderTest = DateTimeFormatter.ofPattern("EEE,  d MMM yyyy HH:mm:ss Z")

  // FIXME: move this value class to somewhere shared
  class Hyperlink(val hyperlink: String) extends AnyVal {
    override def toString: String = hyperlink
  }

  case class Email(sender: String, subject: String, body: String, sentAt: String, groupedHeaders: Map[String, List[String]], maybeThreadId: Option[String]) {
    private def tryToGetWestCoastTime: Try[ZonedDateTime] =
      Try(ZonedDateTime.parse(sentAt))
        .map(_.withZoneSameInstant(ZoneId.of("America/Los_Angeles")))

    def maybeGmailHyperlink: Option[Hyperlink] =
      maybeThreadId.map(threadId => new Hyperlink(s"https://mail.google.com/mail/u/0/#inbox/$threadId"))

    def getTimeHacky: Try[ZonedDateTime] = {
      val formatter = DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss Z")
      Try(ZonedDateTime.parse(sentAt.replace("PDT", "-0700").replace("PST", "-0800"), formatter)).recoverWith {
        case _: DateTimeParseException =>
          tryToGetWestCoastTime
      }.recoverWith {
        case _: DateTimeParseException =>
          Try {

            ZonedDateTime.parse(sentAt, formatterUnderTest)
          }
      }
    }
  }

  val NoteName = "Gmail Configuration"
  val AuthExpiredNotificationId: NotificationId = NotificationId("goog-auth-expired")

  def apply(credential: Credential)(implicit Tinker: Tinker): Ability[Message] = AttentiveNoteMakingTinkerer[Message, ReceivePing](NoteName, TinkerColor.random(), "💌", ReceivePing, Some("_actor_notes")) { case (context, noteRef) =>
    implicit val tc: TinkerContext[_] = context
    implicit val nr: NoteRef = noteRef
    implicit val timeKeeper: SpiritRef[TimeKeeper.Message] = context.castTimeKeeper()

    context.system.operator !! Operator.RegisterGmail(context.self)

    noteRef.getDocument() match {
      case Valid(Document(pollingMinutes, _)) =>
        context.actorContext.log.info("Starting gmail service")
        implicit val gmailService: Gmail = TinkerGmailService.createGmailService(credential)
        context.actorContext.log.info("Started gmail service")

        timeKeeper !! TimeKeeper.RemindMeEvery(pollingMinutes.minutes, context.self, HeartBeat, Some(this))

        implicit val requestGmailAsync: () => Unit = () => {
          implicit val ec: ExecutionContextExecutor = context.system.httpExecutionContext
          implicit val l: Logger = context.actorContext.log
          context.pipeToSelf(
            TinkerGmailService.fetchEmails(gmailService).recoverWith {
              case e: TokenResponseException =>
                val msg = "Gmail has stopped updating due to (most likely) an expired token"
                val notification = Notification(ZonedDateTime.now(), msg, None, AuthExpiredNotificationId, Nil)
                context.system.notifier !! NewNotification(notification)
                Future.failed(e)
            }
          )(ReceiveInbox)
        }

        active(Set.empty)

      case Invalid(e) =>
        context.actorContext.log.warn(s"Failed to start ${noteRef.noteId}: $e")
        Tinker.ignore
    }
  }

  private def active(subscribers: Set[SpiritRef[Seq[Email]]])(implicit Tinker: Tinker, gmailService: Gmail, requestGmailAsync: () => Unit, noteRef: NoteRef, timeKeeper: SpiritRef[TimeKeeper.Message]): Ability[Message] = Tinker.receive { (context, message) =>
    implicit val tc: TinkerContext[_] = context

    message match {
      case Subscribe(subscriber) =>
        context.actorContext.log.info("New subscriber added: {}", subscriber)
        active(subscribers + subscriber)

      case ReceivePing(_) =>
        noteRef.getDocument() match {
          case Valid(Document(pollingInterval, checkboxIsChecked)) =>
            if (checkboxIsChecked) {
              context.actorContext.log.info("Note check box was check, requesting email async now")
              requestGmailAsync()
              noteRef.setMarkdown("- [ ] Refresh now\n")
              // reset the timer
              timeKeeper !! TimeKeeper.RemindMeEvery(pollingInterval.minutes, context.self, HeartBeat, Some(this))
            } else {
              context.actorContext.log.debug("ignoring note ping")
            }

          case Invalid(e) =>
            context.actorContext.log.error(s"Something(s) went wrong reading ${noteRef.noteId}: $e")
        }

        Tinker.steadily

      case HeartBeat =>
        context.actorContext.log.info(s"Heart beat, fetching emails async")
        requestGmailAsync()
        Behaviors.same

      case ReceiveInbox(maybeEmails) =>
        maybeEmails match {
          case Failure(exception: com.google.api.client.auth.oauth2.TokenResponseException) =>
            (exception.getDetails.getError, exception.getDetails.getErrorDescription) match {
              case ("invalid_grant", "Token has been expired or revoked.") =>
                if (context.actorContext.log.isDebugEnabled) {
                  context.actorContext.log.warn("Failed to fetch Gmail - token needs refresh", exception)
                } else {
                  context.actorContext.log.warn("Failed to fetch Gmail - token needs refresh")
                }
              case (err, descr) =>
                context.actorContext.log.error(s"Failed to fetch Gmail ($err, $descr)", exception)
            }
          case Failure(exception) => context.actorContext.log.error("Failed to fetch Gmail", exception)
          case Success(newEmails: Seq[Email]) =>
            context.actorContext.log.info(s"Fetched ${newEmails.size} emails; sending to ${subscribers.size} subscribers $subscribers")
            subscribers.foreach(_ !! newEmails.sortBy(_.sentAt))
        }

        Behaviors.same

      case ArchiveEmail(userId, messageId) =>
        val modifyMessageRequest = new ModifyMessageRequest().setRemoveLabelIds(List(UnreadLabel, InboxLabel).asJava)
        gmailService
          .users()
          .messages()
          .modify(userId, messageId, modifyMessageRequest)
          .execute()
        // FIXME: response?

        Tinker.steadily
    }
  }

  //

  private[google] case class Document(pollingMinutes: Int, checkboxIsChecked: Boolean)

  private[google] implicit class RichNoteRef(val noteRef: NoteRef) extends AnyVal {
    def getDocument(): ValidatedNel[String, Document] = {
      noteRef.read() match {
        case Failure(exception) => throw exception
        case Success(note@Note(markdown, _)) =>
          note.yamlFrontMatter match {
            case Failure(exception: org.yaml.snakeyaml.scanner.ScannerException) =>
              s"YAML parsing failure ${Common.getStackTraceString(exception)}".invalidNel
            case Failure(exception) =>
              throw exception
            case Success(map) =>
              val validatedPollingMinutes = map.get("polling_minutes") match {
                case Some(value: Int) =>
                  value.validNel
                case other => s"Expected a string for key polling_minutes but found: $other".invalidNel
              }

              validatedPollingMinutes.andThen { pollingMinutes =>
                Document(
                  pollingMinutes,
                  markdown.startsWith("- [x] ")
                ).validNel
              }
          }
      }
    }
  }
}

case class GmailConfig(credentialsPath: String, tokensPath: String)

private object TinkerGmailService {
  private[google] val MaxResults = 30 // FIXME: DELETE
  private[google] val MaxThreadResults = 30
  private[google] val MaxMessageResults = 30

  val InboxLabel = "INBOX"
  val UnreadLabel = "UNREAD"

  val gsonFactory: GsonFactory = GsonFactory.getDefaultInstance

  def createGmailService(credential: Credential): Gmail = {
    new Gmail.Builder(GoogleNetHttpTransport.newTrustedTransport(), gsonFactory, credential)
      .setApplicationName(GoogleApplicationName)
      .build()
  }

  def fetchEmails(gmailService: Gmail)(implicit executionContextExecutor: ExecutionContextExecutor, log: Logger): Future[Seq[Email]] = (Future {
    val messages: List[com.google.api.services.gmail.model.Message] = {
      val rawMessages: util.List[Message] = gmailService.users().messages().list("me")
        // FIXME
        .setLabelIds(List(InboxLabel).asJava)
        .setQ("is:unread")
        .setMaxResults(MaxResults).execute().getMessages

      Option(rawMessages).map(_.asScala.toList).getOrElse(Nil)
    }

    messages.flatMap { msg =>
      Try {
        // FIXME: should these be Futures?
        val fullMessage: Message = gmailService.users().messages().get("me", msg.getId).execute()
        val payload: MessagePart = fullMessage.getPayload
        val headers = payload.getHeaders.asScala

        // FIXME: https://github.com/micseydel/tinker-casting/issues/21 verify sender
        val sender = headers.find(_.getName == "From").map(_.getValue).getOrElse("Unknown")
        val subject = headers.find(_.getName == "Subject").map(_.getValue).getOrElse("No Subject")

        val parts = payload.getParts
        val body = if (parts != null) Util.extractPlainText(parts)
        else Option(payload.getBody).map(body => {
          Option(body.decodeData()).map(_.map(_.toChar).mkString).getOrElse("")
        }).getOrElse("(No Content)")

        val time = Util.getSentTimeFromHeaders(payload)

        val groupedHeaders = headers.groupBy(_.getName).map { case (k, v) => k -> v.map(_.getValue).toList }

        Email(sender, subject, body, time, groupedHeaders, Some(msg.getThreadId))
      } match {
        case Failure(exception) =>
          log.warn(s"Failed to fetch ${msg.getId}", exception)
          None
        case Success(value) => Some(value)
      }
    }
  }).recoverWith {
    case e: com.google.api.client.auth.oauth2.TokenResponseException =>
      if (e.getDetails.getError == "invalid_grant" && e.getDetails.getErrorDescription == "Token has been expired or revoked") {
        Future.failed(new RuntimeException(s"This happens once a week, delete the file: .gmail_tokens.json/StoredCredential"))
      } else {
        Future.failed(e)
      }
  }
}

class LocalGmailDatabaseService {
  def upsertThreads = ???
  def saveEmails = ???
}

private object Util {
  def extractPlainText(parts: java.util.List[MessagePart]): String = {
    parts.asScala.collectFirst {
      case part if part.getMimeType == "text/plain" =>
        val body = part.getBody
        val data = body.getData
        if (data == null) {
          throw new RuntimeException(s"Part with text/plan had body data null! part ID = ${part.getPartId}")
        }
        new String(Base64.getUrlDecoder.decode(data))
    }.getOrElse("[No plain text content found]")
  }

  def getSentTimeFromHeaders(payload: MessagePart): String = {
    val headers = payload.getHeaders.asScala

    headers.find(_.getName.equalsIgnoreCase("Date"))
      .map { header =>
        val raw = header.getValue
        val cleanedDate = raw.replaceAll("\\s*\\(.*\\)", "") // Remove (PDT), (UTC), etc.
        Try(ZonedDateTime.parse(cleanedDate, DateTimeFormatter.RFC_1123_DATE_TIME)) match {
          case Failure(exception: DateTimeParseException) =>
            // FIXME: log!
            raw
          case Failure(exception) =>
            throw exception
          case Success(date) => date.toString
        }
      }
      .getOrElse(ZonedDateTime.now(ZoneId.systemDefault()))
      .toString
  }
}

//private object Experimentation {
//  def fetchThreads(gmailService: Gmail)(implicit executionContextExecutor: ExecutionContextExecutor, log: Logger): Future[Seq[Email]] = Future {
//    val unreadThreadsRequest: Gmail#Users#Threads#List = gmailService.users().threads().list("me")
//      .setLabelIds(List("INBOX").asJava)
//      .setQ("is:unread")
//      .setMaxResults(MaxThreadResults)
//
//    val response: ListThreadsResponse = unreadThreadsRequest.execute()
//
//    val factory = GsonFactory.getDefaultInstance
//    // Get the threads from the response
//    val threads: mutable.Buffer[model.Thread] = response.getThreads.asScala
//    val t: mutable.Seq[String] = threads.map((thread: model.Thread) => factory.toString(thread))
//    val t2: mutable.Seq[model.Thread] = t.map(jsthread => factory.fromString(jsthread, classOf[model.Thread]))
//    val threadIds: mutable.Seq[String] = threads.map(_.getId)
//    val msgIdsByThread: mutable.Seq[(String, String)] = threads.flatMap(thread =>
//      thread.getMessages.asScala.map(thread.getId -> _.getId)
//    )
//    val msgIdsByThreadId: Map[String, List[String]] = msgIdsByThread
//      .groupBy(_._1)
//      .view
//      .mapValues(_.map(_._2).toList)
//      .toMap
//    //      .map { case (k, vs) =>
//    //      k -> vs.map(_._2).toList
//    //    }
//    val msgIds: mutable.Seq[String] = threads.flatMap(_.getMessages.asScala.map(_.getId))
//    // FIXME cache! both thread and message objects... in folders?
//
//    ???
//  }
//}

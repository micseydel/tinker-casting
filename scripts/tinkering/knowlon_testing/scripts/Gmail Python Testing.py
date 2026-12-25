import base64
import json
import datetime
import time
import logging
from typing import Any, Generator

import googleapiclient
from google.oauth2.credentials import Credentials
from googleapiclient.discovery import build

from knowlons import Knowlon, KnowlonContext, events

TOPIC = "google_auth"


def initializer(context: KnowlonContext, service: googleapiclient.discovery.Resource | None = None) -> Knowlon:
    context.subscribe_to_mqtt_topic(TOPIC)
    logging.info(f"subscribed to topic {TOPIC}")
    logging.getLogger('googleapicliet.discovery_cache').setLevel(logging.ERROR)
    return behavior(service)


def behavior(service: googleapiclient.discovery.Resource | None = None) -> Knowlon:
    def knowlon(context: KnowlonContext, event: events.Event):
        # noinspection PyInconsistentReturns
        if isinstance(event, events.IncomingMqttMessage):
            if event.message.topic == TOPIC:
                if service is not None:
                    service_to_use = service
                else:
                    logging.warning("replacing service")
                    service_to_use = build_gmail_service_from_token(event.message.payload.decode())
                # append_query_results_to_note(context.my_note, service_to_use)
                return behavior(service_to_use)
            else:
                logging.warning(f"wat {event.message.topic}")
        elif isinstance(event, events.NoteEvent):
            note = context.my_note.note_if_markdown_starts_with_pressed_button()
            if note is not None:
                properties, markdown = note
                if service is not None:
                    append_query_results_to_note(context.my_note, service, properties)
                else:
                    logging.warning("service was not initialized")
                time.sleep(0.5)
                context.my_note.reset_button_at_start_of_markdown()
        elif isinstance(event, events.Message):
            if service is None:
                logging.info("Ignoring a message, no service initialized")
                return

            if isinstance(event.message, tuple) and event.message:
                if event.message[0] == "REQUEST":
                    _, reply_to, q, labelIds, maxResults = event.message
                    emails = list(fetch_emails(service, q, labelIds, maxResults))
                    context.send_message(reply_to, emails)
                elif event.message[0] == "QUERY_FOR_IDS":
                    _, reply_to, q, labelIds, maxResults = event.message
                    email_stubs = list(do_query(service, q, labelIds, maxResults))
                    logging.info(f"Got a QUERY_FOR_IDS, replying to {reply_to} {len(email_stubs)} results")
                    context.send_message(reply_to, ("QUERY_RESULT", email_stubs))
                elif event.message[0] == "FETCH_BY_IDS":
                    _, reply_to, ids = event.message
                    emails = [fetch_email(service, id) for id in ids]
                    logging.info(f"Got a FETCH_BY_IDS, replying to {reply_to} {len(emails)} results")
                    context.send_message(reply_to, ("FETCH_RESULT", emails))
                else:
                    logging.warning(f"expected message type {{REQUEST, QUERY_RESULT, FETCH_BY_IDS}} but got {event.message[0]}")
            else:
                logging.warning(f"unknown message format - expected a non-empty tuple but got {type(event.message)}")
        elif isinstance(event, events.Hotreload):
            event.stored_state = {"service": service}
        else:
            logging.info(f"ignoring {event}")

        return None  # FIXME: to silence the IDE

    # logging.info(f"created closure with service={service}")
    return knowlon

###


def append_query_results_to_note(my_note, service, properties=None):
    if properties is None:
        properties, markdown = my_note.get_note()

    q = properties.get("q", None)
    labelIds = properties.get("labelIds", [])
    maxResults = properties.get("maxResults", 10)

    my_note.append('\n'.join(emails_to_strings(service, q, labelIds, maxResults)))


def build_gmail_service_from_token(token_json_str: str) -> googleapiclient.discovery.Resource:
    token_data = json.loads(token_json_str)

    creds = Credentials(
        token=token_data["access_token"],
        refresh_token=token_data.get("refresh_token"),
        token_uri="https://oauth2.googleapis.com/token",
        client_id=token_data.get("client_id"),
        client_secret=token_data.get("client_secret"),
    )

    if "expiry_millis" in token_data and token_data["expiry_millis"]:
        # FIXME: how to fix deprecation without making downstream google `TypeError: can't compare offset-naive and offset-aware datetimes`?
        creds.expiry = datetime.datetime.utcfromtimestamp(
            token_data["expiry_millis"] / 1000
        )

    service = build("gmail", "v1", credentials=creds)
    return service


def do_query(service, q, labelIds, maxResults) -> list[dict[str, str]]:
    results: googleapiclient.discovery.Resource = (
        # FIXME sucky types
        service.users()
        .messages()
        .list(
            userId="me",
            labelIds=labelIds,
            q=q,
            maxResults=maxResults,
        )
        .execute()
    )
    # just contains a dict of {id, thread_id}
    return results.get("messages", [])


def fetch_email(service, id):
    return (service.users()
            .messages()
            .get(userId="me", id=id)
            .execute())


def fetch_emails(service, q, labelIds, maxResults):
    messages = do_query(service, q, labelIds, maxResults)
    for msg_stub in messages:
        yield fetch_email(service, msg_stub["id"])


def emails_to_strings(service: googleapiclient.discovery.Resource, q, labelIds, maxResults) -> Generator[str, Any, None]:
    for full_message in fetch_emails(service, q, labelIds, maxResults):
        payload: dict = full_message.get("payload", {})
        headers: list = payload.get("headers", [])
        
        subject = next(
            (h["value"] for h in headers if h["name"].lower() == "subject"),
            "(no subject)",
        )
        logging.info(f"Message ID: {full_message['id']}, Subject: {subject}")

        # try:
        #     body = extract_plain_text(payload["parts"])  # FIXME: what when 0 parts?
        #     yield f"Subject: {subject}\n{body}\n\n"
        # except UnicodeDecodeError:
        #     yield f"```json\n{json.dumps(full_message, indent=4)}\n```\n"
        yield f"```json\n{json.dumps(full_message, indent=4)}\n```\n"


def extract_plain_text(parts):
    for part in parts:
        if part.get("mimeType") == "text/plain":
            # FIXME: better error handling, check for header with potentially non-UTF8 content type - library?
            data = part["body"]["data"]
            body = base64.urlsafe_b64decode(data)
            return body.decode()


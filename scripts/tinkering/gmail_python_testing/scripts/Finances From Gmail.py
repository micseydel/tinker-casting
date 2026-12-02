import json
import logging
import os
import re
import time
from collections import defaultdict

from knowlons import Knowlon, KnowlonContext, events

AFTER = "2026-01-01"
PAT = re.compile(r"You made a \$(.+) transaction with (.+)")


def initializer(context: KnowlonContext, state=None) -> Knowlon:
    return behavior(state or {})


def behavior(state: dict) -> Knowlon:
    def knowlon(context: KnowlonContext, event: events.Event):
        if isinstance(event, events.Hotreload):
            event.stored_state = state
        elif isinstance(event, events.NoteEvent):
            note = context.my_note.note_if_markdown_starts_with_pressed_button()
            if note is not None:
                properties, markdown = note

                to_query = properties.get("to_query", None)
                if not to_query or not isinstance(to_query, list):
                    logging.warning("to_query in yaml did not contain a non-empty list")
                    return

                for p in to_query:
                    q = f"chase {p} after:{AFTER}"
                    request = ("QUERY_FOR_IDS", context.my_note.note_name, q, [], None)
                    logging.info(f"Requesting QUERY_FOR_IDS for {p}")
                    context.send_message("Gmail Python Testing", request)

                time.sleep(0.5)
                context.my_note.reset_button_at_start_of_markdown()
        elif isinstance(event, events.Message):
            if event.message and isinstance(event.message, tuple):
                cache_dir = os.path.join(context.system.vault_path, "json", context.my_note.note_name, "cached_emails")
                if event.message[0] == "QUERY_RESULT":
                    _, email_stubs = event.message
                    emails_to_fetch = filter_by_not_in_cache(cache_dir, [e["id"] for e in email_stubs])
                    if emails_to_fetch:
                        logging.info(f"Received QUERY_RESULT, making a request")
                        request = ("FETCH_BY_IDS", context.my_note.note_name, emails_to_fetch)
                        context.send_message("Gmail Python Testing", request)
                    else:
                        logging.warning(f"Received QUERY_RESULT but everything is cached")
                elif event.message[0] == "FETCH_RESULT":
                    emails = event.message[1]
                    expected_sender = context.my_note.get_note()[0]["expected_sender"]
                    logging.info(f"Received {len(emails)} emails")
                    for email in emails:
                        if passes_dkim(expected_sender, email):
                            save_to_cache(cache_dir, email)

                    cost_by_provider = defaultdict(float)
                    for provider, cost in read_whole_cache(cache_dir):
                        cost_by_provider[provider] += cost

                    result_as_json = json.dumps(cost_by_provider)
                    context.my_note.append(f"""```json\n{result_as_json}\n```\n""")

                else:
                    logging.warning(f"Unknown message type {event.message[0]} (expected QUERY_RESULT or FETCH_RESULT)")
            else:
                logging.warning(f"expected a tuple but got {tuple(event.message)}")

    return knowlon


#


def filter_by_not_in_cache(cache_dir: str, ids: list[str]) -> list[str]:
    cached_ids = set(os.listdir(cache_dir))
    return [id for id in ids if id not in cached_ids]


def passes_dkim(expected_sender, email: dict) -> bool:
    id = email["id"]
    payload: dict = email.get("payload", {})
    headers: list = payload.get("headers", [])

    pass_from = False
    pass_auth = False
    for header in headers:
        if header["name"] == "From":
            if header["value"] == expected_sender:
                pass_from = True
            else:
                logging.info(f"From was {header['value']}, expected {expected_sender}")
                return False
        if header["name"] == "Authentication-Results":
            value = header["value"]
            if "dkim=pass" not in value or "dmarc=pass" not in value:
                logging.warning(f"Authentication-Results header failure for id {id}: {value}")
                return False
            pass_auth = True

    success = pass_from and pass_auth
    if success:
        return True
    else:
        warnings = []
        if not pass_auth:
            warnings.append("No `Authentication-Results` in headers")
        if not pass_from:
            warnings.append("No `From` in headers")
        logging.warning(f"dkim check failed with warnings {warnings} for headers {headers}")
        return False


def save_to_cache(cache_dir: str, email: dict) -> None:
    # overwrites if there's an older version
    with open(os.path.join(cache_dir, f"{email['id']}.json"), "w") as f:
        json.dump(email, f)


def read_whole_cache(cache_dir: str):
    for cached_file in os.listdir(cache_dir):
        with open(os.path.join(cache_dir, cached_file), "r") as f:
            email = json.load(f)

        headers = email.get("payload", {}).get("headers", [])
        subject = next(
            (h["value"] for h in headers if h["name"].lower() == "subject"),
            "(no subject)"
        )

        result = PAT.findall(subject)
        if len(result) == 1:
            cost, provider = result[0]
            yield provider, float(cost.replace(",", ""))
        else:
            logging.warning(f"failure for {cached_file}, subject={subject}")

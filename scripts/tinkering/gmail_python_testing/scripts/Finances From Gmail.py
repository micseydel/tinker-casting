import json
import logging
import os
import re
import time
from collections import defaultdict
from datetime import datetime, timezone
from typing import NamedTuple, Any, Generator

from knowlons import Knowlon, KnowlonContext, events
from knowlons.knowledgemanagement import obsidian_charts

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

                cache_dir = os.path.join(context.vault_path, "json", context.my_note.note_name, "cached_emails")

                providers = set(properties.get("providers", []))

                transactions = []
                for transaction in read_whole_cache(cache_dir):
                    if transaction.provider not in providers:
                        transactions.append(transaction)

                graphs = f"""# Graph\n\n{graph_by_monthly("Transactions", transactions)}\n"""

                context.my_note.append(graphs)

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
                    for transaction in read_whole_cache(cache_dir):
                        cost_by_provider[transaction.provider] += transaction.cost

                    result_as_json = json.dumps(cost_by_provider, indent=4)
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


class TransactionEmail(NamedTuple):
    provider: str
    cost: float
    internal_date: datetime


def read_whole_cache(cache_dir: str) -> Generator[TransactionEmail, Any, None]:
    for cached_file in os.listdir(cache_dir):
        with open(os.path.join(cache_dir, cached_file), "r") as f:
            email = json.load(f)

        headers = email.get("payload", {}).get("headers", [])
        subject = next(
            (h["value"] for h in headers if h["name"].lower() == "subject"),
            "(no subject)"
        )

        internal_date = datetime.fromtimestamp(int(email["internalDate"])/1000, timezone.utc).astimezone()

        result = PAT.findall(subject)
        if len(result) == 1:
            cost, provider = result[0]
            yield TransactionEmail(provider, float(cost.replace(",", "")), internal_date)
        else:
            logging.warning(f"failure for {cached_file}, subject={subject}")


def graph_by_monthly(title, transactions: list[TransactionEmail]):
    by_month: defaultdict[int, int] = defaultdict(int)
    for transaction in transactions:
        by_month[transaction.internal_date.month] += transaction.cost

    items = sorted(by_month.items())
    labels = [str(month) for month, cost in items]
    data = [cost for month, cost in items]

    return obsidian_charts.simple_chart(labels, title, data)

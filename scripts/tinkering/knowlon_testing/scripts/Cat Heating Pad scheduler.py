import logging
import requests
import json

from knowlons import Knowlon, KnowlonContext, events

DEFAULT_MINUTES = 2  #5


def initializer(context: KnowlonContext) -> Knowlon:
    properties, markdown = context.my_note.get_note()

    url, mac, interval_minutes, is_on = get_from_properties(properties)

    logging.info(f"Setting timer for {interval_minutes} minutes; would have set the plug to {'on' if is_on else 'off'}")
    set_wyze_plug(url, mac, is_on)

    context.set_timer(
        interval_minutes * 60,
        key=f"{context.my_note.note_name}/TIMER",  # there's just one timer
        payload=None
    )
    return behavior(is_on)


def behavior(perviously_set_is_on):
    def knowlon(context: KnowlonContext, event: events.Event):
        if isinstance(event, events.TimerUp):
            properties, markdown = context.my_note.get_note()
            url, mac, interval_minutes, _ = get_from_properties(properties)
            is_on = not perviously_set_is_on
            set_wyze_plug(url, mac, is_on)
            logging.info(f"Timer called, resetting for another {interval_minutes} minutes; would have set is_on={is_on}")
            context.set_timer(
                interval_minutes * 60,
                key=f"{context.my_note.note_name}/TIMER",  # there's just one timer
                payload=None
            )
            return behavior(is_on)
        elif isinstance(event, events.NoteEvent):
            properties, markdown = context.my_note.get_note()
            url, mac, interval_minutes, is_on = get_from_properties(properties)
            set_wyze_plug(url, mac, is_on)

            logging.info(f"Hot reload detected, resetting timer for {interval_minutes} minutes from now; would have set is_on={is_on}")
            context.set_timer(
                interval_minutes * 60,
                key=f"{context.my_note.note_name}/TIMER",  # there's just one timer
                payload=None
            )

    return knowlon


def set_wyze_plug(url, device_mac: str, is_on: bool) -> None:
    data = {"device_mac": device_mac, "is_on": is_on}
    headers = {"Content-Type": "application/json"}

    try:
        response = requests.post(url, headers=headers, data=json.dumps(data))
        response.raise_for_status()
        logging.info(f"Wyze plug {device_mac} turned {'on' if is_on else 'off'} successfully")
    except requests.exceptions.RequestException as e:
        logging.exception(f"Failed to set Wyze plug {device_mac} to {'on' if is_on else 'off'}")


def get_from_properties(properties) -> tuple[str, str, int, bool]:
    url = properties.get("url")
    mac = properties.get("mac")
    interval_minutes = properties.get("interval_minutes", DEFAULT_MINUTES)
    is_on = properties.get("startup_is_on", False)

    return url, mac, interval_minutes, is_on

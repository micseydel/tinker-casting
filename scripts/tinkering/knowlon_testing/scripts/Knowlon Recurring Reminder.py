import datetime
import logging
import time
import zoneinfo

from knowlons import Knowlon, KnowlonContext, events
from knowlons.util import UnexpectedFrontmatter


def initializer(context: KnowlonContext) -> Knowlon:
    reset_timer_from_note(context)  # THERE's ALWAYS _a_ TIMER, for later today or tomorrow
    return knowlon


def knowlon(context: KnowlonContext, event: events.Event):
    if isinstance(event, events.NoteEvent):
        note = context.my_note.note_if_markdown_starts_with_pressed_button()
        if note:
            _frontmatter, markdown = note
            time.sleep(0.25)
            if context.clock.today().isoformat() not in markdown:
                updated_markdown = markdown_list_prepender(markdown, context.my_note.note_name, context.clock.today())
                reset_timer_from_note(context, note)
                context.my_note.set_markdown(updated_markdown)
            else:
                context.my_note.reset_button_at_start_of_markdown()
    elif isinstance(event, events.TimerUp):
        note = frontmatter, _markdown = context.my_note.get_note()
        channel = frontmatter.get("channel")
        message = frontmatter.get("message")
        logging.info(f"Timer called, publishing to {channel}: {message}")
        try:
            context.publish_to_ntfy(channel, message)
        except:
            raise  # FIXME: should ideally send the failure to the notification center? maybe reschedule for once in a few minutes?
        finally:
            reset_timer_from_note(context, note)


# utils

def markdown_list_prepender(markdown: str, note_name, today: datetime.date) -> str:
    """
    - reset the button
    - prepend today's date (after the button)
    """
    lines = markdown.splitlines()
    lines[0] = "- [ ] Mark as done"
    line_to_prepend = f"- [[{note_name} ({today.isoformat()})]]"
    lines.insert(1, line_to_prepend)
    lines[-1] = lines[-1] + "\n"
    return "\n".join(lines)


def reset_timer_from_note(context: KnowlonContext, note=None):
    """
    resets the timer for later today or tomorrow
    """
    if note is None:
        note = context.my_note.get_note()

    if note is not None:
        frontmatter, markdown = note

        time_str, zone = get_if_not_done_by(frontmatter)

        next_notification = context.timeutil.next_occurrence(time_str, zone)
        today = context.clock.today()

        today_marked_as_done = today.isoformat() in markdown
        next_notification_is_for_today = ((today.year, today.month, today.day) ==
                                          (next_notification.year, next_notification.month, next_notification.day))

        next_notification_already_done = today_marked_as_done and next_notification_is_for_today
        if next_notification_already_done:
            next_notification += datetime.timedelta(days=1)

        delay = context.timeutil.seconds_until(next_notification, zoneinfo.ZoneInfo(key=zone))
        logging.info(f"Setting timer for {next_notification}, delay {delay}s")
        context.set_timer(
            delay,
            key=f"{context.my_note.note_name}/TIMER",  # there's just one timer
            payload=None
        )
    else:
        logging.warning("No note; need yaml for {channel, message, ifNotDoneBy} (e.g. ifNotDoneBy = 20:32:00-07:00)")


def get_if_not_done_by(frontmatter):
    ifNotDoneBy = frontmatter.get("ifNotDoneBy")
    if ifNotDoneBy is None:
        raise UnexpectedFrontmatter("expected a `ifNotDoneBy` with `time` (e.g. 8:20:00) and "
                                    "`zone` (e.g. 'America/Los_Angeles') fields")

    time_str = ifNotDoneBy.get("time")
    zone = ifNotDoneBy.get("zone")

    if time_str is None or zone is None:
        raise UnexpectedFrontmatter("expected a `ifNotDoneBy` with `time` (e.g. 8:20:00) and "
                                    "`zone` (e.g. 'America/Los_Angeles') fields")

    return time_str, zone


import time
from typing import Any

if TYPE_CHECKING:  # IDE support
    from nervous_notes.dsl import *

from nervous_notes.knowledgemanagement.obsidian_charts import simple_chart


def on_note_modified():
    logging.debug("Note modified...")
    note = my_note.note_if_markdown_starts_with_pressed_button()
    if note is not None:
        _, markdown = note

        lines = enumerate(markdown.split("\n"), 1)
        next(lines)  # discard the button

        upfront_keep = []
        for _, line in lines:
            if line.startswith("# Graph"):
                break

            upfront_keep.append(line)

        for _, line in lines:
            if line == "# Manually collected":
                break

        ints = []
        labels = []
        raw_data_keep = []
        for line_number, line in lines:
            if not line:
                continue
            else:
                raw_data_keep.append(line)

            part = None
            try:
                part = line.split(r"\] ")[1]
                part = part.split("([[Transcription")[0]
                value = get_last_int(part)
            except IndexError as e:
                logging.exception(f"(skipping) Failed ({e}) to extract from line {line_number}: {part or line}")
                continue

            if value is None:
                logging.warning(f"Ignoring line {line_number}, no int found")
            else:
                ints.append(value)
                date = extract_date(line)
                labels.append(date or "")

        # FIXME: move to yaml? - empty container weight = 210g, dispensed wet food = 145g, ~27g water added 2x
        # \[6:00:32PM\] the dry, empty, wet food containers total 210 grams. ([[Transcription for mobile_audio_capture_20261102-180032.wav|ref]]) ^2026-11-02-1793671232
        empty_container_weight = 210
        dispensed = 145
        dispensed_plus_water = 145 + 54

        leftovers = [i - empty_container_weight for i in ints]
        # leftovers_chart = simple_chart(labels, "Leftover wet food", leftovers)
        # need to take a fraction to remove the water weight
        consumed = [(dispensed_plus_water - leftover)*(dispensed/dispensed_plus_water) for leftover in leftovers]
        
        recent_data: list[tuple[str | None, int]] = list(zip(labels, consumed))
        mqtt.publish(f"deliberate_knowledge_accretion/[[Cat calories consumed (last 30 days)]]",
                     json.dumps(["wet_food", recent_data]))

        consumed_chart = simple_chart(labels, "Consumed wet food", consumed, include_seven_day_average=True)

        time.sleep(0.5)
        my_note.set_markdown(
f"""- [ ] ^button
{joined(upfront_keep).rstrip()}

# Graph

{consumed_chart}

# Manually collected

{joined(raw_data_keep)}
""")


def joined(elements) -> str:
    return '\n'.join(elements)


def extract_date(text: str) -> str | None:
    results = set(re.findall(r'\d{4}-\d{2}-\d{2}', text))
    if not results:
        return None
    elif len(results) == 1:
        return next(iter(results))
    else:
        logging.warning(f"Ambiguous date: {text}")
        return None


def get_last_int(text) -> int | None:
    results = re.findall(r'\d+', text)
    return int(results[-1]) if results else None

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
            except Exception as e:
                logging.exception(f"Failed ({e}) to extract from line {line_number}: {part or line}")
                continue

            if value is None:
                logging.warning(f"Ignoring line {line_number}, no int found")
            else:
                ints.append(value)
                date = extract_date(line)
                labels.append(date or "")

        # FIXME: move empty weight to yaml?
        chart = simple_chart(labels, "Wet food", [i-210 for i in ints])

        my_note.set_markdown(
f"""- [ ] ^button
{joined(upfront_keep).rstrip()}

# Graph

{chart}

# Manually collected

{joined(raw_data_keep)}
""")

# calories https://www.chewy.com/royal-canin-veterinary-diet-adult/dp/325618
# 820 kcal/kg, 119 kcal/5.1-oz can (145 grams) (apparently it's mostly "moisture")
# I add <30mL, which is negligible
# corrected_weight to kcal = *119/145 (.82)
# KIBBLE -> 3625kcal/kg ("ME"?), so *3.625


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

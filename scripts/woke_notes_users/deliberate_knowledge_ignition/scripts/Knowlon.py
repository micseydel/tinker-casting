if TYPE_CHECKING:  # IDE support
    from nervous_notes.dsl import *


def on_note_modified():
    note = my_note.note_if_markdown_starts_with_pressed_button()
    if note:
        logging.info(f"{today().isoformat()}")
        sleep(0.25)
        my_note.reset_button_at_start_of_markdown()

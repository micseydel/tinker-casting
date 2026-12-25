import json
import logging
import time
from base64 import b64encode
from collections import deque
from typing import Union

from knowlons import Knowlon, Initializer, KnowlonContext, events

from capture_assistant import AudioCaptureAssistant, SpeechRecognizerConfig, RawClip

TRANSCRIBER_TOPIC = "python/transcription/large"


def start(settings_update_channel: deque[SpeechRecognizerConfig]) -> Initializer:
    def initializer(context: KnowlonContext) -> Knowlon:
        if context.my_note.already_exists():
            frontmatter, markdown = context.my_note.get_note()
            config = get_config_from_frontmatter(frontmatter)
        else:
            config = SpeechRecognizerConfig()
            context.my_note.set_file_contents(INITIAL_FILE)

        return behavior(settings_update_channel, config)

    return initializer


def behavior(settings_update_channel: deque[SpeechRecognizerConfig], config: SpeechRecognizerConfig) -> Knowlon:
    def knowlon(context: KnowlonContext, event: events.Event) -> Knowlon:
        if isinstance(event, events.NoteEvent):
            frontmatter, markdown = context.my_note.get_note()
            latest_config = get_config_from_frontmatter(frontmatter)
            if latest_config != config:
                logging.info("Telling the main thread the config is updated")
                speechrec_config_update_channel.append(latest_config)
                my_note.append_timestamped_markdown_list_line(f"config: ({latest_config.energy}, {latest_config.pause}, {latest_config.dynamic_energy})")
                return behavior(settings_update_channel, latest_config)
        elif isinstance(event, events.IncomingMqttMessage):
            logging.info(f"Transcription completed...")

            payload = json.loads(event.message.payload)
            # payload.get("whisperResultMetadata") # meh
            whisper_result_content = payload.get("whisperResultContent")
            text = whisper_result_content.get("text")  # ignoring segments...

            cleaned = text.strip()
            if not cleaned:
                logging.warning("🧢 no text!")
                return
            
            # FIXME: markdown? yaml?
            common_hallucinations = {"Thank you.", "you", "I'm sorry.", "Thanks for watching!", "All right.",  "Good night."}

            if cleaned in common_hallucinations:
                logging.warning("🧢 cleaned is a common hallucination and was ignored")  # FIXME: debug
                return

            context.my_note.append_timestamped_markdown_list_line(cleaned)
        elif isinstance(message := event, RawClip):
            logging.info(f"Processing raw clip {message.time_taken} ({message.duration_seconds}s)...")
            with open(message.path, "rb") as f:
                wav_bytes = f.read()
            b64encoded_contents = b64encode(wav_bytes).decode("utf-8")
            json_payload = {
                "responseTopic": context.mqtt_topic,
                "vaultPath": f"(none but {message.path})",
                "b64Encoded": b64encoded_contents,
            }
            outgoing_message = json.dumps(json_payload)
            encoded = outgoing_message.encode()
            context.publish_mqtt_message(TRANSCRIBER_TOPIC, encoded)
        else:
            logging.warning(f"Unexpected type {type(message)} {message}")

    return knowlon


# support

INITIAL_FILE = f"""---
energy: 500
pause: 1.2
dynamic_energy: false
---
- \\[{time.ctime()}] config: (500, 1.2, false)
"""

def get_config_from_frontmatter(frontmatter) -> SpeechRecognizerConfig:
    energy = frontmatter.get("energy")
    pause = frontmatter.get("pause")
    dynamic_energy = frontmatter.get("dynamic_energy")
    if energy is None or pause is None or dynamic_energy is None:
        raise RuntimeError(f"Expected energy, pause and dynamic_energy but got: {energy}, {pause}, {dynamic_energy}")

    return SpeechRecognizerConfig(energy, pause, dynamic_energy)

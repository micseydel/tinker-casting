import json
import logging
import time
from base64 import b64encode
from collections import deque
from typing import Union

from knowlons import Knowlon, Initializer, KnowlonContext, events

from capture_assistant import AudioCaptureAssistant, SpeechRecognizerConfig, RawClip

TRANSCRIBER_TOPICS = ["python/transcription/large", "python/transcription/base"]


def start(settings_update_channel: deque[SpeechRecognizerConfig]) -> Initializer:
    def initializer(context: KnowlonContext) -> Knowlon:
        if context.my_note.already_exists():
            frontmatter, markdown = context.my_note.get_note()
            config = get_config_from_frontmatter(frontmatter)
        else:
            config = SpeechRecognizerConfig()
            context.my_note.set_file_contents(INITIAL_FILE)

        return behavior(settings_update_channel, config, {})

    return initializer


def behavior(settings_update_channel: deque[SpeechRecognizerConfig], config: SpeechRecognizerConfig, everything: dict[str, dict]) -> Knowlon:
    """
    `settings_update_channel` is a pipe, does not change
    `config changes` by calling behavior
    `everything` changes via mutability
    """

    # FIXME: markdown? yaml?
    common_hallucinations = {"Thank you.", "you", "I'm sorry.", "Thanks for watching!", "All right.",  "Good night."}

    def knowlon(context: KnowlonContext, event: events.Event) -> Knowlon:
        if isinstance(event, events.NoteEvent):
            frontmatter, markdown = context.my_note.get_note()
            latest_config = get_config_from_frontmatter(frontmatter)
            if latest_config != config:
                logging.info(f"Telling the main thread the config is updated: {config} -> {latest_config}")
                speechrec_config_update_channel.append(latest_config)
                # my_note.append_timestamped_markdown_list_line(f"config: ({latest_config.energy}, {latest_config.pause}, {latest_config.dynamic_energy})")
                return behavior(settings_update_channel, latest_config)
        elif isinstance(event, events.IncomingMqttMessage):
            payload = json.loads(event.message.payload)
            
            metadata = payload.get("whisperResultMetadata")
            vault_path = metadata.get("vaultPath")
            model = metadata.get("model")
            
            logging.debug(f"Transcription completed... {model}")
            
            whisper_result_content = payload.get("whisperResultContent")
            text = whisper_result_content.get("text")  # ignoring segments...

            cleaned = text.strip()
            if not cleaned:
                logging.warning(f"🧢 no text for model {model}!")
                return

            if cleaned in common_hallucinations:
                logging.warning(f"🧢 a common hallucination and was ignored: {cleaned}")  # FIXME: debug
                return

            everything[vault_path][model] = cleaned

            lines = []
            for vault_path, transcriptions in sorted(everything.items()):
                path = vault_path.split('/')[-1]
                lines.append(f"- {path}")
                base = transcriptions.get("base")
                lines.append(f"    - (base) {base}")
                large = transcriptions.get("large")
                lines.append(f"    - (large) {large}")

            context.my_note.set_markdown("\n".join(lines) + "\n")

            # context.my_note.append_timestamped_markdown_list_line(cleaned)
        elif isinstance(message := event, RawClip):
            logging.info(f"Processing raw clip {message.time_taken} ({message.duration_seconds}s)...")
            with open(message.path, "rb") as f:
                wav_bytes = f.read()
            b64encoded_contents = b64encode(wav_bytes).decode("utf-8")
            json_payload = {
                "responseTopic": context.mqtt_topic,
                "vaultPath": message.path,
                "b64Encoded": b64encoded_contents,
            }
            everything[message.path] = {}
            outgoing_message = json.dumps(json_payload)
            encoded = outgoing_message.encode()
            for topic in TRANSCRIBER_TOPICS:
                context.publish_mqtt_message(topic, encoded)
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

import logging
import os
import sys
from collections import deque
from datetime import datetime

import setproctitle
import speech_recognition as sr
from pydub import AudioSegment

from knowlons import get_config_from_env, KnowlonSystem, events

from capture_assistant import AudioCaptureAssistant, SpeechRecognizerConfig, RawClip
from behavior import start


def main():
    logging.basicConfig(level=logging.INFO,
                        format='%(asctime)s - %(message)s',
                        datefmt='%Y-%m-%d %H:%M:%S')

    setproctitle.setproctitle(sys.argv[0])

    try:
        _, vault_path = sys.argv
    except ValueError:
        print("Expected two CLI args, vault path and then example_scripts dir\n", file=sys.stderr)
        raise

    mqtt_config = get_config_from_env()

    # from the actor to the main thread
    speechrec_config_update_channel: deque[SpeechRecognizerConfig] = deque(maxlen=1)

    system = KnowlonSystem(os.path.abspath(vault_path), mqtt_config)

    note_name = "Continuous Listening Knowlon (2026-12-25)"
    knowlon_actor_ref = system.spawn(note_name, start(speechrec_config_update_channel))

    cature_assistant = AudioCaptureAssistant(SpeechRecognizerConfig(), speechrec_config_update_channel)

    # time to the second FIXME: configure
    folder = datetime.now().isoformat()[:19].replace(":", "-")
    # FIXME: configure this path
    dir_path = os.path.join("captured", folder)
    os.mkdir(dir_path)

    logging.info("Capturing now...")
    try:
        c: RawClip
        for c in cature_assistant.gen_snippet_group(output_folder=dir_path):
            knowlon_actor_ref.tell(c)
    except KeyboardInterrupt:
        print("Exiting per Ctrl+C")
    finally:
        logging.info("Stopping system...")
        system.stop()

if __name__ == "__main__":
    main()

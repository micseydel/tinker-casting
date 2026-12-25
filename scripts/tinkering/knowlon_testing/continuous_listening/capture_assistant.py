import io
import logging
import os
from collections import deque
from dataclasses import dataclass
from datetime import datetime, timedelta
from typing import Generator

import speech_recognition as sr
from pydub import AudioSegment


TRANSCRIBER_TOPIC = "python/transcription/large"
SAMPLE_RATE = 16000
VERBOSE = False


@dataclass(frozen=True)
class SpeechRecognizerConfig:
    energy: int = 500
    pause: float = 1.2  # 0.8
    dynamic_energy: bool = False


@dataclass(frozen=True)
class RawClip:
    path: str
    duration_seconds: float
    time_taken: datetime


class AudioCaptureAssistant:
    def __init__(self, speech_recognizer_config: SpeechRecognizerConfig, speechrec_config_update_channel: deque[SpeechRecognizerConfig], verbose: bool = False):
        self.speechrec_config_update_channel = speechrec_config_update_channel
        self.speech_recognizer_config = speech_recognizer_config
        self.verbose = verbose

        self.speech_recognizer = sr.Recognizer()
        self.speech_recognizer.energy_threshold = speech_recognizer_config.energy
        self.speech_recognizer.dynamic_energy_threshold = speech_recognizer_config.dynamic_energy
        self.pause = self.speech_recognizer.pause_threshold = speech_recognizer_config.pause

    def gen_snippet_group(self, output_folder: str) -> Generator:
        try:
            with sr.Microphone(sample_rate=SAMPLE_RATE) as source:
                os.makedirs(output_folder, exist_ok=True)
                while True:
                    try:
                        new_config = self.speechrec_config_update_channel.pop()
                        if new_config != self.speech_recognizer_config:
                            logging.info(f"Updating config from {self.speech_recognizer_config} to {new_config}")
                            self.speech_recognizer_config = new_config
                            self.speech_recognizer.energy_threshold = self.speech_recognizer_config.energy
                            self.speech_recognizer.dynamic_energy_threshold = self.speech_recognizer_config.dynamic_energy
                            self.pause = self.speech_recognizer.pause_threshold = self.speech_recognizer_config.pause
                    except IndexError:
                        pass
                    # this STOPS blocking at the end of the recording plus the pause_threshold
                    audio: sr.AudioData = self.speech_recognizer.listen(source)
                    captured_time = datetime.now()
                    data = io.BytesIO(audio.get_wav_data())
                    audio_clip: AudioSegment = AudioSegment.from_file(data)

                    taken_time = captured_time - timedelta(seconds=audio_clip.duration_seconds + self.pause)
                    filename = taken_time.isoformat().replace(':', '-') + '.wav'

                    path = os.path.join(output_folder, filename)

                    audio_clip.export(path, format="wav")

                    yield RawClip(path, audio_clip.duration_seconds, taken_time)
        except KeyboardInterrupt:
            return

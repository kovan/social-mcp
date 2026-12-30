"""Transcribe a 16 kHz mono 16-bit WAV and print {"language", "cues": [[seconds, text]]}."""
import json
import os
import sys
import wave

import numpy as np
from faster_whisper import WhisperModel

model = WhisperModel(
    os.environ.get("BURBUJA_WHISPER_MODEL", "small"),
    device="cpu",
    compute_type="int8",
    cpu_threads=max(1, (os.cpu_count() or 2) // 2),
)
# Read here rather than by faster-whisper, whose decoder breaks with recent PyAV.
with wave.open(sys.argv[1]) as wav:
    samples = np.frombuffer(wav.readframes(wav.getnframes()), dtype=np.int16)
audio = samples.astype(np.float32) / 32768.0
segments, info = model.transcribe(audio, vad_filter=True, beam_size=1)
cues = [[s.start, s.text.strip()] for s in segments]
print(json.dumps({"language": info.language, "cues": cues}))

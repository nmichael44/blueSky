"""Mixes the sound effects of the game from the recordings in `sources`, which are listed in ASSETS.md.

    python tools/sounds/generate.py

Needs numpy, scipy and soundfile, which the Python for tools/voices has. The results are committed, so neither the
build nor the game needs this script. The names have to match `SoundEffect.scala` in `modules/ui`.
"""

from pathlib import Path

import numpy as np
import soundfile
from scipy.signal import butter, resample, sosfilt

SOURCES = Path(__file__).resolve().parent / "sources"
OUTPUT = Path(__file__).resolve().parents[2] / "modules" / "renderer-gl" / "src" / "main" / "resources" / "sounds"
SAMPLE_RATE = 44100
# As loud as the voices.
LOUDNESS = 0.13
LOWEST_FREQUENCY = 45
SILENCE = 0.05


def recording(name, speed, fade_in, fade_out, start=0.0, seconds=None):
    """A part of a recording at full volume. A lower speed also makes it deeper, and so whatever it is bigger."""
    sound, rate = soundfile.read(SOURCES / f"{name}.ogg")
    if sound.ndim > 1:
        sound = sound.mean(axis=1)
    sound = sound[int(start * rate):]
    if seconds is not None:
        sound = sound[: int(seconds * speed * rate)]
    sound = resample(sound, int(len(sound) * SAMPLE_RATE / rate / speed))
    sound /= np.abs(sound).max()
    # Slowing down also stretches any silence before the sound, which would delay it noticeably.
    sound = sound[np.argmax(np.abs(sound) > SILENCE):]
    first, last = int(fade_in * SAMPLE_RATE), int(fade_out * SAMPLE_RATE)
    sound[:first] *= np.linspace(0, 1, first)
    sound[-last:] *= np.linspace(1, 0, last)
    return sound


def mix(seconds, parts):
    """Adds up `(start, volume, sound)` parts."""
    result = np.zeros(int(seconds * SAMPLE_RATE))
    for start, volume, sound in parts:
        first = int(start * SAMPLE_RATE)
        sound = sound[: len(result) - first]
        result[first : first + len(sound)] += volume * sound
    return result


def construction_ordered(variant):
    """Something heavy is dropped on the ground, and then a machine starts to work."""
    # The thump stays short: with a long rumble after it, it sounds like an explosion.
    depth = (1.0, 0.94, 1.06)[variant - 1]
    machine_start = (1.0, 1.6, 0.4)[variant - 1]
    return mix(2.1, [
        (0.0, 1.0, recording("metal_slam_01", 0.55 * depth, 0.001, 0.1)),
        (0.0, 1.0, recording("wood_hit_09", 0.5 * depth, 0.001, 0.05)),
        (0.1, 0.15, recording("sfx100v2_stones_01", 0.7 * depth, 0.01, 0.1)),
        (0.35, 0.5, recording("sfx100v2_loop_machine_04", 0.8, 0.2, 0.8, machine_start, 1.75)),
    ])


def finish(sound):
    sound = sosfilt(butter(2, LOWEST_FREQUENCY, "highpass", fs=SAMPLE_RATE, output="sos"), sound)
    sound *= LOUDNESS / np.sqrt(np.mean(sound ** 2))
    sound *= min(1.0, 0.9 / np.abs(sound).max())
    return sound.astype("float32")


EFFECTS = {"construction_ordered": (construction_ordered, 3)}


def main():
    OUTPUT.mkdir(parents=True, exist_ok=True)
    for name, (make, variants) in EFFECTS.items():
        for n in range(1, variants + 1):
            sound = finish(make(n))
            soundfile.write(OUTPUT / f"{name}_{n}.ogg", sound, SAMPLE_RATE, format="OGG", subtype="VORBIS")
            print(f"{name}_{n}: {len(sound) / SAMPLE_RATE:.2f} s, peak {np.abs(sound).max():.2f}")


if __name__ == "__main__":
    main()

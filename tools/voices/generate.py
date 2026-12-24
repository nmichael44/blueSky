"""Turns the voice lines in <language>.txt into the sound files the game plays. See README.md.

    python tools/voices/generate.py              every language, only lines that changed
    python tools/voices/generate.py el --only marine_move victory --force
"""

import argparse
import difflib
import hashlib
import os
import re
import sys
import tempfile
import unicodedata
from concurrent.futures import ProcessPoolExecutor, as_completed
from dataclasses import dataclass
from pathlib import Path

HERE = Path(__file__).resolve().parent
OUTPUT = HERE.parents[1] / "modules" / "renderer-gl" / "src" / "main" / "resources" / "voices"
INDEX = "index.txt"
SAMPLE_RATE = 24000
# Part of every clip's hash: raise it when a change to this script should redo all clips.
PIPELINE_VERSION = 1

WHISPER_MODEL = "large-v3-turbo"
GOOD_MATCH = 0.97
POOR_MATCH = 0.75
MAX_TAKES = 5
# Slower than this means that the engine added sounds that are not in the text.
MAX_SECONDS_PER_LETTER = 0.16
SECONDS_OF_PAUSES = 0.8

SETTINGS = {"engine": None, "voice": None, "speed": "1.0", "radio": "no"}
ENGINES = ("kokoro", "chatterbox")

# What the Kokoro voice says for Chatterbox to copy, by the first letter of the voice (its language).
REFERENCE_TEXT = {
    "e": "Buenos días. Hoy vamos a revisar todo el plan con calma. Primero preparamos la base, después enviamos "
         "a los trabajadores, y al final salimos hacia el norte.",
    "i": "Buongiorno a tutti. Oggi controlliamo insieme tutto il piano con calma. Prima prepariamo la base, poi "
         "mandiamo gli operai, e alla fine partiamo verso nord.",
}


SAME_SOUNDS = (("ς", "σ"), ("ου", "u"), ("ει", "ι"), ("οι", "ι"), ("αι", "ε"), ("η", "ι"), ("υ", "ι"), ("ω", "ο"))


@dataclass(frozen=True)
class Clip:
    language: str
    name: str
    text: str
    engine: str
    voice: str
    speed: float
    radio: bool

    @property
    def hash(self):
        key = repr((PIPELINE_VERSION, self.text, self.engine, self.voice, self.speed, self.radio))
        return hashlib.sha256(key.encode("utf-8")).hexdigest()[:16]


def parse(path):
    """Reads a voice file into clips: line n of section `id` becomes the clip `id_n`."""
    speakers, sections = {}, {}
    settings = lines = speaker = None

    for number, raw in enumerate(path.read_text(encoding="utf-8-sig").splitlines(), 1):
        def fail(message):
            sys.exit(f"{path.name}:{number}: {message}")

        line = raw.strip()
        if not line or line.startswith("#"):
            continue
        if line.startswith("@"):
            name = line[1:].strip()
            if name in speakers:
                fail(f"speaker '{name}' is defined twice")
            settings = speakers[name] = dict(SETTINGS)
            lines = None
        elif line.startswith("["):
            header = re.fullmatch(r"\[([a-z][a-z0-9_]*):\s*(\w+)\]", line)
            if not header:
                fail("expected [line_id: speaker]")
            name, speaker = header.groups()
            if name in sections:
                fail(f"section '{name}' is defined twice")
            if speaker not in speakers:
                fail(f"unknown speaker '{speaker}'")
            lines = []
            sections[name] = (speaker, lines)
            settings = None
        elif settings is not None:
            key, separator, value = (part.strip() for part in line.partition("="))
            if not separator or key not in SETTINGS:
                fail(f"expected one of {', '.join(SETTINGS)} followed by '= value'")
            settings[key] = value
        elif lines is not None:
            lines.append(line)
        else:
            fail("text outside of a section")

    for name, values in speakers.items():
        if values["engine"] not in ENGINES or not values["voice"]:
            sys.exit(f"{path.name}: speaker '{name}' needs a voice and an engine ({' or '.join(ENGINES)})")

    clips = []
    for name, (speaker, texts) in sections.items():
        if not texts:
            sys.exit(f"{path.name}: section '{name}' has no text")
        s = speakers[speaker]
        for i, text in enumerate(texts, 1):
            clips.append(Clip(path.stem, f"{name}_{i}", text, s["engine"], s["voice"], float(s["speed"]),
                              s["radio"] == "yes"))
    return clips


def read_index(folder):
    file = folder / INDEX
    return dict(line.split() for line in file.read_text(encoding="utf-8").splitlines()) if file.exists() else {}


def write_index(folder, clips, hashes):
    lines = [f"{c.name} {hashes[c.name]}\n" for c in clips if c.name in hashes]
    (folder / INDEX).write_text("".join(lines), encoding="utf-8", newline="\n")


# ---- Runs in the worker processes, each of which loads its own models ----

models = {}


def start_worker(threads):
    os.environ["HF_HUB_DISABLE_SYMLINKS_WARNING"] = "1"
    os.environ["HF_HUB_DISABLE_PROGRESS_BARS"] = "1"
    import warnings
    warnings.filterwarnings("ignore")
    import torch
    torch.set_num_threads(threads)
    models["threads"] = threads


def model(name, load):
    if name not in models:
        models[name] = load()
    return models[name]


def kokoro(text, voice, speed):
    import numpy as np
    from kokoro import KPipeline
    language = voice[0]
    pipeline = model("kokoro-" + language, lambda: KPipeline(lang_code=language, repo_id="hexgrad/Kokoro-82M"))
    return np.concatenate([np.asarray(audio) for _, _, audio in pipeline(text, voice=voice, speed=speed)])


def chatterbox(text, language, voice, take):
    import soundfile
    import torch
    from chatterbox.mtl_tts import ChatterboxMultilingualTTS
    tts = model("chatterbox", lambda: ChatterboxMultilingualTTS.from_pretrained(device="cpu"))
    if models.get("reference") != voice:
        with tempfile.TemporaryDirectory() as folder:
            reference = str(Path(folder) / "reference.wav")
            soundfile.write(reference, kokoro(REFERENCE_TEXT[voice[0]], voice, 1.0), SAMPLE_RATE)
            tts.prepare_conditionals(reference)
        models["reference"] = voice
    # The Greek question mark is a semicolon, which Chatterbox would read as a comma.
    spoken = text.replace(";", "?") if language == "el" else text
    torch.manual_seed(take)
    # Without guidance, the voice does not bring the accent of its own language along.
    return tts.generate(spoken, language_id=language, cfg_weight=0.0).squeeze(0).numpy()


def letters(text):
    """Only the letters, without accents, and with one spelling for the Greek letters that sound the same, so that
    spelling details do not count as mistakes."""
    decomposed = unicodedata.normalize("NFD", text.lower())
    result = "".join(c for c in decomposed if c.isalpha())
    for spelling, sound in SAME_SOUNDS:
        result = result.replace(spelling, sound)
    return re.sub(r"(.)\1", r"\1", result) if any("α" <= c <= "ω" for c in result) else result


def transcribe(audio, language):
    import librosa
    from faster_whisper import WhisperModel
    whisper = model("whisper", lambda: WhisperModel(WHISPER_MODEL, device="cpu", compute_type="int8",
                                                    cpu_threads=models["threads"]))
    audio16k = librosa.resample(audio.astype("float32"), orig_sr=SAMPLE_RATE, target_sr=16000)
    segments, _ = whisper.transcribe(audio16k, language=language, beam_size=5, condition_on_previous_text=False)
    return "".join(segment.text for segment in segments).strip()


def trim(audio):
    import librosa
    return librosa.effects.trim(audio, top_db=35, frame_length=1024, hop_length=128)[0]


def finish(audio, radio):
    """Evens out the loudness, adds the radio effect and softens the ends."""
    import numpy as np
    from scipy.signal import butter, sosfiltfilt
    if radio:
        audio = sosfiltfilt(butter(3, (350, 3600), "bandpass", fs=SAMPLE_RATE, output="sos"), audio)
        audio = np.tanh(audio / np.abs(audio).max() * 2.5)
    loud = audio[np.abs(audio) > 0.02 * np.abs(audio).max()]
    audio = audio * 0.13 / np.sqrt(np.mean(loud ** 2))
    audio = audio * min(1.0, 0.95 / np.abs(audio).max())
    fade = np.linspace(0.0, 1.0, int(0.01 * SAMPLE_RATE))
    audio[:len(fade)] *= fade
    audio[-len(fade):] *= fade[::-1]
    return audio.astype("float32")


def generate(clip, path):
    """Records the clip, taking the best of several takes when the engine misspeaks. Returns (match, heard, takes)."""
    import soundfile
    best = None
    # Kokoro always says the same thing the same way.
    takes = MAX_TAKES if clip.engine == "chatterbox" else 1
    for take in range(1, takes + 1):
        if clip.engine == "chatterbox":
            audio = trim(chatterbox(clip.text, clip.language, clip.voice, take))
        else:
            audio = trim(kokoro(clip.text, clip.voice, clip.speed))
        wanted = letters(clip.text)
        heard = transcribe(audio, clip.language)
        match = difflib.SequenceMatcher(None, wanted, letters(heard), autojunk=False).ratio()
        if len(audio) / SAMPLE_RATE > SECONDS_OF_PAUSES + MAX_SECONDS_PER_LETTER * len(wanted):
            match *= 0.7
        if best is None or match > best[0]:
            best = (match, heard, audio)
        if match >= GOOD_MATCH:
            break
    match, heard, audio = best
    soundfile.write(path, finish(audio, clip.radio), SAMPLE_RATE, format="OGG", subtype="VORBIS")
    return match, heard, take


# ---- Main process ----

def run(language, only, force, jobs):
    clips = parse(HERE / f"{language}.txt")
    folder = OUTPUT / language
    folder.mkdir(parents=True, exist_ok=True)
    names = {c.name for c in clips}
    hashes = {name: value for name, value in read_index(folder).items() if name in names}

    unknown = [o for o in only if not any(o in (c.name, c.name.rpartition("_")[0]) for c in clips)]
    if unknown:
        sys.exit(f"{language}.txt has no section or clip {', '.join(unknown)}")
    todo = [
        c for c in clips
        if (not only or c.name in only or c.name.rpartition("_")[0] in only)
        and (force or hashes.get(c.name) != c.hash or not (folder / f"{c.name}.ogg").exists())
    ]
    todo.sort(key=lambda c: c.voice)
    print(f"{language}: {len(todo)} of {len(clips)} clips to generate", flush=True)

    poor = []
    if todo:
        jobs = min(jobs, len(todo))
        threads = max(1, (os.cpu_count() or 2) // (2 * jobs))
        with ProcessPoolExecutor(jobs, initializer=start_worker, initargs=(threads,)) as pool:
            pending = {pool.submit(generate, c, str(folder / f"{c.name}.ogg")): c for c in todo}
            for done, future in enumerate(as_completed(pending), 1):
                clip = pending[future]
                match, heard, takes = future.result()
                hashes[clip.name] = clip.hash
                write_index(folder, clips, hashes)
                print(f"[{done}/{len(todo)}] {clip.name}: {match:.0%} in {takes} take(s): {heard}", flush=True)
                if match < POOR_MATCH:
                    poor.append(f"  {clip.name}: '{clip.text}' sounds like '{heard}'")

    for stale in folder.glob("*.ogg"):
        if stale.stem not in names:
            print(f"removing {stale.name}, which is no longer in {language}.txt")
            stale.unlink()
    write_index(folder, clips, hashes)
    if poor:
        print(f"{language}: listen to these, or reword them:\n" + "\n".join(poor))


def main():
    sys.stdout.reconfigure(encoding="utf-8")
    languages = sorted(p.stem for p in HERE.glob("*.txt") if p.stem != "requirements")
    parser = argparse.ArgumentParser(description="Generates the voice lines of the game.")
    parser.add_argument("languages", nargs="*", help=f"any of {', '.join(languages)} (default: all)")
    parser.add_argument("--only", nargs="+", default=[], metavar="NAME", help="only these sections or clips")
    parser.add_argument("--force", action="store_true", help="also redo clips that did not change")
    parser.add_argument("--jobs", type=int, default=3, help="processes; Chatterbox needs about 5 GB of memory in each")
    args = parser.parse_args()
    for language in args.languages or languages:
        if language not in languages:
            sys.exit(f"There is no {language}.txt")
        run(language, args.only, args.force, args.jobs)


if __name__ == "__main__":
    main()

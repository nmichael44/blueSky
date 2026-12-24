# Voices

Turns the voice lines in `en.txt` and `el.txt` into the sound files the game plays. The sound files are committed, so
neither the build nor the game needs Python or any of this.

## Changing a line

1. Edit the text in `en.txt` / `el.txt`.
2. Run `python tools/voices/generate.py`. It only redoes lines whose text or voice changed.
3. Listen to the new files, and commit them together with the text.

```text
python tools/voices/generate.py                          every language
python tools/voices/generate.py el                       one language
python tools/voices/generate.py el --only marine_move    only some sections, or clips such as marine_move_2
python tools/voices/generate.py el --only marine_move --force    redo them although nothing changed
```

The files go to `modules/renderer-gl/src/main/resources/voices/<language>/<section>_<n>.ogg` (Ogg Vorbis, mono,
24 kHz). `index.txt` next to them lists the files for the game, and what each was made from for this tool. Do not edit
it.

## Format

```text
# A comment

@marine                   a speaker, and how it sounds
engine = kokoro           kokoro or chatterbox
voice = am_fenrir         a Kokoro voice
speed = 1.1               optional, only for kokoro
radio = yes               optional: sounds like it comes over a radio

[marine_move: marine]     a section: the line's id in the game, and who says it
Moving out.               each line of text is one variant, and the game picks one of them
Yes, sir!
```

The ids are fixed by `VoiceLine.scala` in `modules/ui`. A new id needs an entry there, and a section in every language.
Lines of the `_annoyed` sections play in the order they are written, all others are shuffled.

**A new language** needs its own `<language>.txt` and an entry in `VoiceLanguage`.

## Engines

- **Kokoro** is fast and sounds good, but does not speak Greek.
- **Chatterbox** speaks 23 languages and copies the sound of any voice. We only give it Kokoro voices to copy, never a
  recording of a real person. It sometimes misspeaks, so each clip is transcribed with Whisper and compared with the
  text by sound. If they differ, it tries again, up to 5 times, and keeps the best take. The tool lists clips that are still
  doubtful at the end. Whisper cannot judge accent or stress, so a person should listen to them all once.

List of Kokoro voices: <https://huggingface.co/hexgrad/Kokoro-82M/blob/main/VOICES.md>. The first letter is the
language.

## Setup

Needs Python 3.12, and about 10 GB for packages and models, which are downloaded on first use. A graphics card is not
needed.

```text
py -3.12 -m venv <folder outside the repository>
<folder>\Scripts\python -m pip install -r tools/voices/requirements.txt
<folder>\Scripts\python tools/voices/generate.py
```

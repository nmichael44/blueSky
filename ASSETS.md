# Assets

Where the art and sound in this repository come from, and under which license. Assets with unclear or non-commercial
licenses are never committed, and neither is anything taken from other games.

| Files | Made with | License of the tool |
| :--- | :--- | :--- |
| `modules/renderer-gl/src/main/resources/models/*.glb` | Our own scripts in `tools/assets/`, run by Blender | GPL, which does not extend to the models |
| `modules/renderer-gl/src/main/resources/voices/en/*.ogg` | Our own text in `tools/voices/en.txt`, spoken by [Kokoro-82M](https://huggingface.co/hexgrad/Kokoro-82M) | Apache 2.0 |
| `modules/renderer-gl/src/main/resources/voices/el/*.ogg` | Our own text in `tools/voices/el.txt`, spoken by [Chatterbox Multilingual](https://huggingface.co/ResembleAI/chatterbox), which copies the sound of Kokoro voices | MIT, Apache 2.0 |
| `tools/sounds/sources/*.ogg`, and `modules/renderer-gl/src/main/resources/sounds/*.ogg` mixed from them by `tools/sounds/generate.py` | Recordings by rubberduck from OpenGameArt: [100 CC0 SFX #2](https://opengameart.org/content/100-cc0-sfx-2) (`sfx100v2_*`) and [100 CC0 metal and wood SFX](https://opengameart.org/content/100-cc0-metal-and-wood-sfx) | CC0 1.0 |

Chatterbox puts an inaudible watermark into the speech, which marks it as generated. No voice imitates a real person on
purpose.

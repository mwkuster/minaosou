# Reading example sentences aloud

minaosou can read a lesson's example sentences aloud. It does not speak
itself: it runs the command set as `tts_command` in
`~/.config/minaosou/config`, hands it the sentence on standard input, and
plays whatever audio the command writes to standard output with
`audio_player`. Each sentence is spoken once and kept in
`~/.cache/minaosou/speech/`, so a slow engine is waited for only the first
time. Without `tts_command` the feature is off.

On a lesson card's **Examples** section the sentences are numbered; press
`1`–`9` to hear one.

Any engine will do, as long as a command can turn text into audio. The script
here uses voicebox.

## voicebox in Docker

[voicebox](https://github.com/jamiepine/voicebox) is a local speech studio
bundling several engines; Kokoro and Qwen3-TTS among them speak Japanese, and
both are Apache-2.0-licensed.

1. Start it:

   ```bash
   git clone https://github.com/jamiepine/voicebox
   cd voicebox
   sudo systemctl enable --now docker
   docker compose up -d --build        # CPU
   # AMD GPU (needs ROCm drivers on the host):
   # docker compose -f docker-compose.yml -f docker-compose.rocm.yml up -d --build
   ```

   It listens on `http://127.0.0.1:17600` (the container's 17493, published
   to localhost only).

   With an AMD GPU, check that it was found: `docker logs voicebox | grep GPU:`
   should name your card, not "CPU only". If it says CPU, look at
   `docker exec voicebox python -c "import torch; print(torch.__version__)"`:
   `+cu…` instead of `+rocm…` means the image ended up with the NVIDIA build of
   PyTorch -- voicebox's ROCm build lets its requirements replace the ROCm one
   with a newer CUDA one. Pinning the ROCm `torch`/`torchaudio` with a pip
   constraints file in the Dockerfile's ROCm step fixes it. With an extra
   integrated Radeon, give the container only the discrete GPU's render node
   and set `HSA_OVERRIDE_GFX_VERSION` for its family (11.0.0 for RDNA3).

2. Download the engine once, in voicebox's own interface (Models) or with its
   API; voicebox refuses to speak with an engine that is not downloaded yet,
   and the script passes that message on.

3. Install the script and pick a Japanese voice:

   ```bash
   install -m 755 contrib/tts/voicebox.sh ~/bin/minaosou-voicebox
   minaosou-voicebox --voices     # what this server offers
   printf '学校へ行く。' | minaosou-voicebox | mpv -   # try it
   ```

   The default is Qwen3-TTS (engine `qwen_custom_voice`, "Qwen CustomVoice"
   in voicebox's Models) with its Japanese voice `Ono_Anna`; on an RX 7900 it
   reads a five-second sentence in about three and a half. Kokoro is smaller
   and sounds flatter; to use it, download it and name engine and voice in
   `tts_command`:

   ```
   tts_command=VOICEBOX_MODEL=kokoro VOICEBOX_VOICE=kokoro:jf_nezumi ~/bin/minaosou-voicebox
   ```

4. Check it outside minaosou with `contrib/tts/test-tts.sh`: it reads
   `tts_command` and `audio_player` from your config, checks that voicebox is
   up and on which device, then reads a few sentences aloud and times them
   (`--no-play` to skip the sound, or pass your own sentence).

5. Set it in minaosou: `tts_command=~/bin/minaosou-voicebox` in the config,
   or under Settings ("Read sentences aloud with").

## On a Mac

Two ways, both with `audio_player=afplay` (built in; mpv from Homebrew works
too).

**macOS's own voices** -- nothing to install, instant, offline:

```bash
install -m 755 contrib/tts/macos-say.sh ~/bin/minaosou-say
minaosou-say --voices                    # the Japanese voices installed
printf '学校へ行く。' | minaosou-say > /tmp/t.aiff && afplay /tmp/t.aiff
```

```
tts_command=~/bin/minaosou-say
audio_player=afplay
```

It speaks with Kyoko by default; `SAY_VOICE=Otoya` (in front of the command
in `tts_command`) gives the male voice. More natural voices can be downloaded
in System Settings → Accessibility → Spoken Content → System Voice → Manage
Voices; `SAY_RATE` sets the speed in words per minute.

**voicebox's macOS app** -- the same engines as above (Qwen3-TTS with
`Ono_Anna`), run through Apple's MLX on Apple Silicon. Install the app from
the voicebox releases, download Qwen CustomVoice in it, and use the same
script with the app's address, which is 17493 rather than Docker's 17600:

```
tts_command=VOICEBOX_URL=http://127.0.0.1:17493 ~/bin/minaosou-voicebox
audio_player=afplay
```

The script needs `jq` (`brew install jq` if `jq` is not found).

`test-tts.sh` works on macOS as on Linux.

## Writing your own

A `tts_command` reads UTF-8 text on standard input, writes audio in any
format `audio_player` can play to standard output, and exits 0. On failure it
exits non-zero and says why on standard error; minaosou shows the first line.
Changing the command (or its voice) starts a fresh set of recordings.

If the engine you use asks for a credit (VOICEVOX's voices do, for example),
that is between you and its terms; minaosou only plays what the command
produces.

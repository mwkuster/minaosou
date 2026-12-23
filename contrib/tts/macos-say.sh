#!/bin/sh
# Read Japanese text aloud with macOS's own voices -- a tts_command for
# minaosou on a Mac. Nothing to install.
#
#   tts_command=~/bin/minaosou-say
#   audio_player=afplay
#
# minaosou passes the sentence on standard input; this writes the audio
# (AIFF) to standard output, which minaosou caches and plays.
#
# Settings, as environment variables (put them in front of the command in
# tts_command to change them):
#   SAY_VOICE   the voice (default Kyoko; Otoya is the male one). More natural
#               Japanese voices can be downloaded in System Settings ->
#               Accessibility -> Spoken Content -> System Voice -> Manage
#               Voices; `say -v '?' | grep ja_JP` lists the installed ones.
#   SAY_RATE    words per minute (default: the voice's own)
#
#   minaosou-say --voices   lists the installed Japanese voices
set -eu

voice="${SAY_VOICE:-Kyoko}"

case "${1:-}" in
  --voices) say -v '?' | grep -i 'ja[_-]JP' || echo "no Japanese voice installed" >&2; exit 0 ;;
  -h|--help) sed -n '2,20p' "$0" | sed 's/^# \{0,1\}//'; exit 0 ;;
  "") ;;
  *) echo "unknown option: $1 (try --help)" >&2; exit 2 ;;
esac

if ! command -v say >/dev/null 2>&1; then
  echo "say not found -- this script is for macOS" >&2
  exit 1
fi

dir="$(mktemp -d)"
trap 'rm -rf "$dir"' EXIT
out="$dir/speech.aiff"

# `say -f -` reads the text from standard input; -o writes a file instead of
# speaking, its format taken from the .aiff extension.
if [ -n "${SAY_RATE:-}" ]; then
  say -v "$voice" -r "$SAY_RATE" -o "$out" -f -
else
  say -v "$voice" -o "$out" -f -
fi

if [ ! -s "$out" ]; then
  echo "say produced no audio -- is the voice '$voice' installed? (minaosou-say --voices)" >&2
  exit 1
fi
cat "$out"

#!/usr/bin/env bash
# Read Japanese text aloud with a local voicebox server -- a tts_command for
# minaosou.
#
#   tts_command=~/bin/minaosou-voicebox
#
# minaosou passes the sentence on standard input; this writes WAV audio to
# standard output (minaosou caches it and plays it with audio_player).
#
# Settings, as environment variables (put them in front of the command in
# tts_command if you want others than the defaults):
#   VOICEBOX_URL    where voicebox listens  (default http://127.0.0.1:17600,
#                   the port its docker-compose.yml publishes)
#   VOICEBOX_MODEL  engine                  (default qwen_custom_voice, i.e.
#                   Qwen3-TTS; kokoro is lighter but sounds flatter)
#   VOICEBOX_VOICE  voice: a profile name or id, or a preset as
#                   <engine>:<voice>        (default
#                   qwen_custom_voice:Ono_Anna, its Japanese voice; for
#                   Kokoro: kokoro:jf_alpha, jf_gongitsune, jf_nezumi,
#                   jf_tebukuro, jm_kumo)
#
#   minaosou-voicebox --voices   lists the voices the server offers
#   minaosou-voicebox --models   lists the engines
#
# Needs curl and jq. See README.md next to this script for starting voicebox.
set -euo pipefail

url="${VOICEBOX_URL:-http://127.0.0.1:17600}"
model="${VOICEBOX_MODEL:-qwen_custom_voice}"
voice="${VOICEBOX_VOICE:-qwen_custom_voice:Ono_Anna}"

case "${1:-}" in
  --voices) curl -fsS "$url/v1/audio/voices" | jq .; exit 0 ;;
  --models) curl -fsS "$url/v1/models" | jq .; exit 0 ;;
  -h|--help) sed -n '2,27p' "$0" | sed 's/^# \{0,1\}//'; exit 0 ;;
  "") ;;
  *) echo "unknown option: $1 (try --help)" >&2; exit 2 ;;
esac

text="$(cat)"
if [ -z "$text" ]; then
  echo "no text on standard input" >&2
  exit 2
fi

body="$(jq -n --arg model "$model" --arg voice "$voice" --arg input "$text" \
  '{model: $model, voice: $voice, input: $input, response_format: "wav"}')"

out="$(mktemp)"
trap 'rm -f "$out"' EXIT

if ! status="$(curl -sS -o "$out" -w '%{http_code}' \
      -H 'Content-Type: application/json' -d "$body" "$url/v1/audio/speech")"; then
  echo "voicebox is not reachable at $url -- is the container running?" >&2
  exit 1
fi

if [ "$status" != 200 ]; then
  # voicebox answers errors as {"error": {"message": ...}}; say what it said,
  # e.g. that the model still has to be downloaded.
  message="$(jq -r '.error.message // .detail // empty' "$out" 2>/dev/null || true)"
  echo "voicebox: HTTP $status${message:+: $message}" >&2
  exit 1
fi

cat "$out"

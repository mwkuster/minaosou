#!/usr/bin/env bash
# Try minaosou's read-aloud setup without going through a lesson.
#
#   test-tts.sh                  read the sample sentences with tts_command
#   test-tts.sh '学校へ行く。'    read your own sentence
#   test-tts.sh --no-play        make the audio, but do not play it
#
# Uses tts_command and audio_player from ~/.config/minaosou/config, exactly
# as minaosou does: the sentence goes to the command on standard input, the
# audio it writes is played with audio_player. Each sentence is timed, and
# the first failure is reported in the command's own words. Nothing is
# cached, so every run asks the engine afresh.
#
# When tts_command is the voicebox script, it also checks that voicebox is
# up and which device it runs on.
#
# Runs on Linux and macOS (only POSIX tools, plus perl for the timing, which
# macOS ships).
set -uo pipefail

config="${XDG_CONFIG_HOME:-$HOME/.config}/minaosou/config"
play=1
sentences=()
for arg in "$@"; do
  case "$arg" in
    --no-play) play=0 ;;
    -h|--help) sed -n '2,15p' "$0" | sed 's/^# \{0,1\}//'; exit 0 ;;
    *) sentences+=("$arg") ;;
  esac
done
if [ ${#sentences[@]} -eq 0 ]; then
  sentences=(
    "学校へ行く。"
    "彼女は、完成したと同時にその墨絵を真っすぐ立てました。"
    "毎月の鈍器代はいくらですか。"
  )
fi

# The last uncommented line for a key, as minaosou reads it (value trimmed).
setting() {
  [ -f "$config" ] || return 0
  grep -E "^[[:space:]]*$1[[:space:]]*=" "$config" | tail -n 1 \
    | sed -E "s/^[^=]*=[[:space:]]*//; s/[[:space:]]+$//"
}

# Milliseconds since the epoch. Not `date +%s%N`: BSD date, on macOS, has
# no %N.
now_ms() { perl -MTime::HiRes=time -e 'printf "%d\n", time() * 1000'; }

tts="$(setting tts_command)"
player="$(setting audio_player)"

if [ -z "$tts" ]; then
  echo "tts_command is not set in $config -- read-aloud is off." >&2
  exit 1
fi
echo "tts_command:  $tts"
if [ "$play" = 1 ] && [ -z "$player" ]; then
  echo "audio_player is not set: minaosou could make the audio but not play it." >&2
  echo "Set it (e.g. audio_player=mpv --really-quiet), or run with --no-play." >&2
  exit 1
fi
[ "$play" = 1 ] && echo "audio_player: $player"

# voicebox: is it up, and on which device?
if [[ "$tts" == *voicebox* ]]; then
  # The address the command will use: one set in front of it in tts_command
  # (as on a Mac, where the voicebox app listens on 17493), else the Docker one.
  url="$(printf '%s' "$tts" | grep -o 'VOICEBOX_URL=[^ ]*' | tail -n 1 | cut -d= -f2-)"
  url="${url:-${VOICEBOX_URL:-http://127.0.0.1:17600}}"
  if curl -fsS -o /dev/null --max-time 5 "$url/v1/models"; then
    echo "voicebox:     up at $url"
  else
    echo "voicebox:     NOT reachable at $url -- is the container running? (docker ps)" >&2
    exit 1
  fi
  if command -v docker >/dev/null && docker inspect voicebox >/dev/null 2>&1; then
    device="$(docker logs voicebox 2>&1 | grep -o 'GPU: .*' | tail -n 1)"
    echo "device:       ${device:-unknown (no 'GPU:' line in docker logs voicebox)}"
  fi
fi
echo

tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT
failed=0
n=0
for sentence in "${sentences[@]}"; do
  n=$((n + 1))
  out="$tmp/$n.audio"
  start=$(now_ms)
  # Run it the way minaosou does: through the shell, text on stdin.
  if printf '%s' "$sentence" | sh -c "$tts" > "$out" 2> "$tmp/err"; then
    ms=$(( $(now_ms) - start ))
    if [ ! -s "$out" ]; then
      echo "✗ $sentence"
      echo "    the command produced no audio" >&2
      failed=1
      continue
    fi
    kind="$(file -b "$out" | cut -d, -f1)"
    printf '✓ %s\n    %d.%01d s  %s, %s bytes\n' "$sentence" $((ms / 1000)) $((ms % 1000 / 100)) \
      "$kind" "$(wc -c < "$out" | tr -d ' ')"
    if [ "$play" = 1 ]; then
      # shellcheck disable=SC2086  # audio_player is a command line, split on purpose
      $player "$out" || echo "    audio_player failed" >&2
    fi
  else
    echo "✗ $sentence"
    sed -n '1,3s/^/    /p' "$tmp/err" >&2
    failed=1
  fi
done

echo
if [ "$failed" = 0 ]; then
  echo "All $n sentence(s) read aloud. In minaosou, the first play of a sentence takes"
  echo "about this long; replays come from the cache."
else
  echo "Something failed -- see above." >&2
fi
exit "$failed"

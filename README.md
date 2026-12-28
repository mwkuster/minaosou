# minaosou

A terminal client for [WaniKani](https://www.wanikani.com/) — do your kanji and vocabulary reviews and lessons without leaving the command line.

Run `minaosou` and it opens on Home:

```
┌──────────────────────────────── minaosou ────────────────────────────────┐
│ yourname · level 46                                                      │
│                                                                          │
│ ▸ r  Reviews         [ 30 ]  14 due now   next: 2 at 15:07               │
│   l  Lessons         [  5 ]  39 waiting                                  │
│   p  Leech practice  [ 30 ]  12 leeches                                  │
│   s  Schedule                the next 24 hours                           │
│   f  Forecast                your daily load at a lesson pace            │
│   c  Settings                batch sizes, audio, sending                 │
└──────────────────────────────────────────────────────────────────────────┘
  r=reviews  l=lessons  p=leech practice  s=review schedule  ?=all keys
```

A review session looks like this:

```
                                                                                             ⏱ 12:34
┌── Queue ─────────────────────┐ ┌── Current · Apprentice ──────────────────────────────────────────┐
│ 日 (Kanji) [meaning]         │ │                                                                  │
│ 学校 (Vocab) [reading]       │ │  日 — meaning                                                    │
│ 一 (Radical) [meaning]       │ │                                                                  │
│ 日 (Kanji) [reading]         │ │  ┌── Input ──────────────────────────────────────────────────┐  │
│                              │ │  │ sun                                                       │  │
│                              │ │  └───────────────────────────────────────────────────────────┘  │
│                              │ │                                                                  │
│ remaining: 3                 │ │  Enter=submit  Ctrl-o=override  Ctrl-r=requeue                  │
└──────────────────────────────┘ │  Ctrl-a=all info  Ctrl-u=user  Ctrl-v=reviews  Esc=back         │
                                 └──────────────────────────────────────────────────────────────────┘
```

## Features

- Review meanings and readings in a split-pane TUI
- Current SRS stage (Apprentice / Guru / Master / Enlightened / Burned) shown in the question border
- Romaji input converted to hiragana live as you type (`gakkou` → `がっこう`)
- British/American spelling normalisation for meaning answers
- Per-item level, SRS stage, mnemonics, and component breakdowns (Ctrl-a) — kanji info lists vocabulary that uses the kanji; vocabulary info shows the readings and radical composition of each component kanji
- Review schedule for the next 24 hours (Ctrl-v)
- Session timer in the top-right corner, counting up from the start of the session and stopping when the last item is answered
- Optional pronunciation audio via an external player (Ctrl-p), with an opt-in auto-play on a reading question's first appearance (`audio_autoplay`)
- Submits results back to WaniKani at the end of each batch, or — with `submit_as_you_go` — each review as soon as its item is completed; the post-submit list shows the resulting SRS stage per item, with incorrect items highlighted
- Answered reviews survive a lost connection: they are saved before they are sent and retried in the background until WaniKani has them
- Configurable batch size (0 = all available reviews)
- Wrong-answer screen auto-surfaces the relevant mnemonic, flags visually-similar-kanji mix-ups by name, and shows the components that build the answer — component kanji and their meanings/readings for vocabulary, component radicals and their meanings for kanji; scrollable if it doesn't fit
- End-of-session accuracy breakdown by subject type and SRS stage, each row with the average time spent per item
- Workload forecast (`minaosou forecast`): projects the daily review load your lesson pace settles at, measured from what your own burned items actually cost, and solves it backwards for a review budget you set
- Cross-session leech tracking (`minaosou leeches`): lists subjects you keep getting wrong across sessions, and `minaosou leeches --study` lets you drill them in a dedicated practice session that is never submitted to WaniKani
- Colour scheme puts visual focus on the current answer rather than the queue: unselected queue items are dimmed, and the answer input is rendered at full brightness
- Resilient submission: transient network failures (timeouts, dropped connections, 429/5xx) are retried automatically with backoff; a review that still fails to reach WaniKani is saved locally and retried automatically the next time you run `minaosou`, without asking you to answer it again

## Installation

### Pre-built binaries

Download the binary for your platform from the [latest release](https://github.com/mwkuster/minaosou/releases/latest):

- `minaosou-linux-x86_64` — Linux (static, x86-64)
- `minaosou-macos-arm64` — macOS (Apple Silicon)
- `minaosou-windows-x86_64.exe` — Windows (x86-64)

On Linux/macOS, make it executable and put it on your `PATH`:

```bash
chmod +x minaosou-linux-x86_64          # or minaosou-macos-arm64
mv minaosou-linux-x86_64 ~/.local/bin/minaosou
```

On Windows, place `minaosou-windows-x86_64.exe` somewhere on your `PATH`. Use a modern terminal (Windows Terminal) for correct Japanese/wide-character rendering — the legacy console renders kanji poorly.

### Build from source

Requires GHC and Cabal (tested with GHC 9.8, Cabal 3.x; 9.6 also builds).

```bash
git clone https://github.com/mwkuster/minaosou
cd minaosou
cabal build
cabal install
```

Or run directly without installing:

```bash
cabal run minaosou -- [command]
```

### Migrating from kroki

This tool was previously called `kroki`. If you have an existing install, move your config and data to the new location:

```bash
mv ~/.config/kroki ~/.config/minaosou
```

That directory holds your `config`, `leeches.json`, and `pending_reviews.json`. The command is now `minaosou` instead of `kroki`.

## Configuration

Run the interactive setup wizard once to create `~/.config/minaosou/config`:

```bash
minaosou init
```

Or write the file manually:

```
token=<your-wanikani-api-token>
batch_size=10
requeue_after=7
audio_player=mpv --really-quiet
audio_autoplay=false
submit_as_you_go=false
```

| Key | Default | Description |
|---|---|---|
| `token` | — | WaniKani API token (required) |
| `batch_size` | 10 | Reviews per session; `0` = all available. Also applies to `minaosou leeches --study` |
| `requeue_after` | 7 | Positions later to requeue a missed item |
| `audio_player` | — | Command to play audio; URL appended as last argument |
| `audio_autoplay` | false | Auto-play a vocabulary reading's audio the first time it comes up each session |
| `lesson_batch_size` | your WaniKani setting | Lessons per batch in `minaosou lessons` |
| `tts_command` | — | Command that reads a lesson's example sentences aloud: gets the sentence on standard input, writes audio to standard output (played with `audio_player`). Unset, the feature is off. See [contrib/tts](contrib/tts/README.md) |
| `submit_as_you_go` | true | Send each review to WaniKani as soon as its item is completed, instead of all of them at the end of the batch. See [Submitting as you go](#submitting-as-you-go). Also `minaosou study --submit-as-you-go` for a single run |

The token can also be supplied via the `WANIKANI_API_TOKEN` environment variable or the `--token` flag. Priority: `--token` > env var > config file.

## Usage

```
minaosou                        # open Home: everything below, in one place
minaosou study --batch-size 20  # straight into a review session, with a custom batch size
minaosou lessons                # learn the next items WaniKani has waiting
minaosou lessons --count 3      # … three at a time
minaosou whoami                 # show account info
minaosou reviews                # show review schedule for the next 24 h
minaosou leeches                # list subjects tracked as leeches (repeated wrong answers)
minaosou leeches --study        # practice all tracked leeches; never submitted to WaniKani
minaosou forecast               # project the daily review load your pace leads to
minaosou init                   # (re)create config file interactively
```

### Forecasting your review load

Your daily review count is not something you set — it is what your lesson pace and your accuracy add up to. `minaosou forecast` works out what they add up to *for you*.

It reads your own record from WaniKani rather than applying a rule of thumb. Every item that has burned has a finished review count, so the mean of those is what an item has really cost you, ladder and mistakes and all. A per-review miss rate is then fitted to reproduce that cost, and the SRS is walked forward from it — using the stage intervals WaniKani reports, not hard-coded ones — to give the load your current pace settles at:

```
What an item has cost you, lesson to burned
  reviews per item             17.4   (median 13; the gap is the leech tail)
  days per item                 225   (median)
  miss rate per review        23.3%   (answer counts bracket it at 15.5%-25.3%)

At 10 lessons/day, that settles at

  reviews per day               175
  days from lesson to burn      265
  items in circulation        2,651   (92 of them below Guru 1)
```

The projection is shown next to what your account holds today, so you can see whether the load is still climbing towards it or drifting down, and next to a sensitivity table for a miss rate above and below your own.

`--reviews-per-day N` asks the question from the other end — given a load you are willing to sit, what would have to give:

```
To hold 100 reviews/day instead, either

  · 5.7 lessons/day at today's miss rate, or
  · a miss rate of 8.4% (from 23.3%), keeping 10 lessons/day
```

`--lessons N` projects a pace you are considering rather than your measured one, and `--days N` sets the window that measured pace is taken over (default 30). The window matters: a long one averages across any stretch where you were not doing lessons, and reports a pace you are no longer on.

Your history is cached in `~/.config/minaosou/forecast_cache.json`, so only the first run reads it in full (~29 API requests); later runs ask WaniKani for what has changed since and typically cost three. This matters because WaniKani allows 60 requests per minute per account, which a few full sweeps would exhaust. `--refresh` re-reads everything from scratch. The cache holds no credentials — just a fingerprint of your token, so that pointing minaosou at a different account discards it rather than reporting the wrong history.

Two caveats the command states itself: burned items were learned at earlier levels, so they are the easier half of your history and the projection errs optimistic; and WaniKani records misses per question, never per review, so the item-level miss rate is bracketed rather than known exactly — the fitted rate is the one consistent with what your items actually cost.

### Lessons

`minaosou lessons` teaches the items WaniKani proposes next, in WaniKani's own order (by level, then its lesson position within the level), as many at a time as `--count`, `lesson_batch_size` in the config, or the lesson batch size set on WaniKani says, in that order of precedence.

Each item gets a card you page through: what it is made of (radicals, or the kanji of a word with their readings), its meaning with mnemonic and hint, its reading, and examples (the words a kanji appears in, or a word's example sentences). Then the whole batch is quizzed, with the same input and keys as a review. A mistake in the lesson quiz costs nothing and is not tracked as a leech; the item simply comes back until you get it right.

An item is started on WaniKani — moved from your lessons into your reviews — as soon as both its questions are answered right, through the same outbox as reviews, so it survives a dropped connection or quitting half-way. Items you had not finished come back in the next lesson batch.

### Leech tracking

Every wrong answer is recorded locally in `~/.config/minaosou/leeches.json`, since WaniKani's own SRS stage can't tell "just leveled up" from "keeps regressing across sessions." `minaosou leeches` lists tracked subjects sorted by how often they've been missed.

`minaosou leeches --study` starts a normal-looking review session built from that list instead of WaniKani's "available reviews" — worst leeches first, batched by `batch_size` — but it never calls WaniKani's review API. Instead, each practice round replaces a leech's tracked counts: answer it cleanly and it's retired — no longer shown in `minaosou leeches` or drilled by `--study` — while missing it again resets its count to just that round's mistakes rather than piling on older history.

Retiring a leech doesn't erase its record, though: if it ever comes up wrong again in a *real* WaniKani review, it's immediately un-retired and weighted higher than a fresh leech with the same miss count, so a relapsed item gets prioritized for practice sooner than one you're missing for the first time.

### Submission reliability

Reads from WaniKani — the items of a batch, the review schedule, the forecast's history — are retried on transient failures (a dropped connection, a timeout, HTTP 429/5xx): up to four more attempts, half a second apart at first and doubling. A 4xx like an expired token is not retried, since trying again cannot fix it. Sending reviews has its own, more patient retrying, described next.

Reviews are never sent straight from memory. Each one is first written to an outbox file, `~/.config/minaosou/pending_reviews.json`, then sent, and only removed from the file once WaniKani has confirmed it. So whatever interrupts the sending — the connection dropping, the terminal being closed, the machine losing power — the answer is still on disk.

While reviews cannot get through, minaosou keeps trying in the background (after 2s, 4s, 8s … up to once a minute), and you can keep answering. The top-left corner shows how it stands:

```
↑ 12 sent · 3 waiting · WaniKani unreachable, retry in 20s · Ctrl-s=retry now
```

Anything still unsent when you quit is sent at the start of the next `minaosou study`, with the time it was really answered, while that session is already under way. Since an assignment stays "available" on WaniKani until its review lands, an item with a review still in the outbox is left out of the new batch, so you're never asked to re-answer something you already answered.

A review that WaniKani rejects outright is checked against your review queue: if the item is no longer due, an earlier attempt got through and only its confirmation was lost, so it is dropped as recorded. If WaniKani still refuses it for another reason, it stays in the outbox and is tried once more on the next run (or when you press `Ctrl-s`). If it is refused again, it is dropped, with a message, and its item comes up for review again — as long as a review sits in the outbox its item is left out of every batch, so keeping a review WaniKani will never take would mean never being asked that item again.

The outbox file is read one entry at a time. An entry written by a newer version of minaosou that this one does not understand is left in place rather than discarded, and a file that cannot be read at all is moved aside (`pending_reviews.json.unreadable-<time>`) instead of being overwritten.

### Submitting as you go

Each review is sent the moment its item is completed — both questions answered correctly — and the Done screen comes up with the results already in, with nothing to confirm. This is the default since 2.0. With `submit_as_you_go=false`, nothing is sent until you press `Ctrl-s` on the Done screen, and leaving the session before that discards the batch.

What sending as you go gives you:

- **Quitting mid-session keeps what you finished.** Completed items are recorded on WaniKani; only items you had not finished (say, meaning answered but reading still open) come back next time.
- **A large batch no longer waits on the rate limit at the end.** WaniKani takes one review per request and 60 requests a minute, so submitting 80 reviews at once has to pause for most of a minute. Sent as you answer them, they never pile up.

## TUI keybindings

### Home and the other screens

Screens where nothing is typed use plain keys. `?` on any of them lists its keys.

| Key | Action |
|---|---|
| `r` `l` `p` `s` `f` `c` | Open Reviews, Lessons, Leech practice, Schedule, Forecast, Settings (on Home) |
| `↑` / `↓` / `j` / `k`, `Enter` | Choose an entry / a setting, and open or change it |
| `0`–`9`, `Backspace`, `←` / `→` (Home) | Change the batch size of the chosen entry — the number in brackets — for this run; the config file is left as it is |
| `←` / `→` (Forecast) | One lesson a day fewer / more; `0` goes back to your measured pace |
| `d` (Settings) | Back to the default for the selected setting |
| `Esc` / `q` | Back one level (quit on Home) |
| `?` | Keys of this screen |
| `Ctrl-q` | Quit, from anywhere |

Settings are written to the config file the moment you change them, and the run takes them on at once. Home refreshes its counts each time you come back to it.

In a session, `Esc` goes back to Home (or ends the program, when the session was started with `minaosou study`, `lessons` or `leeches --study`); `Ctrl-n` on the Done screen goes straight on to the next batch. Where leaving would drop something -- questions or lesson cards still to go, or a finished batch that has not been submitted -- `Esc` first asks "Leave?" and says what would be lost; only `y` leaves.

### During a review

| Key | Action |
|---|---|
| `Enter` | Submit answer |
| `Ctrl-o` | Override — mark current answer as correct |
| `Ctrl-r` | Requeue — skip for now, no wrong-answer penalty |
| `Ctrl-a` | All-info overlay (level, SRS stage, components, meanings, readings, mnemonics) |
| `Ctrl-p` | Play pronunciation audio (vocabulary, requires `audio_player`) |
| `Ctrl-u` | User info overlay |
| `Ctrl-v` | Review schedule overlay |
| `Ctrl-s` | Retry sending unsent reviews now, instead of waiting for the next automatic attempt |
| `Esc` | Leave the session (back to Home), after asking |
| `Ctrl-q` | Quit |

### "Leave?"

| Key | Action |
|---|---|
| `y` | Leave the session |
| `n` / `Esc` | Stay, with the question and what you typed as they were |

### Lesson cards

| Key | Action |
|---|---|
| `→` / `l` / `Enter` / `Space` | Next section (then the next item; after the last, the quiz) |
| `←` / `h` | Previous section |
| `n` / `b` | Next item / back to the start of this one (again: the one before) |
| `p` | Play pronunciation audio |
| `1`–`9` | Read that example sentence aloud (Examples section, with `tts_command` set) |
| `↑` / `↓` / `j` / `k` | Scroll |
| `Esc` / `q` | Leave the lesson, after asking (nothing has been started yet) |

### Wrong-answer screen

| Key | Action |
|---|---|
| `Enter` | Requeue (counts as wrong) |
| `Ctrl-o` | Override as correct |
| `Ctrl-r` | Requeue without penalty |
| `↑` / `↓` | Scroll (if the mnemonic/hints don't fit) |
| `Esc` | Leave the session, after asking; if you stay, the wrong answer is still there |

### Overlays (all-info, user, reviews)

| Key | Action |
|---|---|
| `↑` / `k` | Scroll up |
| `↓` / `j` | Scroll down |
| `Ctrl-a` / `Ctrl-u` / `Ctrl-v` / `Esc` | Close overlay |
| `1`–`9` | Read an example sentence aloud (all-info overlay of a vocabulary item, with `tts_command` set) |

### Done screen

| Key | Action |
|---|---|
| `Ctrl-s` | Submit batch results to WaniKani (just "finish" in `leeches --study`, never submitted). Once submitted — or with `submit_as_you_go`, where that happens by itself — retry any unsent reviews now |
| `Ctrl-n` | Start next batch (if more reviews are available) |
| `↑↓` / `j` / `k` | Scroll submission details |
| `Esc` | Back to Home (asks first if the batch has not been submitted) |
| `Ctrl-q` | Quit |

## License

GPL-3.0-only — see [LICENSE](LICENSE).

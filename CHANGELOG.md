# Revision history for minaosou

## 2.1.1 -- 2026-12-28

* **`Esc` asks before it leaves a session.** Where leaving would drop something -- questions or lesson cards still to go, or a finished batch that has not been submitted -- `Esc` (and `q` on a lesson card) now opens a "Leave?" window that says what would be lost: `y` leaves, `n` or `Esc` stays, and nothing else does anything, `Enter` included. A session whose batch has been submitted is still left with a single `Esc`.
* `Esc` on the wrong-answer screen no longer puts the question back as though it had not been answered, with no miss recorded. It asks "Leave?" like everywhere else, and staying comes back to the wrong answer. To take a wrong answer back there are `Ctrl-o` (it was right) and `Ctrl-r` (ask again later, no penalty), as before.
* Keys typed while pronunciation audio or a sentence read aloud was playing could go missing, `Esc` included, so that a session seemed to have frozen; a `p` or a space among them paused the player, which then stayed and went on taking keys. The audio player was started on minaosou's own terminal, and a player that reads its terminal -- mpv does -- took the keystrokes. It is now started without a terminal. A finished player also no longer stays behind as a dead process until minaosou exits.
* Leaving a leech practice round with `Esc` while it was still loading no longer skips that round for the rest of the run. Home also no longer answers "No leeches to practise" right after such an `Esc`, or after a full pass through the leeches: practice starts again from the list as it then stands.
* `Ctrl-v` in a session opens the review schedule at once and fetches it in the background. It used to hold the whole screen still until WaniKani answered or the retries ran out.
* On the Forecast screen, `←`/`→` step from the pace the report shows, also when that is the assumed 10 lessons a day (no lessons started in the last 30 days); they used to jump to 2.
* `r` on the Schedule and Forecast screens no longer starts a second fetch while one is under way.
* The review schedule is one table in `minaosou reviews`, on the Schedule screen and in the `Ctrl-v` overlay. The Schedule screen now shows the date rather than the weekday, and the header lines up with its columns.
* Fetching a batch asks for the subjects it refers to in two requests instead of up to four.

## 2.1.0 -- 2026-12-23

* **Example sentences in the all-info overlay.** `Ctrl-a` on a vocabulary item now ends with its example sentences and their translations, as on the lesson card, and with `tts_command` set, `1`–`9` reads one aloud -- in reviews and leech practice too.
* **Read-aloud on a Mac.** `contrib/tts/macos-say.sh` is a `tts_command` that uses macOS's own Japanese voices (Kyoko, Otoya, or any you download), with nothing to install; `contrib/tts/README.md` also covers voicebox's macOS app. `test-tts.sh` now runs on macOS too.

## 2.0.1 -- 2026-12-22

* On quitting, minaosou now waits until the outbox file shows that a review or lesson went through, not only until it did. In rare cases a confirmed item could stay in the file and be sent again on the next run (where WaniKani turned it away as already recorded).

## 2.0.0 -- 2026-12-22

The two big additions are lessons and a home screen; reviews, lessons, leech practice, the schedule, the forecast and your settings are now all reachable from one place.

* **Lessons.** `minaosou lessons` teaches the items WaniKani proposes next, in its own order: each on a card you page through (composition, meaning, reading, examples), then a quiz on the batch. An item is started on WaniKani as soon as you have answered it right, through the same outbox as reviews, so nothing learned is lost to a dropped connection. Mistakes in a lesson quiz cost nothing and are not tracked as leeches. The batch size is your WaniKani setting unless `lesson_batch_size` or `--count` says otherwise.
* **A home screen.** `minaosou` on its own now opens Home: Reviews, Lessons, Leech practice, Schedule, Forecast and Settings, each showing what is waiting. Every entry opens a screen, `Esc` goes back one level, `Ctrl-q` quits from anywhere, and `?` lists a screen's keys. Home refreshes its counts each time you come back to it. `minaosou study`, `lessons` and `leeches --study` still start straight in a session, and the plain-text commands (`reviews`, `leeches`, `forecast`, `whoami`) are unchanged.
* **Reviews are sent as you complete them, by default.** Leaving a session now takes you back to Home rather than out of the program, and that is only safe when what you answered is already on its way. `submit_as_you_go=false` keeps the old end-of-batch behaviour.
* **The forecast as a screen.** The Forecast screen shows the same report as `minaosou forecast`, and the arrow keys change the lesson pace it is worked out for, so you can see the daily load move.
* **Settings as a screen.** Batch sizes, requeue distance, audio and sending can be changed in place; each change is written to the config file at once, keeping its comments and any keys minaosou does not know. Writing the file also makes it readable by you alone.
* **Example sentences read aloud, if you want them.** Set `tts_command` to a command that turns text into audio, and the numbered sentences on a lesson card's Examples section can be heard with `1`–`9`. Each sentence is made once and cached. `contrib/tts/voicebox.sh` does it with a local [voicebox](https://github.com/jamiepine/voicebox) in Docker. Without `tts_command`, nothing changes.
* **Batch sizes on Home.** Reviews, Lessons and Leech practice show their batch size next to them, filled in from your settings. Type a number or use `←`/`→` on the chosen entry to take a different size this time, without touching the config file.
* Japanese text wraps at the edge of the screen instead of running off it: a sentence is broken between its characters, never before closing punctuation or small kana.
* Subjects are fetched once per run rather than again for every batch.

## 1.4.0 -- 2026-12-20

Mostly groundwork: the code was rearranged for what comes next (learning new items, and a home screen), which changes nothing you see. The fixes below came out of going through it.

* **A dropped connection is now retried when reading from WaniKani.** Fetching a batch, the review schedule or the forecast's history was meant to retry on a failed connection and never did -- the check that decides whether to retry was looking for the error in a form it never arrives in -- so a single network blip ended the command with an error. It now tries up to four more times. Retries also wait their turn in the rate limit, which they used to skip.
* **A review WaniKani keeps refusing no longer blocks its item for good.** A refused review stayed in the outbox indefinitely, and an item with a review in the outbox is left out of every batch (it is still "due" on WaniKani and must not be asked twice) -- so that item could never be reviewed again without editing the file by hand. A review is now tried once more on the next run, and if it is refused again it is dropped, with a message, and the item comes back.
* **An outbox file that cannot be read is no longer overwritten.** If `pending_reviews.json` did not parse as a whole, it was treated as empty and replaced by the next review saved. It is now read entry by entry: entries this version does not understand are kept in place, and a file that is not readable at all is moved aside.
* **`Esc` works while a synonym is being added.** "Adding synonym…" ignored every key until WaniKani answered, which on a bad connection could be a long time. `Esc` now goes back to the wrong-answer screen without waiting; the synonym is still recorded when the answer arrives.
* **Adding a second synonym to an item in a later batch no longer drops the first.** The list of your synonyms was fetched once per run, so a synonym added in one batch was missing when the next batch sent WaniKani the complete new list for the same item.
* `minaosou leeches` lines its columns up when an item's name contains kanji.
* A study session starts one request sooner: it no longer fetches a review schedule before you ask for it.
* The release workflow runs the test suite before building binaries.

## 1.3.0 -- 2026-12-02

* **Reviews can be sent as you answer them.** With `submit_as_you_go=true` in the config (or `minaosou study --submit-as-you-go` for one run), each review goes to WaniKani the moment its item is completed, and the Done screen comes up with the results already in. Quitting part-way then keeps the items you finished instead of discarding the batch, and a large batch no longer stops at the end to wait out WaniKani's rate limit. Off by default: without it, nothing is sent until you press `Ctrl-s`, as before.
* **An answered review is saved before it is sent.** Every review is now written to the outbox file (`pending_reviews.json`) first and removed only once WaniKani has confirmed it, in both modes. Previously a review was saved only after sending it had failed, so a crash or a closed terminal in the middle of a submission could lose it. The file is also synced to disk, and a failure to write it is shown rather than ignored.
* **A lost connection no longer ends the sending.** Unsent reviews are retried in the background -- after 2s, 4s, 8s, up to once a minute -- while you carry on, and `Ctrl-s` retries at once. The top-left corner shows what has been sent and what is waiting (`↑ 12 sent · 3 waiting · WaniKani unreachable, retry in 20s`). Reviews left over from an earlier run are now sent in the background while the session starts, instead of holding it up.
* **You can quit while a submission is in flight.** The Done screen used to ignore every key until submitting had finished, which on a hanging connection could be minutes. `Esc` now quits; whatever had not gone out is in the outbox and is sent next run.
* A review WaniKani rejects because of its timestamp is sent again without one, instead of failing until the next run.

## 1.2.5 -- 2026-11-20

* **Loanword readings can be typed in romaji.** Readings with the small-vowel kana of katakana-style words had no romaji spelling, and the unmatched letter was silently dropped: `efferutou` came out as えっえるとう instead of えっふぇるとう, so the right answer was marked wrong. Romaji input now covers `fa`/`fi`/`fe`/`fo`/`fyu`, `she`/`che`/`je`, `thi`/`dhi` (てぃ/でぃ), `twu`/`dwu` (とぅ/どぅ), `wi`/`we` and the `v` row (ゔ), spelled the way WaniKani's own input spells them. `ti` and `tu` give ち and つ, as `di` and `du` already gave ぢ and づ.

## 1.2.4 -- 2026-10-17

* **Submitting a large batch shows its progress.** WaniKani accepts one review per request and at most 60 requests a minute, so a batch of more than about 50 reviews has to stop and wait out the rate limit -- up to a minute per further 50 -- while the screen showed nothing but `Submitting to WaniKani…`, looking hung. The banner now counts the reviews sent (`50/80`) and, while the rate limit is holding them back, counts down to when sending resumes (`rate limit, resuming in 42s`). The wait itself is WaniKani's and is unchanged.

## 1.2.3 -- 2026-10-09

* **A hyphen in a romaji reading is the long-vowel mark ー.** Typing `cha-han` now gives ちゃーはん, live and on submission. Previously the `-` was dropped before conversion, and -- worse -- an answer containing one was not treated as romaji at all, so it was compared as the literal ASCII string and marked wrong with no way to type the reading correctly.

## 1.2.2 -- 2026-10-07

* **A fast clock no longer rejects every review you submit.** Submissions carried a `created_at` stamped from the local clock, and WaniKani validates that against its own, refusing anything in the future with `created_at must be in the acceptable time range` (HTTP 422). A machine running even a few seconds ahead -- after a suspend, or a stretch without an NTP exchange -- therefore failed its entire batch, every item at once. A review being submitted now no longer names a time at all, so WaniKani stamps it; a review resubmitted from an earlier session still carries the time it was really answered, since that is what the next review is scheduled from, unless that timestamp is too recent to trust.

## 1.2.0 -- 2026-08-19

* **`minaosou forecast`.** Projects the daily review load your lesson pace settles at, from what your own account has actually cost. It measures the reviews your burned items really took (the SRS ladder as you have walked it, not as a table says it should go), fits a per-review miss rate to that, and reports the resulting reviews/day, time from lesson to burned, and items in circulation -- next to what your account holds today, so you can see which way the load is drifting. `--reviews-per-day N` solves the question backwards: the lesson pace, or the accuracy, that would hold the load at N. Stage intervals come from WaniKani's `spaced_repetition_systems` endpoint rather than being hard-coded.
* **Session accuracy on the end screen.** The summary shown before you submit now reports the share of items you got right (`accuracy: 85.0%  (17/20 items)`). It counts items, not answers: an item you missed twice before getting it right still counts once, and both of its questions have to be clean for it to count as correct -- the same tally the clean/missed breakdown underneath is grouped from. An overridden answer is not a miss. The figure is coloured for how the session went: green from 80%, yellow from 60%, red below.
* **`forecast` caches your history locally.** A full sweep is ~29 requests against WaniKani's 60-per-minute budget, so running it three times in a minute used to fail with a rate-limit error (the in-process limiter cannot see what an earlier run already spent). Runs now carry WaniKani's `data_updated_at` watermark and ask only for what changed since, which takes a repeat run from ~29 requests and 7 seconds down to 3 and about one. `--refresh` forces a full re-read. A rate limit that does happen is now reported as such, instead of dumping a raw HTTP exception.
* **`minaosou --version`.** Reports the version the binary was built from, so a downloaded release can be told apart from a local build. Developed as 1.1.1, which was never released on its own.

## 1.1.0 -- 2026-08-15

* **Session timer.** The top-right corner counts up from the start of a study session (`MM:SS`, `H:MM:SS` past the hour) and stops when the last item is answered, so what it shows afterwards is how long the reviews took.
* **Time per item.** The end-of-session breakdown reports the average time spent per item overall, and per row in the by-type and by-SRS-stage tables. An item's time covers both its questions, any wrong-answer screens and overlays, and each requeued retry.
* **Radical composition in the all-info overlay.** For a vocabulary item, each component kanji now lists the radicals it is built from — glyph and name — underneath its readings, so Ctrl-a shows the whole chain radical → kanji → vocabulary in one place.

## 1.0.0 -- 2026-07-30

* **Renamed: `kroki` → `minaosou`.** The command, package, repository, and config directory are all now `minaosou` (見直そう, "let's review"). The old name collided with the well-known [kroki.io](https://kroki.io) diagram tool; this is otherwise the same application.
  * **Migrating from kroki:** move your config and data with `mv ~/.config/kroki ~/.config/minaosou` (it holds `config`, `leeches.json`, and `pending_reviews.json`). The command is now `minaosou` instead of `kroki`.
* First release under the new name; no functional changes from 0.9.9.

_Entries below were released under the old name, `kroki`._

## 0.9.9 -- 2026-07-30

* The release pipeline now also builds a Windows (x86-64) binary, alongside Linux (static, x86-64) and macOS (arm64); the README points at the pre-built binaries on the releases page.
* Reworded the project description: "a WaniKani review client" (previously "minimal").

## 0.9.8 -- 2026-07-30

Two bug fixes.

* **Answered reviews are no longer lost when the network drops mid-session.** If the connection failed while submitting, an internal check for already-recorded reviews (itself a network call) could throw before the failed reviews were saved for retry, so they were silently dropped — neither submitted nor queued. Failed reviews are now always persisted and automatically resubmitted on the next run.
* **Text containing kanji/kana no longer clips at the right edge.** Wrapping measured width by character count, so every wide character pushed a line one cell past the pane and the terminal cut it off (a trailing kanji becoming `…`, a letter vanishing). Wrapping now measures true terminal display width.
* Release workflow: bumped GitHub Actions off the deprecated Node 20 runtime.

## 0.9.7 -- 2026-07-27

### Answer acceptance
* kroki now accepts every meaning WaniKani accepts: whitelisted auxiliary meanings and your own study-material synonyms are recognised. Previously a legitimate answer could be marked wrong, requeued, and even submitted to WaniKani as incorrect
* Add a meaning synonym to WaniKani directly from a wrong-answer screen — `Ctrl-y` on a meaning question opens an editable field; on success the synonym is accepted for the rest of the session and the item counts correct
* Romaji input: `nn` now commits a single ん (matching WaniKani/wanakana), so `zennin` and `zen'in` both give ぜんいん; write ん before a な-row syllable as `on'na`/`onnna`
* More British/American spelling normalisation (e.g. `neighbourhood`)

### Leech tracking
* Cross-session leech tracking: items you miss are remembered across sessions and surfaced in the all-info overlay (`Ctrl-a`) as "Missed before"
* New `kroki leeches` command lists tracked leeches worst-first; `kroki leeches --study` drills them without submitting to WaniKani. Missing a leech in practice raises its score; a clean round retires it; a relapse in a real review is weighted higher

### Learning aids
* Wrong-answer screen auto-surfaces the relevant mnemonic, flags visually-similar-kanji mix-ups by name, and shows component breakdowns (component kanji readings/meanings for vocabulary, radicals for kanji)
* Optional auto-play of reading audio on a vocab reading question's first appearance (opt-in `audio_autoplay`)
* End-of-session breakdown by SRS stage and subject type; rebalanced TUI colours/contrast

### Reliability
* Failed review submissions are retried automatically with backoff and, if still unsent, persisted and resubmitted on the next run instead of being lost; already-recorded reviews are not retried
* API calls are rate-limited to stay within WaniKani's request budget on large batches
* Error messages now report the actual HTTP status / network cause instead of a generic string
* `kroki init` no longer fails when a config already exists, and the config file (which holds your API token) is written with owner-only permissions

## 0.9.6 -- 2026-05-17

* All-info overlay (Ctrl-a): kanji subjects now list visually similar kanji, with their readings and meanings
* `kroki <command> --help` now also lists the global `--token` option, so every option a command accepts is shown

## 0.9.5 -- 2026-05-02

* `Enter` now also closes the all-info overlay (Ctrl-a), alongside Ctrl-a and Esc
* Wrong-answer feedback lines wrap when the list of accepted answers is long
* Ctrl-a on a fresh question (no input typed yet) now opens the all-info overlay for the just-answered subject, so you can review what you just got right or wrong before starting the next one

## 0.9.4 -- 2026-04-26

* TUI no longer freezes during review submission: POSTs run on a background thread, with a "Submitting…" banner and input blocked until the result arrives
* Submissions run in parallel (capped at 50 in-flight) to keep wall-time short on large batches without breaching WaniKani's 60 req/min limit
* Refactor: `src/Tui.hs` split into `Tui.State`, `Tui.Draw`, and `Tui.Event` submodules behind a thin facade

## 0.9.3 -- 2026-04-25

* All-info overlay (Ctrl-a): kanji subjects now list the vocabulary that uses them; vocabulary subjects show the accepted readings of each component kanji
* Fix duplicate hour label in the review schedule overlay (Ctrl-v)

## 0.9.2 -- 2026-04-12

* Release workflow: fix Linux static build by dropping `gmp-static`; grant `contents: write` so binaries upload to GitHub releases

## 0.9.1 -- 2026-04-12

* Add GitHub Actions release workflow producing static Linux x86-64 and macOS arm64 binaries on `v*` tags

## 0.9.0.0 -- 2026-04-12

* SRS stage shown in question border (`Current · Apprentice`) and in the Ctrl-a info overlay
* Post-submission list shows the resulting SRS stage per item (`→ Guru`)
* Subject level shown in Ctrl-a info overlay
* British/American spelling normalisation for meaning answers (including `-ourable`/`-ourite` suffixes)
* Pronunciation audio playback via configurable external player (Ctrl-p)
* Review schedule overlay for the next 24 hours (Ctrl-v)
* Romaji→hiragana live conversion during reading input
* Full WaniKani review flow: fetch → study → submit

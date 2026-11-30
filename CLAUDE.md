# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Build and Run

```bash
cabal build
cabal run minaosou            # starts a study session (default)
cabal run minaosou -- --help
cabal run minaosou -- whoami
cabal run minaosou -- reviews
cabal run minaosou -- study --batch-size 5
cabal run minaosou -- forecast --lessons 10 --reviews-per-day 100
```

Token resolution order: `--token` flag → `WANIKANI_API_TOKEN` env var → `~/.config/minaosou/config`

Config file format (`~/.config/minaosou/config`):
```
token=<your-api-token>
batch_size=10
requeue_after=7
audio_player=mpv --really-quiet
submit_as_you_go=false
```

`submit_as_you_go` (also `study --submit-as-you-go`) sends each review as its item is completed instead of at the end of the batch; see "Review delivery" below.

`audio_player` is optional. If set, Ctrl-p plays the WaniKani pronunciation audio during reading questions (vocabulary only). The URL is appended as the last argument to the command.

Run tests: `cabal test`

## Architecture

This is a WaniKani (kanji/vocabulary SRS) CLI+TUI app. The study flow:
1. `Main.hs` parses args, loads config, resolves token
2. For `study`: fetch available assignments from API → fetch subject details → run interactive TUI → optionally submit results back to WaniKani

### Modules

- **`Api.hs`** — WaniKani REST API client (`req` library). Fetches users, summaries, assignments, subjects; submits reviews. Subjects are batch-fetched in chunks of 100.
- **`Cli.hs`** — `optparse-applicative` command/option definitions (`WhoAmI`, `Reviews`, `Study`, `Leeches`, `Forecast`, `Init`).
- **`Config.hs`** — Simple key=value config file parser for `~/.config/minaosou/config`.
- **`ForecastCache.hs`** — Local cache of the two bulk collections `forecast` reads, with `updated_after` incremental refresh. See "Forecasting" below.
- **`Srs.hs`** — Pure workload model behind `minaosou forecast`: the SRS ladder as an absorbing Markov chain. See "Forecasting" below.
- **`PendingReviews.hs`** — The on-disk review outbox (`pending_reviews.json`) and the `created_at` rule for a retry.
- **`SubmitWorker.hs`** — Background delivery of reviews: outbox, retry/backoff, 422 handling. The only writer of the outbox. See "Review delivery" below.
- **`Romaji.hs`** — Romaji→hiragana converter (longest-match-first lookup table). Handles consonant doubling, palatalized sounds, etc. Used by `Tui.normReading`.
- **`Tui.hs`** — `brick`-based interactive study session. Manages a queue of questions (`QMeaning`/`QReading`), tracks per-subject progress, and produces `Submission` records. Modes: Normal → WrongAnswer → Feedback → ConfirmSubmit → Finished.

### TUI Keybindings
- `Enter` — submit answer
- `Ctrl-o` — override as correct
- `Ctrl-r` — requeue question later (no penalty)
- `Ctrl-a` — show all info overlay (level, SRS stage, components, meanings, readings, mnemonics; for kanji subjects also lists vocabulary that uses the kanji and visually similar kanji; for vocab subjects also shows the readings and radical composition of each component kanji); ↑↓/j/k to scroll, Ctrl-a/Esc/Enter to close
- `Ctrl-u` — show user info overlay (username, level, profile URL)
- `Ctrl-v` — show review schedule overlay (next 24h); ↑↓/j/k to scroll, Ctrl-v/Esc to close
- `Ctrl-p` — play pronunciation audio (vocabulary, requires `audio_player` in config)
- `Ctrl-s` — on the Done screen, submit the batch to WaniKani; anywhere else (and on the Done screen once submitted), retry unsent reviews now
- `Esc`/`Ctrl-q` — quit

### Session timer

The top-right corner shows elapsed session time (`⏱ MM:SS`, `H:MM:SS` past the hour). A background thread in `Tui.withTicker` posts a `Tick` event once a second, which updates `stClock` (and polls the review delivery, see "Review delivery"); `stSessionStart` is the wall clock at TUI start. The timer is a row in the layout, not a `Brick` layer — a layer over the corner covers the box border underneath it.

The clock **stops** when the last item leaves the queue: `Tui.Event.accountTime` runs after every key event and calls `freezeClock`, which sets `stSessionEnd` once `stQueue` is empty. Display reads `stSessionEnd` in preference to `stClock`, so ticks after the end are ignored. Freezing on a key event rather than on a `Tick` keeps the stop time at the moment of the last answer.

The same hook charges the interval since `stLastSample` to whichever subject was on screen for it (`chargeTime` → `stSubjTime`), so an item's total covers both its questions, wrong-answer screens, overlays, and requeued retries. The Done screen shows `avg/item:` and an `avg:` column per breakdown row; the per-row denominator counts only subjects that got screen time, so an abandoned session isn't averaged over items it never showed. It deliberately does **not** repeat the session total — the stopped corner timer is already showing it.

### Session accuracy

The Done screen's `accuracy:` line is **items, not answers**: `Tui.State.sessionItemTally` splits `stProgress` into items that came out clean and items missed at least once, and `formatAccuracy` renders the share as `85.0%  (17/20 items)`. The counts above it (`correct:`/`wrong:`) are answer-level and deliberately do not divide into it — a requeued item contributes several answers but one item — which is why the line carries its own `n/N items` fraction. The tally is the same one `drawBreakdown` groups by type and SRS stage, via the shared `missedItem` predicate, so the headline always adds up to the rows below it. An overridden answer is not a miss, so an overridden item counts as clean, matching what gets submitted for it. The line is coloured by `accuracyBand`: green (`ok`) from 80%, yellow (`warn`) from 60%, red (`bad`) below — the thresholds sit in `Tui.State` next to the ratio rather than in the guard that picks the attribute, so they are tested.

### Submitting reviews and `created_at`

WaniKani validates the POSTed `created_at` against **its own clock** and rejects
anything in the future: `{"error":"created_at must be in the acceptable time
range","code":422}`. The same error means "before the assignment's
`available_at`", which is what you get when a review was **already recorded** —
recording it moves `available_at` forward — so a 422 here reads as either "your
clock is fast" or "this one is already in".

A review sent right away therefore carries **no** `created_at` (`Api.reviewBody`
omits the key on `Nothing`) and lets WaniKani stamp it. Sending the local time
instead made one skewed clock fail a whole batch: on 2026-08-24 a machine ~10s
ahead had all 26 reviews rejected, and the identical payload was accepted minutes
later once the clock was corrected.

`PendingReviews.retryCreatedAt` is the exception, and the one rule the worker
applies to every attempt: a review handed over more than `clockSkewMargin` (60s)
ago does pass that time, because WaniKani schedules the next review from
`created_at` and dropping it would push the schedule to the retry. A timestamp
barely in the past is more likely a fast clock than a real answer time, so it is
left out. If a stamped attempt still gets a 422 and the assignment is still due,
`SubmitWorker.decide` blames the timestamp and resends without one.

### Review delivery (`SubmitWorker.hs`)

Every review goes through one path, whichever mode is on. The order is the
whole point: **(1)** `enqueue` writes it to the outbox file, **(2)** the
dispatcher thread POSTs it, **(3)** it is removed from the file once WaniKani
acknowledges. Anything that interrupts 2–3 leaves it on disk, and the next run
starts a worker with the file's contents. A review can go out twice (ack lost),
never zero times — and WaniKani refuses the duplicate itself, since recording
moves the assignment out of the queue. Do not add a path that POSTs a review
without `enqueue`; that was the bug class behind the 2026-07 lost-review
incidents (a network call between "answered" and "persisted").

- **Modes.** With `submit_as_you_go`, `Tui.Event.handOverCompleted` runs after
  every event that can advance the queue and enqueues each item from
  `completedUnsent` (complete = both questions right; nothing can change it
  afterwards, since override and synonym-add happen before completion). When the
  queue empties it calls `startSubmit` itself. Without it, `startSubmit` runs on
  Ctrl-s + confirm. Either way `Main.submitBatch` enqueues *every* review of the
  batch — `enqueue` is idempotent per batch — and `awaitSettled` waits for the
  outcomes. `beginBatch` clears outcomes between batches, because assignment ids
  recur within one long process.
- **Link state.** `Online` sends waves of `defaultWaveSize` (8). A failure that
  may pass (no status, 408, 429, 5xx) makes it `Offline`: one probe at a time on
  `defaultBackoff` (2s doubling to 60s), rotating through the outbox so one
  review that keeps failing cannot block the rest. 401/403 makes it `Halted`
  until Ctrl-s (`retryNow`). Other 4xx set that one review aside (`Refused`):
  kept in the file, not retried this session.
- **422** is ambiguous (see above), so `decide` asks whether the assignment is
  still due: not due → `AlreadyRecorded`, dropped; still due and stamped →
  resend unstamped; still due and unstamped → `Refused`; could not ask → stays
  queued.
- **The worker never calls into the UI.** The TUI polls (`SyncHooks.shPoll` →
  `snapshot` + `outcomes`) on each `Tick` and after its own hand-overs. A push
  design was tried first and dropped: a callback that writes to the Brick
  channel can run on the TUI thread itself (the rate-limit listener fires inside
  whatever thread made the request) and deadlock on a full channel.
- **Partial results.** If the link is down, `awaitSettled` returns early and the
  `SubmitResult` has `srPending > 0`; `resubmitOnceThrough` asks for the result
  again once `snQueued` reaches 0, which is when `stHasMore` gets set.
- **Leech history.** `recordableWrongCounts` covers the whole batch once
  submitted, and otherwise the subjects in `stEnqueued` — an abandoned
  as-you-go session still records the misses of the items it sent.
- **On exit** `Main.farewell` gives in-flight requests up to 15s (`drain`) and
  prints what is still unsent. `Submitting` mode accepts Esc for the same
  reason it is safe everywhere: the outbox already has everything.
- **Not handled:** two `minaosou study` processes at once share the outbox file
  without a lock and can overwrite each other's entries.
- **Tests** (`test/SubmitWorkerSpec.hs`) drive the worker through `Deps` against
  a fake WaniKani. The TUI wiring (`handOverCompleted`, `startSubmit`) has no
  automated test.

### Submission progress and the rate limit

WaniKani has no bulk review endpoint, so a batch is one POST per item through `Api.runApi`'s sliding-window limiter (`requestBudgetPerMinute` = 50). Past the budget, every remaining request waits for the oldest to age out of the window, so submit time is a **staircase** — about one minute per 50 items, not proportional — and no client-side tuning can beat WaniKani's 60/min for a burst. To keep that wait from looking like a hang, the submit callback gets a `SubmitStep -> IO ()` reporter, called with `ReviewPosted` by `SubmitWorker.awaitSettled` for each review that gets an outcome. Rate-limit holds take another route: `Api.withThrottleListener` is wrapped around the whole study run and records the hold in the worker (`noteThrottled`), and `Tui.State.applySync` feeds the polled `snResumeAt` into the banner as a `RateLimited` step — so the countdown covers the worker's requests and the status refresh alike. `Tui.State.submitProgressText` renders `Submitting to WaniKani… 50/80 · rate limit, resuming in 42s`, counted down by the existing `Tick`. `spResumeAt` keeps the latest time and is never cleared, only hidden once past, so a review that was already in flight finishing during the wait doesn't hide the countdown.

### Forecasting (`Srs.hs`, `minaosou forecast`)

`visitsPerStage` computes the expected number of reviews an item spends at each stage before burning; everything else (reviews/day, days to burn, pool sizes) is bookkeeping on top of it. The recursion is forward, not a linear solve: `W s` (visits accumulated climbing s → s+1) only references stages below `s`, because a miss never moves an item forwards.

Inputs are the user's own, in this order of preference:
1. **Stage ladder and intervals** — `Api.getSrsSystem` (`/v2/spaced_repetition_systems`). Not hard-coded; `srsStartingStage`/`srsPassingStage`/`srsBurningStage` parameterize everything.
2. **Cost per item** — `Srs.burnedCohort`: the mean `meaning_correct` over items that have burned. `meaning_correct` *is* the review count (WaniKani records one correct per completed review); verified against the live API, where all 1,143 items that burned with zero misses had exactly 8.
3. **Miss rate** — `Srs.fitUniformFailure` bisects for the uniform per-review rate that reproduces that measured cost. It is *not* read off the answer counts, which can only bracket it (`itemFailureBracket`) since WaniKani records misses per question, never per review.

**`/v2/reviews` returns an empty collection** — WaniKani no longer serves historical review records there (the POST used for submitting still works). That killed the obvious design, a per-stage failure profile from `starting_srs_stage`. `/v2/review_statistics` has only lifetime totals per subject, so a uniform rate is the most the data supports. Don't reach for per-stage rates again without checking that endpoint first.

**Request cost and the cache.** A full sweep is ~29 requests (1 SRS + ~14 pages review_statistics + ~14 pages assignments) against WaniKani's **60/minute per-account** budget. `Api.sentRequests` is a **process-global** MVar, so the sliding-window limiter resets on every invocation and cannot see what a previous `minaosou` process spent — three `forecast` runs in a minute reproducibly returned 429. Fixed by `ForecastCache`: both collections are stored in `~/.config/minaosou/forecast_cache.json` and refetched with WaniKani's `data_updated_at` fed back as `updated_after`, so a repeat run costs 3 requests. `--refresh` forces a full sweep. Verified: cached output is byte-identical to `--refresh` output. If you add another bulk endpoint to this command, cache it the same way.

The wrong-answer penalty (1 stage below passing, 2 from passing up) is the one thing the API does not expose, so `uniformModel` writes it down. It only fixes the exchange rate between miss rate and review count, and since the rate is *fitted* to the observed count, an error there is largely absorbed by the fit.

### Key Types

```haskell
-- Per-subject progress tracking
data Progress = Progress
  { pMeaningOk :: Bool, pReadingNeeded :: Bool, pReadingOk :: Bool
  , pMeaningWrong :: Int, pReadingWrong :: Int }

-- What gets submitted back to WaniKani
data Submission = Submission
  { subAssignmentId :: Int, subWrongMeaning :: Int, subWrongReading :: Int }

-- SRS stage category (Initiate/Apprentice/Guru/Master/Enlightened/Burned).
-- Assignment carries the current SRS stage; the post-review stage is read
-- from the createReview response (rrEndingSrsStage) rather than computed
-- locally, so it can never drift from what WaniKani actually persisted.
-- Subject carries the WaniKani level (subjLevel).
```

Answer normalization: meanings use case-folding + space-collapsing; readings use romaji→hiragana conversion via `Romaji.hs`.

The current SRS stage is shown in the question border (`Current · Apprentice`). After submission, each line in the results list shows the resulting stage (`→ Guru`).

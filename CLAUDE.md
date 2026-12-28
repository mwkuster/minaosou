# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Build and Run

```bash
cabal build
cabal run minaosou            # opens Home (default)
cabal run minaosou -- --help
cabal run minaosou -- whoami
cabal run minaosou -- reviews
cabal run minaosou -- study --batch-size 5
cabal run minaosou -- lessons --count 3
cabal run minaosou -- forecast --lessons 10 --reviews-per-day 100
```

Token resolution order: `--token` flag → `WANIKANI_API_TOKEN` env var → `~/.config/minaosou/config`

Config file format (`~/.config/minaosou/config`):
```
token=<your-api-token>
batch_size=10
requeue_after=7
audio_player=mpv --really-quiet
submit_as_you_go=true
lesson_batch_size=5
```

`submit_as_you_go` (default **true** since 2.0; `study --submit-as-you-go` forces it on) sends each review as its item is completed instead of at the end of the batch; see "Review delivery" below.

`audio_player` is optional. If set, Ctrl-p plays the WaniKani pronunciation audio during reading questions (vocabulary only). The URL is appended as the last argument to the command.

The player is started by `Speech.playWith`, for pronunciation audio and sentences read aloud alike, with the null device as its input, output and errors, and is waited for in a thread of its own. **Never start a child process on the terminal while the TUI runs.** Until 2026-12-28 the player inherited it, and mpv reads keys from its terminal: with a clip playing, the app got 9 of 20 typed letters and lost the first `Esc`; a `p` or a space that mpv caught paused it, and it then stayed and kept taking keys -- which looks exactly like a frozen session whose clock still runs. Each finished player was also left as a zombie.

Run tests: `cabal test`

## Architecture

This is a WaniKani (kanji/vocabulary SRS) CLI+TUI app. The flow:
1. `Main.hs` parses args, loads config, resolves token, dispatches. Plain-text commands (`whoami`, `reviews`, `leeches`, `forecast`, `init`) print and exit.
2. Everything interactive is one brick application, `App.runApp`: bare `minaosou` starts on Home; `study`, `lessons` and `leeches --study` start straight in a session (and leaving it ends the program). See "Application" below.

The package is a **library** (`src/`, everything but the entry point) plus a thin executable (`app/Main.hs`) and a test suite, both of which depend on the library. A new module goes in the library's `exposed-modules`, once.

### Modules

- **`App.hs`** / **`App/State.hs`** — The application: the screen stack, Home, Schedule, Forecast and Settings screens, and running sessions inside it. `App.State` is the pure part (Home's entries and counts, the settings form, the key tables), tested in `test/AppSpec.hs`.
- **`Forecast.hs`** — `forecastReport`, a pure function from the measurements to the lines of the forecast, shared by `minaosou forecast` and the Forecast screen; `loadForecast` fetches through `ForecastCache`. `paceInEffect` is the lesson pace the report is worked out for (asked for → measured → `assumedPace`), and what the Forecast screen's ←/→ step from.
- **`Schedule.hs`** — The review schedule's table as text (`scheduleHeader`, `scheduleRows`), shared by `minaosou reviews`, the Schedule screen and a session's Ctrl-v overlay; the two TUI views draw it through `Tui.scheduleBody`.
- **`Api.hs`** — WaniKani REST API client (`req` library). Fetches users, summaries, assignments, subjects; submits reviews. Subjects are batch-fetched in chunks of 100.
- **`Cli.hs`** — `optparse-applicative` command/option definitions (`WhoAmI`, `Reviews`, `Study`, `Lessons`, `Leeches`, `Forecast`, `Init`).
- **`Config.hs`** — Simple key=value config file parser for `~/.config/minaosou/config`.
- **`ForecastCache.hs`** — Local cache of the two bulk collections `forecast` reads, with `updated_after` incremental refresh. See "Forecasting" below.
- **`Srs.hs`** — Pure workload model behind `minaosou forecast`: the SRS ladder as an absorbing Markov chain. See "Forecasting" below.
- **`Outbox.hs`** — The on-disk outbox (`pending_reviews.json`): entries with a kind (a review, or a lesson to start), read one entry at a time, and the timestamp rule for a retry.
- **`Study.hs`** — What a session needs from outside the TUI: settings, `Env` (which also caches every subject fetched in the run), `prepare` for each `Activity` (fetching a batch into a `Prepared`), submitting, recording; shared by reviews, lessons and leech practice. What differs between reviews and lessons when handing over is a `Flow` (outbox kind, entry builder, wording, "is there more").
- **`SubmitWorker.hs`** — Background delivery of reviews: outbox, retry/backoff, 422 handling. The only writer of the outbox. See "Review delivery" below.
- **`Speech.hs`** — Reading example sentences aloud through the user's `tts_command` (text on stdin, audio on stdout), cached in `$XDG_CACHE_HOME/minaosou/speech/` under an FNV-1a key of command + text, played with `audio_player`. Off unless `tts_command` is set; `Tui.State.readAloud` (via `sentencesOnScreen`: the lesson card's Examples section, or the all-info overlay's item) decides what can be read, and `Tui.Draw.sentencesSection` draws the sentences the same way in both places. `contrib/tts/voicebox.sh` is the reference command.
- **`Romaji.hs`** — Romaji→hiragana converter (longest-match-first lookup table). Handles consonant doubling, palatalized sounds, etc. Used by `Tui.normReading`.
- **`Tui.hs`** — Facade for the `brick`-based study session, which is one screen of `App`: `startSession :: StudyConfig -> SessionData -> IO AppState` builds its state, and the app hands it events (`handleEvent`), draws it (`drawUi`) and reads how it was left (`stLeave`). The state and all its logic are in `Tui.State` (pure, tested), key handling in `Tui.Event`, rendering in `Tui.Draw`. See "Session state" below.

### TUI Keybindings
- `Enter` — submit answer
- `Ctrl-o` — override as correct
- `Ctrl-r` — requeue question later (no penalty)
- `Ctrl-a` — show all info overlay (level, SRS stage, components, meanings, readings, mnemonics; for kanji subjects also lists vocabulary that uses the kanji and visually similar kanji; for vocab subjects also shows the readings and radical composition of each component kanji, and ends with the example sentences, read aloud with 1–9 when `tts_command` is set); ↑↓/j/k to scroll, Ctrl-a/Esc/Enter to close
- `Ctrl-u` — show user info overlay (username, level, profile URL)
- `Ctrl-v` — show review schedule overlay (next 24h); ↑↓/j/k to scroll, Ctrl-v/Esc to close
- `Ctrl-p` — play pronunciation audio (vocabulary, requires `audio_player` in config)
- `Ctrl-s` — on the Done screen, submit the batch to WaniKani; anywhere else (and on the Done screen once submitted), retry unsent reviews now
- `Esc` — leave the session (back to Home), after a "Leave?" wherever leaving would drop something (`y` leaves; `n`/`Esc` stays); `Ctrl-q` — quit the program

### Application (`App`)

State is `Top`: a stack of `App.State.Screen`s (Home, Loading, Schedule, Forecast, Settings, Notice) plus, when one runs, a session (`Run`) on top of it. Esc pops (`back`); an empty stack ends the program, which is how the shortcut commands end when their session is left.

- **Sessions are run, not owned.** `inSession` runs a `Tui` handler on the session's state with `nestEventM`, then looks at `stLeave`: the session only says how it was left (`Back | NextBatch | QuitApp`); the app calls the batch's `pFinish` (leech history, practice bookkeeping) and moves on. Never `halt` inside `Tui` — that would end the whole app.
- **Background work comes back as events.** `Study.prepare` (fetching a batch), Home's counts, the schedule and the forecast run in forked threads (`fetching`) and post `Event`s. A batch result carries the id of its request, as does the `LoadingScreen` waiting for it, and a session's events carry its run id; what no longer matches is dropped — so Esc on a loading screen is safe and a late submit result cannot reach the next session. What is fetched is a `Util.Loadable` (`NotLoaded | Loading progress | Loaded | LoadFailed`); `loadSchedule` and `loadForecast` do nothing while theirs is `Loading`. Do not put a field next to one of these for what belongs inside it (the request id, the progress text).
- **`Study.prepare` must not move the run's state**, because its result may be dropped. Leech practice used to take its round off the queue (`envPractice`) while preparing it, so Esc on the loading screen lost that round for the run; the queue now only moves when a round is finished (`afterPracticeRound`, called from `pFinish`), and an emptied queue is forgotten so the next practice starts again from the leech history.
- **One worker per run.** `Study.withDelivery` wraps the whole app, so reviews and lesson starts keep going out across screens, and the farewell runs once, on exit. The ticker posts `Ticked`; the app polls the worker for the status row and forwards a `Tui.Tick` to the running session.
- **Home entries** open a round of an activity or a screen (`App.State.entryTarget`); the selection is the `HomeEntry` itself (`tHomeSel`), and what an activity is called comes from `activityName` everywhere.
- **Batch sizes on Home** (`App.State.BatchSizes`, `tBatch`), keyed by `Study.Activity`: filled from the run's settings, changed with digits/Backspace/←→ on the selected entry, and applied to that round only (`applyBatch` builds the `Env` passed to `Study.prepare`); never written to the config. Saving in Settings resets them from the new settings. "All there are" is 0 as written and `Study.allItems` as a number to take; `Study.batchLimit`/`batchWritten` are the only two places that convert.
- **Home refreshes its counts when returned to** (`back`/a session being left → `surfaced` → `loadHome`), not on a timer — decided with the user.
- **Settings** writes each change at once with `Config.saveConfigValues` (keeps comments and unknown keys, 0600) and rebuilds the run's `Study.Settings` (`Study.homeSettings`). The token is not on the screen. A yes/no setting carries its default as a value (`BoolField`, from `Config.defaultSubmitAsYouGo`/`defaultAudioAutoplay`, which `Study` reads too) — it was once read off the text the screen shows for it.
- **Keys:** screens without text entry use plain letters; `App.State.keysFor` is the one table per screen that both the hint line and `?` are drawn from. `Tui.verticalStep` is ↑↓/j/k wherever nothing is typed, in the app's screens and the session's alike. Sessions keep their Ctrl-chords.

### Session timer

The top-right corner shows elapsed session time (`⏱ MM:SS`, `H:MM:SS` past the hour). A background thread in `App.withTicker` posts `Ticked` once a second, which the app forwards to the running session as `Tui.Tick`; that updates `stClock` (and polls the review delivery, see "Review delivery"); `stSessionStart` is the wall clock at TUI start. The timer is a row in the layout, not a `Brick` layer — a layer over the corner covers the box border underneath it.

The clock **stops** when the last item leaves the queue: `Tui.Event.accountTime` runs after every key event and calls `freezeClock`, which sets `stSessionEnd` once the quiz is done. Display reads `stSessionEnd` in preference to `stClock`, so ticks after the end are ignored. Freezing on a key event rather than on a `Tick` keeps the stop time at the moment of the last answer.

The same hook charges the interval since `stLastSample` to whichever subject was on screen for it (`chargeTime` → `stSubjTime`), so an item's total covers both its questions, wrong-answer screens, overlays, and requeued retries. The Done screen shows `avg/item:` and an `avg:` column per breakdown row; the per-row denominator counts only subjects that got screen time, so an abandoned session isn't averaged over items it never showed. It deliberately does **not** repeat the session total — the stopped corner timer is already showing it.

### Session state (`Tui.State`)

Three things that used to be one flat record of 41 fields:

- **`Quiz`** (`stQuiz`) — the question-and-answer engine: queue, typed input, per-subject `Progress`, `QuizPhase` (`Asking | WrongAnswer | Feedback | SynonymEntry | SynonymSubmitting`), answer tallies. It knows nothing about batches or WaniKani, which is what lets lessons reuse it. `answer` checks a typed answer; `resolve :: Resolution -> Q -> Quiz -> Quiz` (`Correct | Overridden | Missed | Deferred`) is the one transition. "The quiz is over" is `quizDone` (empty queue) and nothing else — there is no `Finished` mode to disagree with it.
- **`SubmitPhase`** (`stSubmit`) — where the batch stands once the quiz is done: `NotSubmitted | Confirming | InFlight progress previousResult | Settled result | Failed text`. Everything the Done screen shows is derived from it (`submitBanner`, `hasNextBatch`, `shownDetails`, `wasSubmitted`). Do not add a flag next to it; the old code had a banner whose presence meant "submitted", a mode, a progress field and three booleans kept in step by hand.
- **`SessionKind`** (`stKind`) — `Reviews AtEnd | Reviews AsCompleted | LeechPractice | Lessons`; test with `isPractice`/`isLessons`/`deliversAsCompleted`, not by matching in the draw or event code. Wording that differs by kind is a function here too (`detailsHeading`).
- **`Teach`** (`stTeach`) — a lesson batch's cards, `Just` while they are shown and `Nothing` once the quiz begins (and always for reviews). `sections` decides which of `Composition | Meaning | Reading | Examples` an item's card has; paging is `teachForward`/`teachBack`/`teachNextItem`/`teachPrevItem`, all pure and tested. `onScreenSubject` is the item being looked at — the card while teaching, the question after — and is what time is charged to and audio plays for. Card keys are plain letters (no text entry).

The rules are pure functions with tests, and the event handlers only call them: `beginSubmit`, `applySubmitDone`, `applySubmitProgress`, `shouldAutoSubmit`, `shouldResubmit`, `doneCtrlS`, `applySynonymDone`. `initSession` builds the starting state for the program and for the tests alike.

`Tui.Event.handleEvent` takes one `SessionEnv` (the session's `SessionIO` actions plus how to post an event back to it). Dispatch is: overlay open → overlay keys; lesson cards shown → card keys; quiz not done → by `QuizPhase`; quiz done → by `SubmitPhase`. Everything that waits on the network goes through `background` — the Ctrl-v schedule too: `openSchedule` opens the overlay at once on a `Loading` schedule and `applyScheduleDone` fills it in (it used to fetch on the event thread and hold the screen still). The session is left through `askToLeave`/`leaveForNextBatch`/`quitApp`, which only set `stLeave`; `App` acts on it. `askToLeave` is Esc (and `q` on a lesson card) and goes through `Tui.State.requestLeave`: where `leavingLoses` -- the quiz or the cards are not through, or the batch is finished but neither submitted nor handed over -- it only opens the `LeaveConfirm` overlay, and `answerLeave` decides; otherwise it leaves at once. Only `y` says yes. Not Enter, although it confirms a submission: it is pressed all through a session, and a stray Esc followed by the Enter meant for an answer must not be a way out. What the window says would be lost is `leaveWarning`, per `SessionKind`. The wrong-answer screen's Esc goes the same way and leaves the `WrongAnswer` phase standing; until 2026-12-28 it set the phase back to `Asking`, which un-asked the question with no miss recorded -- the user called that not correct. The error and notice lines are drawn by `Tui.Draw.drawMessages` in every view.

### Lessons (`Study.prepare LessonsActivity`)

The queue is `GET /assignments?immediately_available_for_lessons=true`, all of it, each with its level. Lessons already in the outbox waiting to be started, and anything above min(user level, `subscription.max_level_granted`), are left out. Only the levels the first N can come from have their subjects fetched; `Api.lessonOrder` sorts by (level, `lesson_position`, id) — WaniKani's own order — and the first N are the batch (`chooseLessons`). N is `--count`, then `lesson_batch_size`, then the user's `preferences.lessons_batch_size`, then 5.

A lesson session is a `Lessons` session: cards first, then the quiz, and every item handed over as it completes (`deliversAsCompleted`), as an `Outbox.Start` entry → `PUT /assignments/<id>/start`. A 422 on a start is resolved like a review's, by asking whether the assignment is still in the lesson queue. What WaniKani answers to a *duplicate* start is undocumented and has not been observed; if it is not a 422 the entry would be refused twice and dropped, which is harmless for a start but shows a misleading message. `recordableWrongCounts` is `Nothing` for lessons: their misses never reach the leech history.

### Session accuracy

The Done screen's `accuracy:` line is **items, not answers**: `Tui.State.sessionItemTally` splits the quiz's progress map into items that came out clean and items missed at least once, and `formatAccuracy` renders the share as `85.0%  (17/20 items)`. The counts above it (`correct:`/`wrong:`) are answer-level and deliberately do not divide into it — a requeued item contributes several answers but one item — which is why the line carries its own `n/N items` fraction. The tally is the same one `drawBreakdown` groups by type and SRS stage, via the shared `missedItem` predicate, so the headline always adds up to the rows below it. An overridden answer is not a miss, so an overridden item counts as clean, matching what gets submitted for it. The line is coloured by `accuracyBand`: green (`ok`) from 80%, yellow (`warn`) from 60%, red (`bad`) below — the thresholds sit in `Tui.State` next to the ratio rather than in the guard that picks the attribute, so they are tested.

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

`Outbox.retryStamp` is the exception, and the one rule the worker applies to
every attempt: a review handed over more than `clockSkewMargin` (60s)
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

- **Entries.** An `Outbox.Entry` has a kind (`What`: `Review` or `Start`),
  and everything in the worker is keyed by `(Kind, AssignmentId)`. The worker
  does not know what a review is: it moves entries through `Deps.dSend` and
  gets a `Receipt` back. A further kind adds a constructor to `What`, `Kind`
  and `Receipt`, a case in `Study.workerDeps`, and nothing in the worker --
  which is how starting a lesson was added.
- **The file** keeps the name and field names 1.3.0 wrote. It is read one
  entry at a time (`decodeOutbox`): entries this version cannot read are
  carried through every rewrite (`ldForeign`), and a file that is not an
  outbox at all is moved aside (`ldSetAside`) rather than loaded as empty and
  overwritten.
- **Modes.** With `submit_as_you_go`, `Tui.Event.handOverCompleted` runs after
  every event that can advance the queue and enqueues each item from
  `completedUnsent` (complete = both questions right; nothing can change it
  afterwards, since override and synonym-add happen before completion). When the
  quiz is done, `shouldAutoSubmit` has it call `startSubmit` itself. Without it,
  `startSubmit` runs on Ctrl-s + confirm. Either way `Study.submitReviews`
  enqueues *every* review of the batch — `enqueue` is idempotent per batch — and
  `awaitSettled` waits for the outcomes. `beginBatch` clears outcomes between
  batches, because assignment ids recur within one long process.
- **Link state.** `Online` sends waves of `defaultWaveSize` (8). A failure that
  may pass (no status, 408, 429, 5xx) makes it `Offline`: one probe at a time on
  `defaultBackoff` (2s doubling to 60s), rotating through the outbox so one
  review that keeps failing cannot block the rest. 401/403 makes it `Halted`
  until Ctrl-s (`retryNow`). Other 4xx set that one review aside (`Refused`):
  kept in the file, not retried this session.
- **A refused review is dropped at its second refusal** (`maxRefusals`,
  counted in the file as `refusals`), with a message, and its item comes back.
  Keeping it for ever was worse than losing the answer: an assignment with a
  review in the outbox is left out of every batch, so the item could never be
  reviewed again.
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
  `SubmitResult` has `srPending > 0`; `shouldResubmit` has the result asked for
  again once `snQueued` reaches 0, which is when it can say whether there is a
  next batch.
- **Leech history.** `recordableWrongCounts` covers the whole batch once
  submitted, and otherwise the subjects in `stEnqueued` — an abandoned
  as-you-go session still records the misses of the items it sent.
- **On exit** `Study.farewell` gives in-flight requests up to 15s (`drain`) and
  prints what is still unsent. `Submitting` mode accepts Esc for the same
  reason it is safe everywhere: the outbox already has everything.
- **Not handled:** two `minaosou study` processes at once share the outbox file
  without a lock and can overwrite each other's entries.
- **Tests** (`test/SubmitWorkerSpec.hs`) drive the worker through `Deps` against
  a fake WaniKani. The decisions of the TUI wiring are tested as pure functions
  (see "Session state"); what is still untested is the thin `EventM` layer that
  calls them, and nothing here has been run against a real review submission
  by an automated test.

### HTTP retries (`Api.runApi`)

`req`'s own retry is switched off (`plainHttpConfig`). It retried inside the
request, past the rate limiter, and its exception judge is shown the *bare*
http-client exception — the judge this module used to install matched the
`VanillaHttpException`-wrapped form, so a failed connection was never retried
at all. The policy is now `Api.retryingWith`: a slot from the limiter before
**every** attempt, then up to four retries (`retryDelay`: 0.5s doubling) on
`Util.isTransientFailure`. `runApiWith Once` is for the review delivery
(`createReview`, the still-due check), where `SubmitWorker` is the retry
policy. When matching an HTTP exception, go through `Util.httpStatus` /
`isTransientFailure`, which see through both forms.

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
  { subAssignmentId :: AssignmentId, subWrongMeaning :: Int, subWrongReading :: Int }

-- SRS stage category (Initiate/Apprentice/Guru/Master/Enlightened/Burned).
-- Assignment carries the current SRS stage; the post-review stage is read
-- from the createReview response (rrEndingSrsStage) rather than computed
-- locally, so it can never drift from what WaniKani actually persisted.
-- Subject carries the WaniKani level (subjLevel).
```

Answer normalization: meanings use case-folding + space-collapsing; readings use romaji→hiragana conversion via `Romaji.hs`.

The current SRS stage is shown in the question border (`Current · Apprentice`). After submission, each line in the results list shows the resulting stage (`→ Guru`).

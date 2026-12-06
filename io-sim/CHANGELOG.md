# Revision history of io-sim

## next version

### Breaking changes

* `IOSimPOR`: some threads take a different number of steps, e.g. when
  a `timeout` action finishes after the timeout fired (#269).  Replaying
  a `ScheduleControl` recorded with an earlier version might fail with
  "Thread step out of sync", or might not reproduce the same schedule.
* `IOSimThreadId` has two new constructors, `TimerThreadId` and
  `RacyTimerThreadId`: the ids of the threads which `IOSimPOR` runs to fire
  `registerDelay`, `newTimeout` and `threadDelay` timers.
* `IOSimThreadId` is a newtype over a packed encoding, and its four
  constructors, `RacyThreadId`, `ThreadId`, `RacyTimerThreadId` and
  `TimerThreadId`, are bidirectional pattern synonyms with a `COMPLETE`
  pragma.  Code which builds or matches thread ids compiles as before; its
  `Eq`, `Ord` and `Show` agree with the derived ones of the old data type, but
  its `Generic` representation and its hashes are different.  Path elements
  and timer numbers must be in `[-(2^31 - 1), 2^31 - 1]`.
* `IOSimPOR` puts `EventRaces` in the trace only when exploring with
  `explorationDebugLevel` 2 or more, and never in the trace of
  `controlSimTrace`.  Each one held the races as they were after a step, so
  a test which kept the trace kept all of them, which doubled the memory of
  an exploration.  Tests which cut a trace after a number of events now
  cover more steps of the simulation.
* `EventEffect` holds a `Maybe VectorClock`: `IOSimPOR` puts the vector clock
  of a step in the trace only when exploring with `explorationDebugLevel` 2
  or more.  A test which kept the trace kept a vector clock for every step.

### Non-breaking changes

* Fixed `timeout` in `IOSim` and `IOSimPOR`: if the action finished when the
  timeout fired, the timeout exception could be raised after `timeout`
  returned (#269).
* Masking state is correctly restored after an async exception (both IOSim and  IOSimPOR).
* A thread blocked in `throwTo` which is interrupted, e.g. by `killThread`,
  cancels its `throwTo`, as in GHC (both `IOSim` and `IOSimPOR`).  Before,
  the target still received the exception when it unmasked, and the
  interrupted thread was woken up then, even out of an unrelated blocking
  call.
* A `throwTo` which blocks is an interruptible point, as in GHC: if the
  thread has pending async exceptions, and is not `MaskedUninterruptible`,
  one of them is raised, and the target does not receive the exception (both
  `IOSim` and `IOSimPOR`).
* A `throwTo` no longer replaces an async exception which was raised in its
  target, but which the target has not run yet:
  `throwTo tid e1 >> throwTo tid e2` raised only `e2`.  The second `throwTo`
  now blocks until the target can receive it, as in GHC (both `IOSim` and
  `IOSimPOR`).  In `IOSim`, when nested `timeout`s fire at the same time, the
  outer one now wins.
* `IOSimPOR`: `cancelTimeout`, and the cancel action returned by
  `registerDelayCancellable`, only wake up threads blocked in STM, as in
  `IOSim`.  Before, they also woke up a thread which had waited for the
  timeout in an STM transaction, but was blocked in something else by then,
  e.g. in a `throwTo`, which then returned before the exception was
  delivered.
* `IOSimPOR`: the threads which `timeout` forks to throw its exception are
  racy if the timed thread is, as other threads forked by a racy thread are:
  races with their steps are explored, and traces show them as
  `RacyThreadId`s.  In a thread which called `exploreRaces`, e.g. the main
  thread, they now have a lower priority than the timed thread, so the
  default schedule can end differently when the action finishes at the same
  time as the timeout fires.
* `IOSimPOR` explores the race between a `throwTo` and a step which wakes up
  its target, e.g. by writing a `TVar` the target is blocked on.  This can
  multiply the number of explored schedules, e.g. when timeouts fire while
  their actions wait in STM transactions which other threads wake up.
* Added `explorationRacyByLabel` with two combinators
  - `withRacyMainThread` - make all threads part of schedule exploration
  - `withRacyByLabel` - select which threads are part of schedule exploration
    based on thread labels.  For it one must use one of `forkLabelledIO`,
    `asyncLabelled`, `withAsyncLabelled` or similar functions from `MonadFork`
    and `MonadAsync` type classes.
  - `controlSimTrace` now takes the `racyByLabel` callback, when replaying
    a `ScheduleControl` you must use the same `racyByLabel`.
* Added regression tests for `registerDelayCancellable` that check timer cleanup
  when a delay is cancelled or the worker handling a long delay is killed.
* `IOSimPOR` explores the race between interrupting a thread blocked in
  `throwTo`, which cancels its `throwTo`, and the target checking its pending
  async exceptions, when it unmasks, blocks while interruptible, or
  terminates: if the target is first, the exception is raised (or the thrower
  is woken up, if the target terminates).  Before, if the interrupt ran first,
  the other order was never explored.
* `IOSimPOR` explores the race between a `throwTo` and every step of its
  target, except a step which the `throwTo` woke up.  In programs which throw
  a lot, this explores more schedules.  Before, a `throwTo` raced only with
  steps which had an effect, and one of the two orders was never explored
  when a step without effects changed what the exception
  did: when the step entered `mask_`, installed or left a handler, or
  terminated the thread; when it unmasked, or terminated while masked, since
  a `throwTo` which would block raises a pending exception of the thrower
  instead; or when the
  `throwTo` ran first and the step raised the exception, only unwinding to
  a handler.  In particular, when the action of a `timeout`
  finished when the timeout fired, only the timeout was explored.
* `IOSimPOR`: a `registerDelay` or `newTimeout` timer writes its `TVar` in
  a thread of its own, which is racy if the thread which created the timer
  is.  So IOSimPOR explores both orders of the timer firing and, for
  example, a thread reading the `TVar` when its own `threadDelay` ends at
  the same time.  Previously, all timer writes at a deadline were visible
  before any `traceTVarIO` callback ran.  Under `ControlDefault`, timer
  workers run before application threads waking at the same deadline.  Each
  timer now commits separately, so callbacks can run in a different order
  and observe another timer's `TVar` before it is updated.  The thread which
  fires the `n`-th such timer created by the thread with id `is` has id
  `TimerThreadId is n` (`RacyTimerThreadId is n` when racy), the same in
  every schedule.  Traces show it as `Timer [is]#n` (`Timer {is}#n`), with
  label "timer" or "register delay timer".
* `IOSimPOR`: when a `threadDelay` ends, a thread of its own wakes up the
  sleeping thread, and it is racy if the sleeping thread is.  So IOSimPOR
  explores both orders of the wake-up and, for example, a `throwTo` to the
  sleeping thread at the same time: if the `throwTo` comes first, the
  exception interrupts `threadDelay`, which is interruptible even when the
  thread is masked.  Before, the thread was woken up when the time advanced,
  before any thread ran.  This explores more schedules, e.g. when a `timeout`
  fires as its action's `threadDelay` ends.  Under `ControlDefault`, wake-up
  threads run before application threads at that deadline.  The threads which
  wake up the thread with id `is` all have id `TimerThreadId is 0`
  (`RacyTimerThreadId is 0` when racy), and each one runs one step, numbered
  by the step of `is` which called `threadDelay`.  Traces show them as
  `Timer [is]#0` (`Timer {is}#0`), with label "thread delay timer".
* `IOSimPOR`: vector clocks only record the steps since the last time
  advance, which is as far as races go.  Before, every thread which ever ran
  stayed in the clocks, so exploring a program which fires many timeouts
  slowed down quadratically: each fired `timeout` forks a thread to throw its
  exception.  The trace shows the shorter clocks.
* `IOSimPOR` drops finished threads when the time advances.  Before, it kept
  them all, and every step went through them, so a program which forks many
  threads, e.g. one which fires many timeouts, slowed down quadratically.
  `TraceDeadlock` and `TraceMainException` no longer list finished threads,
  as in `IOSim`.

## 1.11.0.0

### Breaking changes

* Removed `EventSayEvaluationError` and `EventLogEvaluationError`.

### Non-breaking changes

* Added `ppSayTrace` which pritty prints `EventSay` which are coming from `say` usage.
* Repository moved to https://github.com/IntersectMBO/io-sim
* Exported `traceMarker`, `traceEvent` from `Control.Monad.Class.MonadEventlog`.
* `say`, `traceM` and `traceSTM` no longer evaluate their arguments to _NF_ or
  _WHNF_.  This is dropped since it introduced a performance regression in
  `io-sim-1.10` on large tests which include `say` used just for debugging
  purposes.

## 1.10.1.0

### Non-breaking changes

* Added `IOSimPOR` `QuickCheck` combinators:
  * `monadicIOSimPOR_`
  * `monadicIOSimPOR`
  * `runIOSimPORGen`
* Support ghc-9.14
* Support QuickCheck-2.18.0.0

## 1.10.0.0

### Breaking changes

* Added `EventEvaluationError`, `EventEvaluationSuccess`
* Added `EventSayEvaluationError`, `EventLogEvaluationError`
* Added `flushEventLog` to `MonadEventLog` instance.

### Non-breaking changes

* `ppSimEventType` (used by `Control.Monad.IOSim.ppTrace` and
  `Control.Monad.IOSim.ppTrace_`): does not fail if `EventThrow` or
  `EventThrowTo` contain a pure exception.  This supports laziness of `throwIO`
  and `throwTo`.
* `say`, `traceM` and `traceSTM` evaluate their arguments (first one to _NF_
  the other two to _WHNF_).  They throw an exception (within the simulator) if
  evaluation fails.  For `say` this makes it behave like `putStrLn` does.
  Previously all would throw a pure exception which would terminate the
  simulator prematurely.  If you want to verify that these calls do not fail,
  you can check for absence of `EventSayEvaluationError` or
  `EventLogEvaluationError`.
* Added `Data.List.Trace.last`
* Although `IOSim` and `IOSimPOR` are pure we use `evaluate` in a few places,
  none of them now catch asynchronous exceptions.
* Added `IOSimPOR` QuickCheck monadic combinators:
  `monadicIOSimPOR`, `monadicIOSimPOR_` and `runIOSimPORGen`.

## 1.9.1.0

### Non-breaking changes

* Reverted rounding of `si-timers` API to microsecond to match `IO` behaviour.
  It may cause surprising issues downstream when time is not advancing as
  expected because of rounding to `0`.

## 1.9.0.0

The version is bumped to `1.9` in sync with `io-classes-1.9`.

### Non-breaking changes

* Added support for unique symbol generation à la `Data.Unique`.
* Removed a misleading internal comment.
* Fixed error handling in `traceResult` so one can combine it (or ather APIs
  which are based on it: `runSim`, `runSimOrThrow`, or `runSimStrictShutdown`)
  with `within` or `discardAfter` from `QuickCheck`.  See the test suite how to
  use `discardAfter` with `IOSim`.
* Round `si-timers` API (`MonadDelay`, `MonadTimer`) to microsecond to match
  `IO` behaviour.

## 1.8.0.1

* Added support for `ghc-9.2`.

## 1.8.0.0

- Provided `MonadTraceMVar`
- Renamed `InspectMonad` to `InspectMonadSTM`
- Support `threadLabel` (`io-classes-1.8`)
- `IOSimPOR`'s `Effect` traces now will correctly show labels on read/written
  `TVars`.
- `Show` instance for `ScheduleMod` now prints `ThreadId`s in a slightly nicer
  way, matching the way those steps would be traced in the `SimTrace`.
- Implement `MonadLabelledMVar` instance for `(IOSim s)`
- `TVarId` is now a sum type with one constructor per `TVar` role, e.g. `TVar`,
  `TMVar`, `MVar` and a few others - except for `TChan`.
- A blocked `takeTVar` is now safe in the presence of exceptions. It will relay
  the value to other waiting threads.
- Faster handling of timeouts and timers by using a more efficient
  internal representation.
- The signature of:
  - `selectTraceEvents'`,
  - `selectTraceEventsDynamic'`,
  - `selectTraceEventsDynamicWithTime'`,
  - `selectTraceEventsSay'` and
  - `selectTraceEventsSayWithTime'`
  is more general.  These functions now accepts trace with any result, rather
  than one that finishes with `SimResult`.
- More polymorphic `ppTrace_` type signature.
- Fixed `tryReadTBQueue` when returning `Nothing`.
- Support ghc 9.12
- Export `Time` from `Control.Monad.IOSim`.

## 1.6.0.0

- Upgraded to `io-classes-1.6.0.0`

## 1.5.0.0

### Breaking changes

- Generalised the type of `traceSelectTraceEvents` & co.

### Non-breaking changes

- Added `writeTMVar` to `MonadSTM` instance for `(IOSim s)`.
- Fixes IOSimPOR test failure (see issue #154).
- Reverted commit 4534b6eae64072a87bd81584f479a123681358a3 which uses
  `unsafePerformIO` instead of ST, to regain lazyness on infinite simulations.
- Added a test to check for lazyness on infinite simulations

## 1.4.1.0

### Non-breaking changes

* QuickCheck monadic combinators: `monadicIOSim`, `monadicIOSim_` and `runIOSimGen` (#140).
* New dependency on `primitive`
* Provides an instance for `PrimMonad`, giving access to most functionality
  from the `primitive` package (#141).
* Prevented STM waking up threads blocked on `threadDelay` (#142).

## 1.4.0.0

### Breaking changes

* Removed `EventTimerUpdated` constructor (not used anymore).

### Non-breaking changes

* `Alternative` & `MonadPlus` instances for `IOSim`.
* Fixed `flushTQueue` implemetation.

## 1.3.1.0

### Non-breaking changes

* Optimised `io-sim` performance (improved memory footprint).
* Fixed a bug in `io-sim-por`: `execAtomically'` should not commit tvars.

## 1.3.0.0

### Breaking changes

* `MainReturn`, `MainException` and the pattern synonyms `TraceMainReturn`,
  `TraceMainException` changed their signature.  They will now also show the main thread id.
* Renamed `ThreadId` to `IOSimThreadId` to avoid a clash with `ThreadId`
  associated type family of `MonadFork`.  It makes it much simpler to paste
  failing `ScheduleControl` in `ghci` or tests.
* `BlockedReason` was modified: `BlockedOnOther` was removed, in favour of `BlockedOnDelay` and `BlockOnThrowTo`.
* The `Failure` type (for example returned by `runSim`) now also contains
  a constructor for internal failures.  This improved error reporting when
  there's a bug in `IOSimPOR`.  Currently it's only used by some of the
  assertions in `IOSimPOR`.

#### Non-breaking changes

* Refactored the internal API to avoid `unsafePerformIO`.
* Fixed bugs which lead to discovery of schedules which are impossible to run.
* Added haddocks, refactored the code base to improve readability.
* Fixed reported `step` in `EventTxWakup`
* Added debugging information schedule, (`explorationDebugLevel` option).
  Mostly useful for debugging `IOSimPOR` itself.  This information will
  contains `Effect`, discovered races and schedules.
* Addded or improved pretty printers for `SimTrace`.  Among other changes,
  a racy `StepId`: `(RacyThreadId [1,2], 2)`, is now pretty printed as `Thread
  {1,2}.2`, a non racy step is printed as `Thread [1,2].2`.
* Fixed trace of calls to the `deschedule` function.
* Exposed `Timeout` type as part of the `newTimeout` API.
* When `explorationDebugLevel` is set, avoid printing the same trace twice.
* Reimplemented `labelTVarIO` and `traceTVarIO` in `ST` monad, which simplifies
  trace of these calls.
* Fixed `traceTVar` for `TVar`'s created with `registerDelay`.
* Added pretty printer for `SimResult`, and other pretty printer improvements.
* Support `ghc-9.8`.

## 1.2.0.0

### Breaking changes

* `selectTraceEvents`, `selectTraceEvents'` catpure time of events.
* Added select function which capture the time of the trace events:
  - `selectTraceEventsDynamicWithTime`
  - `selectTraceEventsDynamicWithTime'`
  - `selectTraceEventsSayWithTime`
  - `selectTraceEventsSayWithTime'`

### Non-breaking changes

* Provide `MonadInspectMVar` instance for `IOSim`.
- Added NFData & NoThunks instances for `ThreadId`

## 1.1.0.0

### Non-breaking changes

* `io-classes-1.1.0.0`

## 1.0.0.1

### Non-breaking changes

* Support `ghc-9.6`.

## 1.0.0.0

### Breaking changes

* Support refactored `MonadTimer`, and new `MonadTimerFancy`, `MonadTimeNSec`
  monad classes.

## 0.6.0.0

### Breaking changes

* Added `TimeoutId` to `EventThreadDelay` and `EventThreadFired` events.

### Non-breaking changes

* Fixed `threadDelay` in presence of asynchronous exceptions (in `IOSim` and `IOSimPOR`) (#80).
* Fixed bug in `IOSim` & `IOSimPOR` which resulted in reusing existing
  `ThreadId`s (#80).

## 0.5.0.0

* `MVar` type family is not injective anymore.
* Removed default implementation of `readMVar` in the `MonadMVar` type class.
* Moved `MVarDefault` to `io-sim` package.

## 0.4.0.0

* support `ghc-9.4` (except on Windows input-output-hk/io-sim#51)
* `MonadCatch` instance for `STM (IOSim s)` monad
* fixed `isEmptyTBQueeuDefault` (thanks to @EMQ-YangM)
* refactored internal implementation of timeouts, changed `SimEventType`
  constructors

## 0.3.0.0

* added `Functor` instance for `SimResult`
* added `MonadFix` instance for `STM (IOSim s)`
* support `ghc-9.2` & `ghc-9.4`

## 0.2.0.0

* First version published on Hackage.
* Depends on `io-classes-0.2.0.0`.

## 0.1.0.0

* Initial version, not released on Hackage.

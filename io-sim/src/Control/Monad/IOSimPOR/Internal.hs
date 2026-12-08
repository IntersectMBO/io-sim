{-# LANGUAGE CPP             #-}
{-# LANGUAGE DerivingVia     #-}
-- only used to construct records if its clear to do so
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeFamilies    #-}

-- incomplete uni patterns in 'schedule' (when interpreting 'StmTxCommitted')
-- and 'reschedule'.
{-# OPTIONS_GHC -Wno-incomplete-uni-patterns -Wno-unused-matches #-}
{-# OPTIONS_GHC -Wno-orphans #-}
#if __GLASGOW_HASKELL__ >= 908
-- We use partial functions from `Data.List`.
{-# OPTIONS_GHC -Wno-x-partial #-}
#endif

module Control.Monad.IOSimPOR.Internal
  ( IOSim (..)
  , runIOSim
  , runSimTraceST
  , traceM
  , traceSTM
  , STM
  , STMSim
  , setCurrentTime
  , unshareClock
  , TimeoutException (..)
  , EventlogEvent (..)
  , EventlogMarker (..)
  , IOSimThreadId
  , ThreadLabel
  , Labelled (..)
  , SimTrace
  , Trace.Trace (SimPORTrace, TraceMainReturn, TraceMainException, TraceDeadlock)
  , SimEvent (..)
  , SimResult (..)
  , SimEventType (..)
  , liftST
  , execReadTVar
  , controlSimTraceST
  , ScheduleControl (..)
  , ScheduleMod (..)
  , isRacyThreadId
  ) where

import Prelude hiding (read)

import Data.Dynamic
import Data.Foldable (foldlM, traverse_)
import Data.HashPSQ (HashPSQ)
import Data.HashPSQ qualified as PSQ
import Data.IntPSQ (IntPSQ)
import Data.IntPSQ qualified as IPSQ
import Data.List qualified as List
import Data.List.Trace qualified as Trace
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, isJust, mapMaybe)
import Data.Ord
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Time (UTCTime (..), fromGregorian)

import Control.Exception (NonTermination (..), SomeAsyncException, assert,
           throw)
import Control.Monad (join, when)
import Control.Monad.ST.Lazy
import Control.Monad.ST.Lazy.Unsafe (unsafeIOToST, unsafeInterleaveST)
import Data.STRef.Lazy

import Control.Concurrent.Class.MonadSTM.TMVar
import Control.Concurrent.Class.MonadSTM.TVar hiding (TVar)
import Control.Monad.Class.MonadFork (killThread, myThreadId, throwTo)
import Control.Monad.Class.MonadSTM hiding (STM)
import Control.Monad.Class.MonadSTM.Internal (TMVarDefault (TMVar))
import Control.Monad.Class.MonadThrow as MonadThrow
import Control.Monad.Class.MonadTime (NominalDiffTime)
import Control.Monad.Class.MonadTime qualified as Time
import Control.Monad.Class.MonadTime.SI qualified as SI
import Control.Monad.Class.MonadTimer.SI (TimeoutState (..))

import Control.Monad.IOSim.InternalTypes
import Control.Monad.IOSim.Types hiding (SimEvent (SimEvent), Time (..),
           Trace (SimTrace))
import Control.Monad.IOSim.Types (SimEvent)
import Control.Monad.IOSimPOR.Timeout (unsafeTimeout)
import Control.Monad.IOSimPOR.Types
import Data.Coerce (Coercible, coerce)
import Data.Hashable

--
-- Simulation interpreter
--

data Thread s a = Thread {
    threadId      :: !IOSimThreadId,
    threadControl :: !(ThreadControl s a),
    threadStatus  :: !ThreadStatus,
    threadMasking :: !MaskingState,
    -- other threads blocked in a ThrowTo to us because we are or were masked
    threadThrowTo :: ![(SomeException, Labelled IOSimThreadId, VectorClock)],
    threadClockId :: !ClockId,
    threadLabel   :: Maybe ThreadLabel,
    threadNextTId :: !Int,
    -- | The number of the next `registerDelay` or `newTimeout` timer which the
    -- thread creates, see `timerThreadId`.
    threadNextTimerTId
                  :: !Int,
    threadStep    :: !Int,
    threadVClock  :: VectorClock,
    -- | The vector clock of the steps which cancelled any of the pending async
    -- exceptions of the thread since it last checked them.  It is joined
    -- into `threadVClock` when the thread checks them, see
    -- `checkPendingThrowTo`.
    threadPendingVClock
                  :: !VectorClock,
    threadEffect  :: Effect,  -- in the current step
    -- | The `TVar`s read by the STM transaction the thread is blocked on.  Only
    -- valid while the thread is `BlockedOnSTM`: it is not cleared when the
    -- thread wakes up.
    threadWaitsOn :: !(Set (Labelled TVarId)),
    threadRacy    :: !Bool
  }
  deriving Show

isThreadBlocked :: Thread s a -> Bool
isThreadBlocked t = case threadStatus t of
    ThreadBlocked {} -> True
    _                -> False

isThreadDone :: Thread s a -> Bool
isThreadDone t = case threadStatus t of
    ThreadDone -> True
    _          -> False

threadStepId :: Thread s a -> (IOSimThreadId, Int)
threadStepId Thread{ threadId, threadStep } = (threadId, threadStep)

isNotRacyThreadId :: IOSimThreadId -> Bool
isNotRacyThreadId = not . isRacyThreadId

bottomVClock :: VectorClock
bottomVClock = VectorClock 0 Map.empty

insertVClock :: IOSimThreadId -> Int -> VectorClock -> VectorClock
insertVClock tid !step (VectorClock e m) = VectorClock e (Map.insert tid step m)

-- | A clock of an earlier window is dropped.
leastUpperBoundVClock :: VectorClock -> VectorClock -> VectorClock
leastUpperBoundVClock a@(VectorClock e m) b@(VectorClock e' m') =
    case compare e e' of
      LT -> b
      GT -> a
      EQ -> VectorClock e (Map.unionWith max m m')

-- | Move the clock of a thread which `reschedule` picks to run to the current
-- window, with the thread's own entry for its step.  A clock of an earlier
-- window keeps only that entry.
--
-- The own entry has to be put back even if the clock is of the current
-- window: another thread can join its clock into the clock of this thread
-- before it runs (e.g. when it wakes it up), which drops a clock of an earlier
-- window together with the thread's own entry.
--
-- Every clock which a step of the current window writes is joined with the
-- running thread's clock, so it is of the current window too.
--
-- A thread which goes on running without `reschedule` keeps the own entry
-- `stepThread` gives it, and the window cannot change meanwhile.
refreshVClock :: Int -> Thread s a -> Thread s a
refreshVClock epoch thread@Thread { threadId     = tid,
                                    threadStep   = step,
                                    threadVClock = vClock } =
    -- `threadVClock` is lazy field, so the refresh is lazy; this is important,
    -- since otherwise we would build the clock of every thread even when races
    -- are not explored.
    thread { threadVClock = refresh vClock }
  where
    refresh :: VectorClock -> VectorClock
    refresh (VectorClock e m)
      | e < epoch = VectorClock epoch (Map.singleton tid step)
      | otherwise = VectorClock e     (Map.insert tid step m)

-- hbfVClock :: VectorClock -> VectorClock -> Bool
-- hbfVClock (VectorClock m) (VectorClock m') = Map.isSubmapOfBy (<=) m m'

happensBeforeStep :: Step -- ^ an earlier step
                  -> Step -- ^ a later step
                  -> Bool
happensBeforeStep step step' =
       Just (stepStep step)
    <= Map.lookup (stepThreadId step)
                  (getVectorClock $ stepVClock step')

labelledTVarId :: TVar s a -> ST s (Labelled TVarId)
labelledTVarId TVar { tvarId, tvarLabel } = Labelled tvarId <$> readSTRef tvarLabel

-- | The threads of the program, which `TraceMainReturn`, `TraceMainException`
-- and `TraceDeadlock` report: the threads which fire timers are left out.  The
-- simulator forks them (see `forkTimerThreads`), and the program has no handle
-- to wait for them, so e.g. @traceResult True@ must not fail when one has not
-- run yet.
--
programThreads :: Map IOSimThreadId (Thread s a) -> Map IOSimThreadId (Thread s a)
programThreads = Map.filter (not . isTimerThreadId . threadId)

labelledThreads :: Map IOSimThreadId (Thread s a) -> [Labelled IOSimThreadId]
labelledThreads threadMap =
    -- @Map.foldr'@ (and alikes) are not strict enough, to not retain the
    -- original thread map we need to evaluate the spine of the list.
    -- TODO: https://github.com/haskell/containers/issues/749
    Map.foldr'
      (\Thread { threadId, threadLabel } !acc -> Labelled threadId threadLabel : acc)
      [] threadMap


-- | Timers mutable variables.  First one supports 'newTimeout' api, the second
-- one 'Control.Monad.Class.MonadTimer.SI.registerDelay', the third one
-- 'Control.Monad.Class.MonadTimer.SI.threadDelay'.
--
data TimerCompletionInfo s =
       Timer !IOSimThreadId !(TVar s TimeoutState)
     -- ^ `newTimeout` timer, fired by the given thread, see `forkTimerThreads`.
     | TimerRegisterDelay !IOSimThreadId !(TVar s Bool)
     -- ^ `registerDelay` timer, fired by the given thread, see
     -- `forkTimerThreads`.
     | TimerThreadDelay !IOSimThreadId !TimeoutId !StepId VectorClock
     -- ^ `threadDelay` timer of the given thread, which was assigned the given
     -- `TimeoutId`.  It is fired in the given step (see `forkTimerThreads`),
     -- after the step which created the timer, whose vector clock is given.
     | TimerTimeout !IOSimThreadId !TimeoutId !(TMVar (IOSim s) IOSimThreadId)
     -- ^ `timeout` timer run by `IOSimThreadId` which was assigned the given
     -- `TimeoutId` (only used to report in a trace).

-- | The id of the thread which fires a timer which the given thread creates,
-- see `forkTimerThreads`.  It is racy if the thread which creates the timer
-- is.
--
-- It is made of the id of that thread and a number: for a `newTimeout` or
-- `registerDelay` timer, the number of the timer among the ones which that
-- thread created, from 1 (`threadNextTimerTId`); for a `threadDelay` timer, 0.
-- A thread sleeps in one `threadDelay` at a time, so the threads which fire
-- its `threadDelay` timers can share an id: then vector clocks get one entry
-- for all of them, rather than one for each timer.  Each of them runs one
-- step, numbered by the step of the sleeping thread which created the timer.
--
-- Like the id of a forked thread, it depends only on the steps of the thread
-- which created the timer, not on the order in which threads run, so it is the
-- same in every schedule.  It is not the id of a child, so it does not change
-- the ids of the threads which that thread forks later.
--
timerThreadId :: Thread s a
              -> Int -- ^ the number of the timer
              -> IOSimThreadId
timerThreadId Thread { threadId, threadRacy } n =
    case threadId of
      RacyThreadId is      -> timerId is
      ThreadId     is      -> timerId is
      -- a thread which fires a timer only writes the timer's `TVar`, or wakes
      -- up the thread which sleeps in a `threadDelay`
      RacyTimerThreadId {} -> firesATimer
      TimerThreadId {}     -> firesATimer
  where
    timerId is | threadRacy = RacyTimerThreadId is n
               | otherwise  = TimerThreadId     is n
    firesATimer = error ("timerThreadId: " ++ ppIOSimThreadId threadId
                         ++ " fires a timer, it does not create one")

instance Hashable a => Hashable (Down a)

-- | Runnable threads, by priority: the threads which fire timers (see
-- `forkTimerThreads`) run first, then the other threads, the higher thread id
-- first.
--
type RunQueue   = HashPSQ (Down IOSimThreadId) (Down (Bool, IOSimThreadId)) ()
type Timeouts s = IntPSQ SI.Time (TimerCompletionInfo s)

-- | Internal state.
--
data SimState s a = SimState {
       runqueue         :: !RunQueue,
       -- | All threads other than the currently running thread: both running
       -- and blocked threads.
       threads          :: !(Map IOSimThreadId (Thread s a)),
       -- | current time
       curTime          :: !SI.Time,
       -- | ordered list of timers and timeouts
       timers           :: !(Timeouts s),
       -- | timeout locks in order to synchronize the timeout handler and the
       -- main thread
       clocks           :: !(Map ClockId UTCTime),
       nextVid          :: !VarId,     -- ^ next unused 'TVarId'
       nextTmid         :: !TimeoutId,  -- ^ next unused 'TimeoutId'
       nextUniq         :: !(Unique s), -- ^ next unused @'Unique' s@
       -- | previous steps (which we may race with).
       -- Note this is *lazy*, so that we don't compute races we will not reverse.
       races            :: Races,
       -- | the race window: bumped whenever `races` is reset, see
       -- `VectorClock` and `startRaceWindow`.
       clockEpoch       :: !Int,
       -- | The vector clocks of the threads which finished before the current
       -- window, which are no longer in `threads`, as `throwTo`s to them in
       -- the current window left them.  A `throwTo` to a finished thread
       -- joins its clock, as to any other thread, so a later `throwTo` to it
       -- happens after the earlier one.
       finishedVClocks  :: !(Map IOSimThreadId VectorClock),
       -- | The threads which finished in the current window: they are still
       -- in `threads`, for their vector clocks, until `startRaceWindow` drops
       -- them.  Kept so that it need not scan all of `threads`.
       finishedThreads  :: ![IOSimThreadId],
       -- | control the schedule followed, and initial value
       control          :: !ScheduleControl,
       control0         :: !ScheduleControl,
       -- | limit on the computation time allowed per scheduling step, for
       -- catching infinite loops etc
       perStepTimeLimit :: Maybe Int,
       racyByLabel      :: Maybe ThreadLabel -> Bool,
       -- | put debugging information in the trace: the races after each
       -- step (`EventRaces`) and the vector clocks of the steps
       -- (`EventEffect`), see `stepEvents`
       traceDebug       :: !Bool

     }

initialState :: SimState s a
initialState =
    SimState {
      runqueue = PSQ.empty,
      threads  = Map.empty,
      curTime  = SI.Time 0,
      timers   = IPSQ.empty,
      clocks   = Map.singleton (ClockId []) epoch1970,
      nextVid  = 0,
      nextTmid = TimeoutId 0,
      nextUniq = MkUnique 0,
      races    = noRaces,
      clockEpoch = 0,
      finishedVClocks = Map.empty,
      finishedThreads = [],
      control  = ControlDefault,
      control0 = ControlDefault,
      perStepTimeLimit = Nothing,
      racyByLabel = const False,
      traceDebug = False
    }
  where
    epoch1970 = UTCTime (fromGregorian 1970 1 1) 0

-- | The events which follow a step: its `EventEffect`, and its `EventRaces`
-- when debugging.
data StepEvents = StepEffect      !SimEvent
                | StepEffectRaces !SimEvent !SimEvent

-- | The events which follow a step.  Only when debugging
-- (`explorationDebugLevel` 2 or more) the `EventEffect` holds the vector clock
-- of the step, and the `EventRaces` the races after it: a trace which keeps
-- the events, e.g. in a test, would otherwise keep a vector clock and the
-- whole `Races` for every step.
--
-- Bind the result strictly (@let !evs = stepEvents ...@) before the trace
-- which follows the step is built, and add the events with `traceStepEvents`.
-- The closure which builds that trace then keeps only the events, not
-- everything which is needed to build them, and no thunks are allocated for
-- the events which are not used.
stepEvents :: SimState s a
           -> SI.Time
           -> IOSimThreadId
           -> Int
           -> Maybe ThreadLabel
           -> VectorClock
           -> Effect
           -> Races
           -> StepEvents
stepEvents simstate@SimState { traceDebug } time tid tstep tlbl vClock eff races
  | traceDebug = StepEffectRaces (effectEvent simstate time tid tstep tlbl vClock eff)
                                 (SimPOREvent time tid tstep tlbl (EventRaces races))
  | otherwise  = StepEffect      (effectEvent simstate time tid tstep tlbl vClock eff)

-- | The `EventEffect` of a step, with its vector clock only when debugging,
-- see `stepEvents`.
--
-- The guards must not go inside of the `EventEffect`: its fields are lazy, so
-- the event would hold a thunk which keeps the vector clock.
effectEvent :: SimState s a
            -> SI.Time
            -> IOSimThreadId
            -> Int
            -> Maybe ThreadLabel
            -> VectorClock
            -> Effect
            -> SimEvent
effectEvent SimState { traceDebug } time tid tstep tlbl vClock eff
  | traceDebug = SimPOREvent time tid tstep tlbl (EventEffect (Just vClock) eff)
  | otherwise  = SimPOREvent time tid tstep tlbl (EventEffect Nothing eff)

traceStepEvents :: StepEvents -> SimTrace b -> SimTrace b
traceStepEvents (StepEffect eff)            trace = Trace.Cons eff trace
traceStepEvents (StepEffectRaces eff races) trace = Trace.Cons eff
                                                  $ Trace.Cons races trace

invariant :: Maybe (Thread s a) -> SimState s a -> x -> x
{-# INLINE invariant #-}
invariant = \thread simstate ->
    case thread of
      Just t  -> threadInvariants t simstate
               . simstateInvariants simstate
      Nothing -> simstateInvariants simstate
  where
    threadInvariants running simstate@SimState{runqueue,threads,clocks} =
        assert (not (isThreadBlocked running))
      . assert (threadId running `Map.notMember` threads)
      . assert (not (Down (threadId running) `PSQ.member` runqueue))
      . assert (threadClockId running `Map.member` clocks)

    simstateInvariants simstate@SimState{runqueue,threads,clocks,finishedThreads} =
        assert (PSQ.fold' (\(Down tid) _ _ a -> tid `Map.member` threads && a) True runqueue)
      . assert (Map.keysSet (Map.filter isThreadDone threads)
                == Set.fromList finishedThreads)
      . assert (and [ (isThreadBlocked t || isThreadDone t) == not (Down (threadId t) `PSQ.member` runqueue)
                    | t <- Map.elems threads ])
      . assert (and [ threadClockId t `Map.member` clocks
                    | t <- Map.elems threads ])

-- | Interpret the simulation monotonic time as a 'NominalDiffTime' since
-- the start.
timeSinceEpoch :: SI.Time -> NominalDiffTime
timeSinceEpoch (SI.Time t) = fromRational (toRational t)


-- | Insert thread into `runqueue`.
--
insertThread :: Thread s a -> RunQueue -> RunQueue
insertThread Thread { threadId } =
    PSQ.insert (Down threadId) (Down (isTimerThreadId threadId, threadId)) ()


-- | Schedule / run a thread.
--
schedule :: forall s a. Thread s a -> SimState s a -> ST s (SimTrace a)
schedule thread@Thread{
           threadId      = tid,
           threadLabel   = tlbl,
           threadStep    = tstep
         }
         simstate@SimState {
           curTime  = time,
           control
         }

  | controlTargets (tid,tstep) control =
      -- The next step is to be delayed according to the
      -- specified schedule. Switch to following the schedule.
      SimPORTrace time tid tstep tlbl (EventFollowControl control) <$>
      schedule thread simstate{ control = followControl control }

  | not $ controlFollows (tid,tstep) control =
      -- the control says this is not the next step to
      -- follow. We should be at the beginning of a step;
      -- we put the present thread to sleep and reschedule
      -- the correct thread.
      -- The assertion says that the only effect that may have
      -- happened in the start of a thread is us waking up.
      ( SimPORTrace time tid tstep tlbl (EventAwaitControl (tid,tstep) control)
      . SimPORTrace time tid tstep tlbl (EventDeschedule Sleep)
      ) <$> deschedule Sleep thread simstate

  | otherwise =
  invariant (Just thread) simstate $
  case control of
    ControlFollow (s:_) _
      -> fmap (SimPORTrace time tid tstep tlbl (EventPerformAction (tid,tstep)))
       $ scheduleAction thread simstate
    _ -> scheduleAction thread simstate


-- | Run the next action of a thread, once `schedule` checked the control.
--
-- NOTE: `scheduleAction` must not be inlined.  `schedule` calls it in each
-- branch of its `ControlFollow` case, one of them under the lazy `fmap` of
-- `ST`.  GHC copies the call into the `fmap` and makes it a join point for
-- the other branches.  Inlined (it has only one call site), its body would be
-- shared by the branches as a closure over all its free variables, allocated
-- on every step.
scheduleAction :: forall s a. Thread s a -> SimState s a -> ST s (SimTrace a)
{-# NOINLINE scheduleAction #-}
scheduleAction
         thread@Thread{
           threadId      = tid,
           threadControl = ThreadControl action ctl,
           threadMasking = maskst,
           threadLabel   = tlbl,
           threadStep    = tstep,
           threadVClock  = vClock,
           threadEffect  = effect
         }
         simstate@SimState {
           runqueue,
           threads,
           timers,
           clocks,
           nextVid, nextTmid, nextUniq,
           finishedVClocks,
           curTime  = time,
           control,
           perStepTimeLimit,
           racyByLabel
         } =
  -- The next line forces the evaluation of action, which should be unevaluated up to
  -- this point. This is where we actually *run* user code.
  case maybe Just unsafeTimeout perStepTimeLimit action of
    Nothing -> return TraceLoop
    Just _  -> case action of

      Return x -> case ctl of
        MainFrame ->
          -- the main thread is done, so we're done
          -- even if other threads are still running
          let -- the last step of the main thread can race with earlier steps,
              -- as the last step of any other thread does
              races' = updateRaces thread simstate
              !evs   = stepEvents simstate time tid tstep tlbl vClock effect races'
          in return $ SimPORTrace time tid tstep tlbl EventThreadFinished
                    $ traceStepEvents evs
                    $ traceFinalRacesFound simstate { races = races' }
                    $ TraceMainReturn time (Labelled tid tlbl) x
                                           ( labelledThreads
                                           . Map.filter (not . isThreadDone)
                                           . programThreads
                                           $ threads
                                           )

        ForkFrame -> do
          -- this thread is done
          let thread' = thread
          !trace <- deschedule Terminated thread' simstate
          return $ SimPORTrace time tid tstep tlbl EventThreadFinished
                 $ SimPORTrace time tid tstep tlbl (EventDeschedule Terminated)
                 $ trace

        MaskFrame k maskst' ctl' -> do
          -- pop the control stack, restore thread-local state
          let thread' = thread { threadControl = ThreadControl (k x) ctl'
                               , threadMasking = maskst'
                               }
          -- but if we're now unmasked, check for any pending async exceptions
          !trace <- deschedule Interruptable thread' simstate
          return $ SimPORTrace time tid tstep tlbl (EventMask maskst')
                 $ SimPORTrace time tid tstep tlbl (EventDeschedule Interruptable)
                 $ trace

        CatchFrame _handler k ctl' -> do
          -- pop the control stack and continue
          let thread' = thread { threadControl = ThreadControl (k x) ctl' }
          schedule thread' simstate

        TimeoutFrame tmid lock k ctl' -> do
          -- It could happen that the timeout action finished at the same time
          -- as the timeout expired, this will be a race condition. That's why
          -- we have the locks to solve this.

          cleanup <-
                maybe (unsafeUnregisterTimeout tmid)
                      killThread
            <$> closeTimeoutLock (TimeoutLock tmid lock)
          -- If the assassin has already thrown, but we were not
          -- interruptible, its exception is pending.  `cleanup` kills the
          -- assassin, which cancels its `throwTo` and retracts the pending
          -- exception (see `dropThrowToFrom`).
          let thread' =
                thread { threadControl =
                          ThreadControl (unIOSim cleanup (\() -> k (Just x)))
                                        ctl'
                       }
          schedule thread' simstate

        DelayFrame tmid k ctl' -> do
          let thread' = thread { threadControl = ThreadControl k ctl' }
              timers' = IPSQ.delete (coerce tmid) timers
          schedule thread' simstate { timers = timers' }

      Throw e -> case unwindControlStack e thread timers of
        -- Found a CatchFrame
        (Right thread0@Thread { threadControl = ThreadControl handlerAction handlerCtl
                              , threadMasking = maskst'
                              , threadThrowTo
                              }, timers'', locks) -> do
          -- We found a suitable exception handler, continue with that,
          -- but first cleanup all unwound `TimeoutFrame`s.
          -- We record a step, in case there is no exception handler on replay.
          tids <- traverse closeTimeoutLock locks
          let -- at least one assassin thread won the race
              assassin = isJust `any` tids

              cleanups :: IOSim s ()
              cleanups = traverse_ killThread (catMaybes tids)

              -- NOTE: we could always run the cleanups within
              -- `uninterruptibleMask_` (as GHC's `cleanupTimeout` does), but
              -- every `MaskFrame` pop is a step, so it would change the step
              -- numbering of every caught exception.  We only wrap it when it
              -- matters.
              --
              -- When the wrapped cleanups end, the thread unmasks back to
              -- `maskst'`, which raises a pending async exception if the thread
              -- is `Unmasked`.
              needMask =
                case maskst' of
                  -- the thread is not blocked, thus it is interruptible iff it
                  -- is `Unmasked`
                  Unmasked
                    -- at least one assassin won the race: kill all of them
                    -- (including the ones that are blocked on `throwTo`, or not
                    -- thrown yet) before any assassin's async exception is
                    -- delivered.  Unlike in `IOSim`, `killThread` yields, so
                    -- without the mask an assassin which holds its lock, but
                    -- is not killed yet, could throw in the middle of the
                    -- cleanups.
                    |  assassin
                    -> True

                    -- there are pending async exceptions: don't raise any of
                    -- them until cleanup ends
                    |  not (null threadThrowTo)
                    -> True

                  -- otherwise none of the cleanups will be interrupted: either
                  -- the thread is masked, and the cleanups do not block (the
                  -- assassin threads are never masked, so `killThread` from
                  -- any of the cleanups is non-blocking), or no assassin won
                  -- the race, so the cleanups only unregister the timeouts,
                  -- and neither block nor yield.
                  _ -> False

              -- If the thread is `Unmasked` and no assassin won the race,
              -- `needMask` depends on the pending async exceptions: if there
              -- are any, the cleanups run masked, and when they end the
              -- `MaskFrame` unmasks the thread, which raises the most recently
              -- queued one; otherwise the thread continues unmasked.
              --
              -- So this step checks the pending async exceptions, like an
              -- interruptible point: it races with a step which cancelled one
              -- of the pending async exceptions, and the following steps of
              -- this thread depend on that step, see `checkPendingThrowTo`.
              thread0'
                | Unmasked <- maskst'
                , not assassin
                = checkPendingThrowTo thread0
                | otherwise
                = thread0

              thread1 =
                if needMask
                  -- unlike in `IOSim` case we apply masking directly.  Using
                  -- `uninterruptibleMask_` would add a scheduling point before
                  -- the `uninterruptibleMask_` is entered when a pending async
                  -- can be delivered.
                  then
                    thread0' { threadMasking = MaskedUninterruptible
                             , threadControl = ThreadControl
                                                 (runIOSim cleanups)
                                                 (MaskFrame (\() -> handlerAction) maskst' handlerCtl)
                             }
                  else
                    thread0' { threadControl = ThreadControl
                                                 (unIOSim cleanups (\() -> handlerAction))
                                                 handlerCtl
                             }
              (thread', eff)  = stepThread thread1
              control'        = advanceControl (threadStepId thread0') control
              races'          = updateRaces thread0' simstate
              !evs            = stepEvents simstate time tid tstep tlbl
                                           (threadVClock thread0') eff races'
          trace <- schedule thread'
                            simstate{ races = races',
                                      control = control',
                                      timers = timers'' }
          return (SimPORTrace time tid tstep tlbl (EventThrow e) $
                  SimPORTrace time tid tstep tlbl (EventMask maskst') $
                  traceMany [ (time, tid, tstep, tlbl, EventMask MaskedUninterruptible)
                            | needMask ] $
                  traceStepEvents evs trace)

        (Left isMain, timers'', locks)
          -- We unwound and did not find any suitable exception handler, so we
          -- have an unhandled exception at the top level of the thread.
          | isMain -> do
            let thread' = thread { threadStatus = ThreadDone }
                -- the step which raises the exception can race with earlier
                -- steps, e.g. with the `throwTo` which threw it
                races'  = updateRaces thread simstate
                !evs    = stepEvents simstate time tid tstep tlbl vClock effect races'
            -- An unhandled exception in the main thread terminates the program
            return (SimPORTrace time tid tstep tlbl (EventThrow e) $
                    SimPORTrace time tid tstep tlbl (EventThreadUnhandled e) $
                    traceStepEvents evs $
                    traceFinalRacesFound simstate { threads = Map.insert tid thread' threads,
                                                    races   = races' } $
                    TraceMainException time (Labelled tid tlbl) e
                                       ( labelledThreads
                                       . Map.filter (not . isThreadDone)
                                       . programThreads
                                       $ threads
                                       ))

          | otherwise -> do
            -- An unhandled exception in any other thread terminates the thread.
            -- Close the locks.  We don't need to kill the assassins which hold
            -- them: throwing to a terminated thread is a no-op, and a `throwTo`
            -- blocked on it is woken up by `deschedule Terminated`.
            traverse_ closeTimeoutLock locks
            let terminated = Terminated
            !trace <- deschedule terminated
                                 thread
                                 simstate { timers = timers'' }
            return $ SimPORTrace time tid tstep tlbl (EventThrow e)
                   $ SimPORTrace time tid tstep tlbl (EventThreadUnhandled e)
                   $ SimPORTrace time tid tstep tlbl (EventDeschedule terminated)
                   $ trace

      Catch action' handler k -> do
        -- push the failure and success continuations onto the control stack
        let thread' = thread { threadControl = ThreadControl action'
                                                 (CatchFrame handler k ctl)
                             }
        schedule thread' simstate

      Evaluate expr k -> do
        mbWHNF <- unsafeIOToST $ tryJust (\e -> case fromException @SomeAsyncException e of
                                            Nothing -> Just e
                                            Just {} -> Nothing)
                               $ evaluate expr
        case mbWHNF of
          Left e -> do
            -- schedule this thread to immediately raise the exception
            let thread' = thread { threadControl = ThreadControl (Throw e) ctl }
            trace <- schedule thread' simstate
            return $ SimPORTrace time tid tstep tlbl (EventEvaluationError e)
                   $ trace
          Right whnf -> do
            -- continue with the resulting WHNF
            let thread' = thread { threadControl = ThreadControl (k whnf) ctl }
            trace <- schedule thread' simstate
            return $ SimPORTrace time tid tstep tlbl EventEvaluationSuccess
                   $ trace

      Say msg k -> do
        let thread' = thread { threadControl = ThreadControl k ctl }
        trace <- schedule thread' simstate
        return (SimPORTrace time tid tstep tlbl (EventSay msg) trace)

      Output x k -> do
        let thread' = thread { threadControl = ThreadControl k ctl }
        trace <- schedule thread' simstate
        return (SimPORTrace time tid tstep tlbl (EventLog x) trace)

      EmitEvent ev k -> do
        let thread' = thread { threadControl = ThreadControl k ctl }
        trace <- schedule thread' simstate
        return (SimPORTrace time tid tstep tlbl ev trace)

      LiftST st k -> do
        x <- strictToLazyST st
        let thread' = thread { threadControl = ThreadControl (k x) ctl }
        schedule thread' simstate

      GetMonoTime k -> do
        let thread' = thread { threadControl = ThreadControl (k time) ctl }
        schedule thread' simstate

      GetWallTime k -> do
        let clockid  = threadClockId thread
            clockoff = clocks Map.! clockid
            walltime = timeSinceEpoch time `Time.addUTCTime` clockoff
            thread'  = thread { threadControl = ThreadControl (k walltime) ctl }
        schedule thread' simstate

      SetWallTime walltime' k -> do
        let clockid   = threadClockId thread
            clockoff  = clocks Map.! clockid
            walltime  = timeSinceEpoch time `Time.addUTCTime` clockoff
            clockoff' = (walltime' `Time.diffUTCTime` walltime) `Time.addUTCTime` clockoff
            thread'   = thread { threadControl = ThreadControl k ctl }
            simstate' = simstate { clocks = Map.insert clockid clockoff' clocks }
        schedule thread' simstate'

      UnshareClock k -> do
        let clockid   = threadClockId thread
            clockoff  = clocks Map.! clockid
            -- reuse the thread id
            clockid'  = case tid of
                          RacyThreadId i       -> ClockId i
                          ThreadId i           -> ClockId i
                          -- a thread which fires a timer only writes the
                          -- timer's `TVar`, or wakes up the thread which
                          -- sleeps in a `threadDelay`
                          RacyTimerThreadId {} -> firesATimer
                          TimerThreadId {}     -> firesATimer
              where
                firesATimer = error ("schedule: UnshareClock: "
                                     ++ ppIOSimThreadId tid ++ " fires a timer")
            thread'   = thread { threadControl = ThreadControl k ctl
                               , threadClockId = clockid' }
            simstate' = simstate { clocks = Map.insert clockid' clockoff clocks }
        schedule thread' simstate'

      -- This case is guarded by checks in 'timeout' itself.
      StartTimeout d _ _ | d <= 0 ->
        error "schedule: StartTimeout: Impossible happened"

      StartTimeout d action' k -> do
        lock <- TMVar <$> execNewTVar (TMVarId nextVid) (Just $! "lock-" ++ show nextTmid) Nothing
        let expiry    = d `addTime` time
            timers'   = IPSQ.insert (coerce nextTmid) expiry (TimerTimeout tid nextTmid lock) timers
            thread'   = thread { threadControl =
                                   ThreadControl action'
                                                 (TimeoutFrame nextTmid lock k ctl)
                                }
        trace <- deschedule Yield thread' simstate { timers   = timers'
                                                   , nextTmid = succ nextTmid
                                                   , nextVid  = succ nextVid
                                                   }
        return (SimPORTrace time tid tstep tlbl (EventTimeoutCreated nextTmid tid expiry) trace)

      UnregisterTimeout tmid k -> do
        let thread' = thread { threadControl = ThreadControl k ctl }
        schedule thread' simstate { timers = IPSQ.delete (coerce tmid) timers }

      RegisterDelay d k | d < 0 -> do
        tvar <- execNewTVar (TVarId nextVid)
                            (Just $! "<<timeout " ++ show (unTimeoutId nextTmid) ++ ">>")
                            True
        modifySTRef (tvarVClock tvar) (leastUpperBoundVClock vClock)
        let !expiry  = d `addTime` time
            !thread' = thread { threadControl = ThreadControl (k tvar) ctl }
        trace <- schedule thread' simstate { nextVid = succ nextVid }
        return (SimPORTrace time tid tstep tlbl (EventRegisterDelayCreated nextTmid (TVarId nextVid) expiry) $
                SimPORTrace time tid tstep tlbl (EventRegisterDelayFired nextTmid) $
                trace)

      RegisterDelay d k -> do
        tvar <- execNewTVar (TVarId nextVid)
                            (Just $! "<<timeout " ++ show (unTimeoutId nextTmid) ++ ">>")
                            False
        modifySTRef (tvarVClock tvar) (leastUpperBoundVClock vClock)
        let !expiry  = d `addTime` time
            !timer   = TimerRegisterDelay (timerThreadId thread (threadNextTimerTId thread))
                                          tvar
            !timers' = IPSQ.insert (coerce nextTmid) expiry timer timers
            !thread' = thread { threadControl      = ThreadControl (k tvar) ctl
                              , threadNextTimerTId = succ (threadNextTimerTId thread)
                              }
        trace <- schedule thread' simstate { timers   = timers'
                                           , nextVid  = succ nextVid
                                           , nextTmid = succ nextTmid }
        return (SimPORTrace time tid tstep tlbl
                  (EventRegisterDelayCreated nextTmid (TVarId nextVid) expiry) trace)

      ThreadDelay d k | d < 0 -> do
        let expiry    = d `addTime` time
            thread'   = thread { threadControl = ThreadControl (Return ()) (DelayFrame nextTmid k ctl) }
            simstate' = simstate { nextTmid = succ nextTmid }
        trace <- schedule thread' simstate'
        return (SimPORTrace time tid tstep tlbl (EventThreadDelay nextTmid expiry) $
                SimPORTrace time tid tstep tlbl (EventThreadDelayFired nextTmid) $
                trace)

      ThreadDelay d k -> do
        let expiry  = d `addTime` time
            timer   = TimerThreadDelay tid nextTmid (timerThreadId thread 0, tstep) vClock
            timers' = IPSQ.insert (coerce nextTmid) expiry timer timers
            thread' = thread { threadControl = ThreadControl (Return ()) (DelayFrame nextTmid k ctl) }
        trace <- deschedule (Blocked BlockedOnDelay) thread'
                            simstate { timers   = timers',
                                       nextTmid = succ nextTmid }
        return (SimPORTrace time tid tstep tlbl (EventThreadDelay nextTmid expiry) trace)

      -- The step of a thread which fires a `threadDelay` timer, see
      -- `forkTimerThreads`.  The thread which slept may no longer sleep in
      -- that `threadDelay`: an exception may have interrupted it, if it came
      -- first.
      WakeUpFromDelay tid' tmid k -> do
        let sleeps = case Map.lookup tid' threads of
              Just Thread { threadStatus  = ThreadBlocked BlockedOnDelay,
                            threadControl = ThreadControl _ (DelayFrame tmid' _ _) }
                -> tmid' == tmid
              _ -> False
            (unblocked, simstate')
              | sleeps    = unblockThreads False vClock [tid'] simstate
              | otherwise = ([], simstate)
            thread' = thread { threadControl = ThreadControl k ctl,
                               threadEffect  = effect <> wakeupEffects unblocked }
        trace <- schedule thread' simstate'
        -- the delay fired only if it woke up the thread
        return $ (if sleeps
                    then SimPORTrace time tid' (-1) (Just "thread delay timer")
                                     (EventThreadDelayFired tmid)
                    else id)
               $ SimPORTrace time tid tstep tlbl (EventUnblocked unblocked) trace

      -- we treat negative timers as cancelled ones; for the record we put
      -- `EventTimerCreated` and `EventTimerCancelled` in the trace; This differs
      -- from `GHC.Event` behaviour.
      NewTimeout d k | d < 0 -> do
        let t       = NegativeTimeout nextTmid
            expiry  = d `addTime` time
            thread' = thread { threadControl = ThreadControl (k t) ctl }
        trace <- schedule thread' simstate { nextTmid = succ nextTmid }
        return (SimPORTrace time tid tstep tlbl (EventTimerCreated nextTmid (TVarId nextVid) expiry) $
                SimPORTrace time tid tstep tlbl (EventTimerCancelled nextTmid) $
                trace)

      NewTimeout d k -> do
        tvar  <- execNewTVar (TVarId nextVid)
                             (Just $! "<<timeout-state " ++ show (unTimeoutId nextTmid) ++ ">>")
                             TimeoutPending
        modifySTRef (tvarVClock tvar) (leastUpperBoundVClock vClock)
        let expiry  = d `addTime` time
            t       = Timeout tvar nextTmid
            timer   = Timer (timerThreadId thread (threadNextTimerTId thread)) tvar
            timers' = IPSQ.insert (coerce nextTmid) expiry timer timers
            thread' = thread { threadControl      = ThreadControl (k t) ctl
                             , threadNextTimerTId = succ (threadNextTimerTId thread)
                             }
        trace <- schedule thread' simstate { timers   = timers'
                                           , nextVid  = succ (succ nextVid)
                                           , nextTmid = succ nextTmid }
        return (SimPORTrace time tid tstep tlbl (EventTimerCreated nextTmid (TVarId nextVid) expiry) trace)

      CancelTimeout (Timeout tvar tmid) k -> do
        let timers' = IPSQ.delete (coerce tmid) timers
        written <- execAtomically' (runSTM $ writeTVar tvar TimeoutCancelled)
        written' <- mapM someTVarToLabelled written
        (wakeup, wokeby) <- threadsUnblockedByWrites written
        mapM_ (\(SomeTVar var) -> unblockAllThreadsFromTVar var) written
        let effect' = effect
                   <> writeEffects written'
                   <> wakeupEffects wakeup
                   <> waitsOnEffects threads wakeup
            thread' = thread { threadControl = ThreadControl k ctl
                             , threadEffect  = effect'
                             }
            (unblocked,
             simstate') = unblockThreads True vClock wakeup simstate
        modifySTRef (tvarVClock tvar)  (leastUpperBoundVClock vClock)
        !trace <- deschedule Yield thread' simstate' { timers = timers' }
        return $ SimPORTrace time tid tstep tlbl (EventTimerCancelled tmid)
               $ traceMany
                   -- TODO: step
                   [ (time, tid', (-1), tlbl', EventTxWakeup vids)
                   | tid' <- unblocked
                   , let tlbl' = lookupThreadLabel tid' threads
                   , let Just vids = Set.toList <$> Map.lookup tid' wokeby ]
               $ SimPORTrace time tid tstep tlbl (EventDeschedule Yield)
               $ trace

      -- cancelling a negative timer is a no-op
      CancelTimeout (NegativeTimeout _tmid) k -> do
        -- negative timers are promptly removed from the state
        let thread' = thread { threadControl = ThreadControl k ctl }
        schedule thread' simstate

      Fork threadLabel a k -> do
        let nextTId  = threadNextTId thread
            tid'     = childThreadId (threadRacy thread || racyByLabel threadLabel)
                                     tid nextTId
            thread'  = thread { threadControl = ThreadControl (k tid') ctl,
                                threadNextTId = nextTId + 1,
                                threadEffect  = effect
                                             <> forkEffect tid'
                                }
            thread'' = Thread { threadId      = tid'
                              , threadControl = ThreadControl (runIOSim a)
                                                              ForkFrame
                              , threadStatus  = ThreadRunning
                              , threadMasking = threadMasking thread
                              , threadThrowTo = []
                              , threadClockId = threadClockId thread
                              , threadLabel
                              , threadNextTId = 1
                              , threadNextTimerTId
                                              = 1
                              , threadStep    = 0
                              , threadVClock  = insertVClock tid' 0 vClock
                              , threadPendingVClock
                                              = bottomVClock
                              , threadEffect  = mempty
                              , threadWaitsOn = Set.empty
                              , threadRacy    = isRacyThreadId tid'
                              }
            threads' = Map.insert tid' thread'' threads
        -- A newly forked thread may have a higher priority, so we deschedule this one.
        !trace <- deschedule Yield thread'
                    simstate { runqueue = insertThread thread'' runqueue
                             , threads  = threads' }
        return $ SimPORTrace time tid tstep tlbl (EventThreadForked tid')
               $ SimPORTrace time tid tstep tlbl (EventDeschedule Yield)
               $ trace

      Atomically a k ->
        execAtomically time tid tlbl nextVid (runSTM a)
                       (atomicallyResult thread simstate ctl k)

      NewTVarIO mkId x k -> do
        -- a new `TVar` has no trace function, and the transaction would only
        -- save and then commit its value
        tvar <- execNewTVar (mkId nextVid) Nothing x
        atomicallyResult thread simstate ctl k
          (StmTxCommitted tvar [] [] [SomeTVar tvar] [] [] (succ nextVid))

      ReadTVarIO tvar k -> do
        x <- execReadTVar tvar
        atomicallyResult thread simstate ctl k
          (StmTxCommitted x [] [SomeTVar tvar] [] [] [] nextVid)

      GetThreadId k -> do
        let thread' = thread { threadControl = ThreadControl (k tid) ctl }
        schedule thread' simstate

      LabelThread tid' l k | tid' == tid -> do
        let thread' = thread { threadControl = ThreadControl k ctl
                             , threadLabel   = Just l }
        schedule thread' simstate

      GetThreadLabel tid' k -> do
        let tlbl' | tid' == tid = tlbl
                  | otherwise   = tid' `Map.lookup` threads
                              >>= threadLabel
            thread' = thread { threadControl = ThreadControl (k tlbl') ctl }
        schedule thread' simstate

      LabelThread tid' l k -> do
        let thread'  = thread { threadControl = ThreadControl k ctl }
            threads' = Map.adjust (\t -> t { threadLabel = Just l }) tid' threads
        schedule thread' simstate { threads = threads' }

      ExploreRaces k -> do
        let thread'  = thread { threadControl = ThreadControl k ctl
                              , threadRacy    = True }
        schedule thread' simstate

      Fix f k -> do
        r <- newSTRef (throw NonTermination)
        x <- unsafeInterleaveST $ readSTRef r
        let k' = unIOSim (f x) $ \x' ->
                    LiftST (lazyToStrictST (writeSTRef r x')) (\() -> k x')
            thread' = thread { threadControl = ThreadControl k' ctl }
        schedule thread' simstate

      GetMaskState k -> do
        let thread' = thread { threadControl = ThreadControl (k maskst) ctl }
        schedule thread' simstate

      SetMaskState maskst' action' k -> do
        let thread' = thread { threadControl = ThreadControl
                                                 (runIOSim action')
                                                 (MaskFrame k maskst ctl)
                             , threadMasking = maskst' }
        trace <-
          case maskst' of
            -- If we're now unmasked then check for any pending async exceptions
            Unmasked -> SimPORTrace time tid tstep tlbl (EventDeschedule Interruptable)
                    <$> deschedule Interruptable thread' simstate
            _        -> schedule                 thread' simstate
        return $ SimPORTrace time tid tstep tlbl (EventMask maskst')
               $ trace

      ThrowTo e tid' _ | tid' == tid -> do
        -- Throw to ourself is equivalent to a synchronous throw,
        -- and works irrespective of masking state since it does not block.
        let thread' = thread { threadControl = ThreadControl (Throw e) ctl
                             , threadEffect  = effect
                             }
        trace <- schedule thread' simstate
        return (SimPORTrace time tid tstep tlbl (EventThrowTo e tid) trace)

      ThrowTo e tid' k -> do
        let thread'    = thread { threadControl = ThreadControl k ctl,
                                  threadEffect  = effect <> throwToEffect tid'
                                                         <> wakeUpEffect
                                                         <> interruptEffect,
                                  threadVClock  = vClock `leastUpperBoundVClock` vClockTgt
                                }
            (vClockTgt,
             wakeUpEffect,
             willBlock) = case Map.lookup tid' threads of
              Just t  -> (threadVClock t,
                          if isThreadBlocked t then wakeupEffects [tid'] else mempty,
                          not (threadInterruptible t || isThreadDone t))
              -- the target finished before the current window
              Nothing -> (Map.findWithDefault bottomVClock tid' finishedVClocks,
                          mempty,
                          False)

            -- If the exception interrupts a blocked transaction, this step
            -- races with writes to the `TVar`s the transaction waits on: if
            -- one of them wakes the thread up first, the exception finds it
            -- runnable, and if it is masked, not interruptible.
            interruptEffect
              | not willBlock
              , Just Thread { threadStatus  = ThreadBlocked BlockedOnSTM
                            , threadWaitsOn = tvars }
                  <- Map.lookup tid' threads
              = mempty { effectReads = tvars }
              | otherwise
              = mempty

        if willBlock
          then case threadThrowTo thread of
            -- `throwTo` blocks, which is an interruptible point: if we have
            -- pending async exceptions, and are not `MaskedUninterruptible`,
            -- one of them is raised instead, and `e` is neither thrown nor
            -- traced.  We keep the throw effect: whether `e` is thrown depends
            -- on the masking state of the target.
            _ : _ | maskst /= MaskedUninterruptible -> do
              trace <- schedulePendingThrowToAndDeschedule thread' simstate
              return $ SimPORTrace time tid tstep tlbl (EventDeschedule Interruptable)
                     $ trace
            _ -> do
              -- The target thread has async exceptions masked so we add the
              -- exception and the source thread id to the pending async exceptions.
              let adjustTarget t =
                      t { threadThrowTo = (e, Labelled tid tlbl, vClockThrow) : threadThrowTo t }
                    where
                      -- when the target raises `e`, at its next interruptible
                      -- point, that step depends on the current step, so we
                      -- pass `vClock`.  Unless this thread is
                      -- `MaskedUninterruptible`, blocking is an interruptible
                      -- point, so the current step checks our pending
                      -- exceptions and depends on the steps which cancelled
                      -- any of them: we pass `threadPendingVClock` too.
                      vClockThrow
                        | maskst /= MaskedUninterruptible
                        = vClock `leastUpperBoundVClock` threadPendingVClock thread
                        | otherwise
                        = vClock
                  threads'       = Map.adjust adjustTarget tid' threads
              trace <- deschedule (Blocked (BlockedOnThrowTo tid')) thread' simstate { threads = threads' }
              return $ SimPORTrace time tid tstep tlbl (EventThrowTo e tid')
                     $ SimPORTrace time tid tstep tlbl EventThrowToBlocked
                     $ SimPORTrace time tid tstep tlbl (EventDeschedule (Blocked (BlockedOnThrowTo tid')))
                     $ trace
          else do
            -- The target thread has async exceptions unmasked, or is masked but
            -- is blocked (and all blocking operations are interruptible) then we
            -- raise the exception in that thread immediately. This will either
            -- cause it to terminate or enter an exception handler.
            -- In the meantime the thread masks new async exceptions. This will
            -- be resolved if the thread terminates or if it leaves the exception
            -- handler (when restoring the masking state would trigger the any
            -- new pending async exception).
            --
            -- If the target thread is blocked in `throwTo`, interrupting it
            -- cancels its `throwTo`: we drop its exception from the pending
            -- async exceptions of its target, which might be this thread.
            --
            -- The target thread is `MaskedInterruptible`, to make subsequent
            -- `throwTo` to that thread blocking, otherwise they will again
            -- again land in this branch and overwrite a pending throw.  When the
            -- `e` is thrown, the masking state is restored.
            let adjustTarget :: Thread s a -> Thread s a
                adjustTarget t@Thread{ threadControl = ThreadControl _ ctl',
                                       threadMasking = maskst',
                                       threadVClock  = vClock' } =
                  if isThreadDone t
                    then
                      t { threadControl = ThreadControl (Throw e) ctl'
                        , threadVClock  = vClock' `leastUpperBoundVClock` vClock
                        }
                    else
                      t { threadControl = ThreadControl (Throw e)
                                                        (MaskFrame Return maskst' ctl')
                        , threadMasking = MaskedInterruptible
                        , threadStatus  = ThreadRunning
                        , threadVClock  = vClock' `leastUpperBoundVClock` vClock
                        }

                -- if the target thread is blocked in `throwTo`, the target of
                -- its `throwTo`, whose pending async exceptions change: unless
                -- it is this thread, this step races with its next check of
                -- pending async exceptions, which decides if the exception is
                -- raised (or if it wakes up the thrower when it terminates).
                --
                -- It cannot have terminated: terminating wakes up the threads
                -- blocked in `throwTo` to it.
                cancelledTarget :: Maybe IOSimThreadId
                cancelledTarget = case Map.lookup tid' threads of
                  Just Thread { threadStatus = ThreadBlocked (BlockedOnThrowTo tid'') }
                    -> Just tid''
                  _ -> Nothing

                thread''
                  -- the target of the cancelled `throwTo` is this thread, which
                  -- is not in `threads`; we don't add `cancelsPendingEffect`
                  -- since steps of the same thread never race.
                  | Just tid'' <- cancelledTarget
                  , tid'' == tid
                  = dropThrowToFrom tid' thread'

                  | Just tid'' <- cancelledTarget
                  = thread' { threadEffect = threadEffect thread'
                                          <> cancelsPendingEffect tid'' }

                  | otherwise
                  = thread'

                -- the next check of pending async exceptions of the target
                -- happens after this step, but not its steps before it: they
                -- do not depend on this step, and might be reordered with it,
                -- see `checkPendingThrowTo`
                cancelThrowToAt :: Thread s a -> Thread s a
                cancelThrowToAt t =
                  (dropThrowToFrom tid' t)
                    { threadPendingVClock = threadPendingVClock t
                                            `leastUpperBoundVClock` vClock }

                simstate0
                  | Just tid'' <- cancelledTarget
                  , tid'' /= tid
                  = simstate { threads = Map.adjust cancelThrowToAt tid'' threads }
                  | otherwise
                  = simstate
                simstate'@SimState { threads = threads' }
                           = snd (unblockThreads False vClock [tid'] simstate0)
                threads''  = Map.adjust adjustTarget tid' threads'
                -- if the target finished before the current window, record
                -- the clock `adjustTarget` would give it
                finishedVClocks'
                  | tid' `Map.member` threads'
                  = finishedVClocks
                  | otherwise
                  = Map.insertWith leastUpperBoundVClock tid' vClock finishedVClocks
                simstate'' = simstate' { threads         = threads''
                                       , finishedVClocks = finishedVClocks' }

            -- We yield at this point because the target thread may be higher
            -- priority, so this should be a step for race detection.
            trace <- deschedule Yield thread'' simstate''
            return $ SimPORTrace time tid tstep tlbl (EventThrowTo e tid')
                   $ trace

      -- intentionally a no-op (at least for now)
      YieldSim k -> do
        let thread' = thread { threadControl = ThreadControl k ctl }
        schedule thread' simstate

      NewUnique k -> do
        let thread'   = thread{ threadControl = ThreadControl (k nextUniq) ctl }
            n         = unMkUnique nextUniq
            simstate' = simstate{ nextUniq = MkUnique (n + 1) }
        SimPORTrace time tid tstep tlbl (EventUniqueCreated n)
          <$> schedule thread' simstate'


threadInterruptible :: Thread s a -> Bool
threadInterruptible thread =
    case threadMasking thread of
      Unmasked                   -> True
      MaskedInterruptible
        | isThreadBlocked thread -> True  -- blocking operations are interruptible
        | otherwise              -> False
      MaskedUninterruptible      -> False


-- | Deschedule a thread.
--
-- A thread is descheduled, which marks a boundary of a `Step` when:
--
-- * forking a new thread
-- * thread termination
-- * setting the masking state to interruptible
-- * popping masking frame (which resets masking state)
-- * starting or cancelling a timeout
-- * thread delays
-- * on committed or blocked, but not aborted STM transactions
-- * on blocking or non-blocking `throwTo`
-- * unhandled exception in a (non-main) thread
--
deschedule :: Deschedule -> Thread s a -> SimState s a -> ST s (SimTrace a)

deschedule Yield thread@Thread { threadId     = tid,
                                 threadStep   = tstep,
                                 threadLabel  = tlbl,
                                 threadVClock = vClock }
                 simstate@SimState{runqueue,
                                   threads,
                                   curTime  = time,
                                   control } =

    -- We don't interrupt runnable threads anywhere else.
    -- We do it here by inserting the current thread into the runqueue in priority order.

    let (thread', eff) = stepThread thread
        runqueue'      = insertThread thread' runqueue
        threads'       = Map.insert tid thread' threads
        control'       = advanceControl (threadStepId thread) control
        races'         = updateRaces thread simstate
        !evs           = stepEvents simstate time tid tstep tlbl vClock eff races'
        -- `reschedule` always needs the new state, so evaluate it here: the
        -- lazy `reschedule simstate'` argument of `<$>` then holds its
        -- evaluated fields, not everything needed to compute them.
        !simstate'     = simstate { runqueue = runqueue',
                                    threads  = threads',
                                    races    = races',
                                    control  = control' } in

    traceStepEvents evs <$> reschedule simstate'

deschedule Interruptable thread@Thread { threadMasking = Unmasked
                                       , threadThrowTo = _ : _ }
                         simstate =
    -- We're unmasking, but there are pending blocked async exceptions.
    -- So immediately raise the exception and unblock the blocked thread
    -- if possible.
    schedulePendingThrowToAndDeschedule thread simstate

deschedule Interruptable thread0@Thread{threadId      = tid,
                                        threadStep    = tstep,
                                        threadLabel   = tlbl,
                                        threadMasking = maskst}
                         simstate@SimState{ control,
                                            curTime = time } =
    -- Either masked or unmasked but no pending async exceptions.
    -- Either way, just carry on.
    -- Record a step, though, in case on replay there is an async exception.
    let -- if it is unmasked, the thread checked its pending async exceptions
        !thread | maskst == Unmasked = checkPendingThrowTo thread0
                | otherwise          = thread0
        vClock         = threadVClock thread
        (thread', eff) = stepThread thread
        races' = updateRaces thread simstate
        !evs   = stepEvents simstate time tid tstep tlbl vClock eff races'
        -- As in the `Yield` case: `schedule` always needs the new state, so
        -- build it here rather than in the lazy argument of `<$>`.
        !simstate' = simstate{ races   = races',
                               control = advanceControl (threadStepId thread) control } in

    traceStepEvents evs <$> schedule thread' simstate'

deschedule (Blocked _blockedReason) thread@Thread { threadId      = tid
                                                  , threadStep    = tstep
                                                  , threadLabel   = tlbl
                                                  , threadThrowTo = _ : _
                                                  , threadMasking = maskst
                                                  , threadEffect  = effect }
                                    simstate@SimState{ curTime = time }
    | maskst /= MaskedUninterruptible =
    -- We're doing a blocking operation, which is an interrupt point even if
    -- we have async exceptions masked, and there are pending blocked async
    -- exceptions. So immediately raise the exception and unblock the blocked
    -- thread if possible.
    SimPORTrace time tid tstep tlbl (EventDeschedule Interruptable) <$>
      schedulePendingThrowToAndDeschedule thread simstate

deschedule (Blocked blockedReason) thread@Thread{ threadId      = tid,
                                                  threadStep    = tstep,
                                                  threadLabel   = tlbl,
                                                  threadMasking = maskst }
                                   simstate@SimState{ threads,
                                                      curTime = time,
                                                      control } =
    let thread0        = thread { threadStatus = ThreadBlocked blockedReason }
        -- a blocking operation is an interruptible point, unless the thread is
        -- `MaskedUninterruptible`: the thread checked its pending async
        -- exceptions (there are none, see the previous clause)
        !thread1 | maskst /= MaskedUninterruptible = checkPendingThrowTo thread0
                 | otherwise                       = thread0
        vClock         = threadVClock thread1
        (thread', eff) = stepThread thread1
        threads'       = Map.insert (threadId thread') thread' threads
        races'         = updateRaces thread1 simstate
        !evs           = stepEvents simstate time tid tstep tlbl vClock eff races'
        -- As in the `Yield` case: `reschedule` always needs the new state, so
        -- build it here rather than in the lazy argument of `<$>`.
        !simstate'     = simstate { threads = threads',
                                    races   = races',
                                    control = advanceControl (threadStepId thread1) control } in

    traceStepEvents evs <$> reschedule simstate'

deschedule Terminated thread0@Thread { threadId = tid, threadStep = tstep, threadLabel = tlbl }
                               simstate@SimState{ curTime = time, control,
                                                  finishedThreads } = do
    -- This thread is done. If there are other threads blocked in a
    -- ThrowTo targeted at this thread then we can wake them up now: the thread
    -- checked its pending async exceptions.
    let thread         = checkPendingThrowTo thread0
        vClock         = threadVClock thread
        effect         = threadEffect thread
        wakeup         = map (\(_,tid',_) -> l_labelled tid') (reverse (threadThrowTo thread))
        (unblocked,
         simstate'@SimState{threads}) =
                      unblockThreads False vClock wakeup simstate
        effect'        = effect <> wakeupEffects unblocked
        (thread', eff) = stepThread $ thread { threadStatus = ThreadDone,
                                               threadEffect = effect' }
        -- We keep terminated threads until the race window ends, to preserve
        -- their vector clocks, which matters when other threads throwTo them
        -- (see `finishedVClocks` and `startRaceWindow`).  But no thread can
        -- throw to a thread which fires a timer, as its thread id is not
        -- exposed (see `forkTimerThreads`).
        (threads', finishedThreads')
          | isTimerThreadId tid = (threads, finishedThreads)
          | otherwise           = ( Map.insert tid thread' threads
                                  , tid : finishedThreads )
        races'         = threadTerminatesRaces tid $ updateRaces thread { threadEffect = effect' } simstate
        !evs           = stepEvents simstate time tid tstep tlbl vClock eff races'
    !trace <- reschedule simstate' { races           = races',
                                     control         = advanceControl (threadStepId thread) control,
                                     threads         = threads',
                                     finishedThreads = finishedThreads' }
    return $ traceMany
               -- TODO: step
               [ (time, tid', (-1), tlbl', EventThrowToWakeup)
               | tid' <- unblocked
               , let tlbl' = lookupThreadLabel tid' threads ]
          $ traceStepEvents evs
            trace

deschedule Sleep thread@Thread { threadId = tid , threadEffect = effect' }
                 simstate@SimState{runqueue, threads} =

    -- Schedule control says we should run a different thread. Put
    -- this one to sleep without recording a step.

    let runqueue' = insertThread thread runqueue
        threads'  = Map.insert tid thread threads in
    reschedule simstate { runqueue = runqueue', threads  = threads' }

-- | Raise the first pending async exception of a thread, and unblock the
-- thread which threw it.  The thread checked its pending async exceptions.
--
schedulePendingThrowToAndDeschedule
  :: Thread s a
  -> SimState s a
  -> ST s (SimTrace a)
schedulePendingThrowToAndDeschedule thread0
                                    simstate@SimState{ curTime = time, threads }
  | thread@Thread {
      threadId      = tid,
      threadStep    = tstep,
      threadControl = ThreadControl _ ctl,
      threadMasking = maskst,
      threadThrowTo = (e, tid', vClock') : etids,
      threadLabel   = tlbl,
      threadVClock  = vClock,
      threadEffect  = effect
    } <- checkPendingThrowTo thread0
  = do
    let effect' = effect <> wakeupEffects unblocked
        -- adding `MaskFrame` to restore the masking state back to `maskst` and
        -- set the masking state to `MaskedInterruptible`.
        --
        -- This makes raising the exception atomic.  It stops `throwTo` from
        -- another thread replacing the pending `Throw e` before that
        -- `Throw` has run. Since the thread is not blocked, `willBlock` is
        -- `True` and the thread that issues `throwTo` is blocked before it can
        -- modify control frame.
        --
        -- This differs from IOSim case, since next we run `deschedule Yield`
        -- which might pick another thread to run before we handle `Throw e`.
        thread' = thread { threadControl = ThreadControl (Throw e)
                                                         (MaskFrame Return maskst ctl)
                         , threadMasking = MaskedInterruptible
                         , threadThrowTo = etids
                         , threadVClock  = vClock `leastUpperBoundVClock` vClock'
                         , threadEffect  = effect'
                         }
        (unblocked,
         simstate') = unblockThreads False vClock [l_labelled tid'] simstate
        !ev = effectEvent simstate time tid tstep tlbl vClock effect'
    -- the thread is stepped when we Yield
    !trace <- deschedule Yield thread' simstate'
    return $ SimPORTrace time tid tstep tlbl (EventThrowToUnmasked tid')
           $ Trace.Cons ev
           -- TODO: step
           $ traceMany [ (time, tid'', (-1), tlbl'', EventThrowToWakeup)
                       | tid'' <- unblocked
                       , let tlbl'' = lookupThreadLabel tid'' threads ]
           $ SimPORTrace time tid tstep tlbl (EventDeschedule Yield)
             trace
schedulePendingThrowToAndDeschedule _ _ =
    error "IOSimPOR: schedulePendingThrowToAndDeschedule: no pending async exceptions"

-- | Drop the pending async exceptions thrown by the given thread.
--
-- Used when a thread blocked in `throwTo` is interrupted: its `throwTo` is
-- cancelled.  It is applied to the target of the `throwTo`, which
-- 'BlockedOnThrowTo' records.
--
dropThrowToFrom :: IOSimThreadId -> Thread s a -> Thread s a
dropThrowToFrom tid t =
    t { threadThrowTo = filter (\(_, Labelled tid' _, _) -> tid' /= tid)
                               (threadThrowTo t) }

-- | The thread checks its pending async exceptions: at an interruptible point,
-- where one of them would be raised, when it unwinds to an expired `timeout`,
-- which masks its cleanups if any is pending, or when it terminates, which wakes
-- up the threads blocked in `throwTo` to it.
--
-- The step races with the steps which cancelled any of its pending async
-- exceptions (see `racingSteps`): the order decides if the exception is raised.
-- It happens after them, unlike the steps of the thread before it.
--
checkPendingThrowTo :: Thread s a -> Thread s a
checkPendingThrowTo t@Thread { threadId, threadVClock, threadPendingVClock, threadEffect } =
    t { threadVClock        = threadVClock `leastUpperBoundVClock` threadPendingVClock
      , threadPendingVClock = bottomVClock
      , threadEffect        = threadEffect <> checksPendingEffect threadId
      }


-- | Start a new race window.  Races never span one: the races of the
-- previous window must be reported before (see `traceFinalRacesFound`).
--
-- The vector clocks of the previous windows are stale (see `VectorClock`), and
-- so are those of the finished threads, which are kept only for their clocks:
-- they are dropped (see `finishedVClocks`).
--
-- TODO: Preserve access to a finished thread's label while its `ThreadId` is
-- held, as GHC does.  Once a time advance prunes the thread, `threadLabel`
-- returns `Nothing` and `labelThread` silently ignores updates.
-- https://github.com/IntersectMBO/io-sim/issues/280
--
-- Every reset of `races` must go through this function.
--
startRaceWindow :: SimState s a -> SimState s a
startRaceWindow simstate@SimState { threads, clockEpoch, finishedThreads } =
    simstate { races           = noRaces
             , clockEpoch      = succ clockEpoch
             , threads         = List.foldl' (flip Map.delete) threads finishedThreads
             , finishedVClocks = Map.empty
             , finishedThreads = []
             }


-- Choose the next thread to run.
reschedule :: SimState s a -> ST s (SimTrace a)

-- If we are following a controlled schedule, just do that.
reschedule simstate@SimState { runqueue, control = control@(ControlFollow ((tid,_):_) _) }
                             | not (Down tid `PSQ.member` runqueue) =
    return (Trace.Nil (InternalError ("assertion failure: " ++ ppIOSimThreadId tid ++ " not runnable")))

reschedule simstate@SimState { threads, control = control@(ControlFollow ((tid,_):_) _) }
                             | not (tid `Map.member` threads) =
    return (Trace.Nil (InternalError ("assertion failure: " ++ ppIOSimThreadId tid ++ " not in threads")))

reschedule simstate@SimState { runqueue, threads,
                               control = control@(ControlFollow ((tid,tstep):_) _),
                               curTime = time, clockEpoch } =
    fmap (SimPORTrace time tid tstep Nothing (EventReschedule control)) $
    invariant Nothing simstate $
    let thread = threads Map.! tid in
    assert (threadId thread == tid) $
    --assert (threadStep thread == tstep) $
    if threadStep thread /= tstep then
      error $ "Thread step out of sync\n"
           ++ "  runqueue:    "++show runqueue++"\n"
           ++ "  follows:     "++show tid++", step "++show tstep++"\n"
           ++ "  actual step: "++show (threadStep thread)++"\n"
           ++ "Thread:\n" ++ show thread ++ "\n"
    else
    let !thread'   = refreshVClock clockEpoch thread
        !simstate' = simstate { runqueue = PSQ.delete (Down tid) runqueue
                              , threads  = Map.delete tid threads }
    in schedule thread' simstate'

-- When there is no current running thread but the runqueue is non-empty then
-- schedule the next one to run.
reschedule simstate@SimState{ runqueue, threads, clockEpoch }
    | Just (Down !tid, _, _, runqueue') <- PSQ.minView runqueue =
    invariant Nothing simstate $

    let !thread    = refreshVClock clockEpoch (threads Map.! tid)
        !simstate' = simstate { runqueue = runqueue'
                              , threads  = Map.delete tid threads }
    in schedule thread simstate'

-- But when there are no runnable threads, we advance the time to the next
-- timer event, or stop.
reschedule simstate@SimState{ threads, timers, curTime = time, races } =
    invariant Nothing simstate $

    -- time is moving on
    --Debug.trace ("Rescheduling at "++show time++", "++
      --show (length (concatMap stepInfoRaces (activeRaces races++completeRaces races)))++" races") $

    -- important to get all events that expire at this time
    case removeMinimums timers of
      Nothing -> return (traceFinalRacesFound simstate $
                         TraceDeadlock time ( labelledThreads
                                            . Map.filter (not . isThreadDone)
                                            . programThreads
                                            $ threads
                                            ))

      Just (tmids, time', fired, timers') -> assert (time' >= time) $ do

        let -- For each 'timeout' action where the timeout has fired, start a
            -- new thread to execute throwTo to interrupt the action.
            !timeoutExpired = [ (tid, tmid, lock)
                              | TimerTimeout tid tmid lock <- fired ]

        -- all open races will be completed and reported at this time
        !simstate'' <- forkTimerThreads (zip tmids fired)
                   =<< forkTimeoutInterruptThreads timeoutExpired
                                                   (startRaceWindow simstate)
        !trace <- reschedule simstate'' { curTime = time'
                                        , timers  = timers' }
        let traceEntries =
                     -- the threads which fire the timers report whether they
                     -- fired, see `forkTimerThreads`
                     [ ( time', ThreadId [-1], -1, Just "timer"
                       , EventThreadForked tid')
                     | Timer tid' _ <- fired ]
                  ++ [ ( time', ThreadId [-1], -1, Just "register delay timer"
                       , EventThreadForked tid')
                     | TimerRegisterDelay tid' _ <- fired ]
                  ++ [ ( time', ThreadId [-1], -1, Just "thread delay timer"
                       , EventThreadForked tid')
                     | TimerThreadDelay _ _ (tid', _) _ <- fired ]
                  ++ [ ( time', tid, -1, Just "timeout timer"
                       , EventTimeoutFired tmid)
                     | (tid, tmid, _) <- timeoutExpired ]
                  ++ [ ( time', tid, -1, Just "forked thread"
                       , EventThreadForked tid)
                     | (tid, _, _) <- timeoutExpired ]

        return $
          traceFinalRacesFound simstate $
          traceMany traceEntries trace

unblockThreads :: forall s a.
                  Bool -- ^ `True` if we are blocked on STM
               -> VectorClock
               -> [IOSimThreadId]
               -> SimState s a
               -> ([IOSimThreadId], SimState s a)
unblockThreads !onlySTM vClock wakeup simstate@SimState {runqueue, threads} =
    -- To preserve our invariants (that threadBlocked is correct)
    -- we update the runqueue and threads together here
    (unblockedIds, simstate')
  where
    -- Built eagerly: every caller uses the new state, and a lazy one would
    -- hold all the fields of `simstate`.
    !simstate' = simstate { runqueue = foldr insertThread runqueue unblocked,
                            threads  = threads'
                          }

    -- can only unblock if the thread exists and is blocked (not running)
    unblocked :: [Thread s a]
    !unblocked = [ thread
                 | tid <- wakeup
                 , thread <-
                     case Map.lookup tid threads of
                       Just   Thread { threadStatus = ThreadRunning }
                         -> [ ]
                       Just t@Thread { threadStatus = ThreadBlocked BlockedOnSTM }
                         -> [t]
                       Just t@Thread { threadStatus = ThreadBlocked _ }
                         | onlySTM
                         -> [ ]
                         | otherwise
                         -> [t]
                       Just   Thread { threadStatus = ThreadDone } -> [ ]
                       Nothing -> [ ]
                 ]

    unblockedIds :: [IOSimThreadId]
    !unblockedIds = map threadId unblocked

    -- and in which case we mark them as now running
    !threads'  = List.foldl'
                   (flip (Map.adjust
                     (\t -> t { threadStatus = ThreadRunning,
                                threadVClock = vClock `leastUpperBoundVClock` threadVClock t })))
                   threads unblockedIds

-- | This function receives a list of TimerTimeout values that represent threads
-- for which the timeout expired and kills the running thread if needed.
--
-- This function is responsible for the second part of the race condition issue
-- and relates to the 'schedule's 'TimeoutFrame' locking explanation (here is
-- where the assassin threads are launched. So, as explained previously, at this
-- point in code, the timeout expired so we need to interrupt the running
-- thread. If the running thread finished at the same time the timeout expired
-- we have a race condition. To deal with this race condition what we do is
-- look at the lock value. If it is 'Locked' this means that the running thread
-- already finished (or won the race) so we can safely do nothing. Otherwise, if
-- the lock value is 'NotLocked' we need to acquire the lock and launch an
-- assassin thread that is going to interrupt the running one. Note that we
-- should run this interrupting thread in an unmasked state since it might
-- receive a 'ThreadKilled' exception.
--
forkTimeoutInterruptThreads :: forall s a.
                               [(IOSimThreadId, TimeoutId, TMVar (IOSim s) IOSimThreadId)]
                            -> SimState s a
                            -> ST s (SimState s a)
forkTimeoutInterruptThreads timeoutExpired simState =
  foldlM (\st@SimState{ runqueue, threads }
           (t, TMVar lock)
          -> do
            v <- execReadTVar lock
            return $ case v of
              Nothing -> st { runqueue = insertThread t runqueue,
                              threads  = Map.insert (threadId t) t threads
                            }
              Just _  -> st
          )
          simState'
          throwToThread

  where
    -- we launch a thread responsible for throwing an AsyncCancelled exception
    -- to the thread which timeout expired
    throwToThread :: [(Thread s a, TMVar (IOSim s) IOSimThreadId)]

    (simState', throwToThread) = List.mapAccumR fn simState timeoutExpired
      where
        fn :: SimState s a
           -> (IOSimThreadId, TimeoutId, TMVar (IOSim s) IOSimThreadId)
           -> (SimState s a, (Thread s a, TMVar (IOSim s) IOSimThreadId))
        fn state@SimState { threads } (tid, tmid, lock) =
          let t = case tid `Map.lookup` threads of
                    Just t' -> t'
                    Nothing -> error ("IOSimPOR: internal error: unknown thread " ++ show tid)
              nextId   = threadNextTId t
              tid'     = childThreadId (threadRacy t) tid nextId

              -- assassin thread
              action :: IOSim s ()
              action = do
                mtid <- myThreadId
                v2 <- atomically $ tryPutTMVar lock mtid
                when v2 $
                  throwTo tid (toException (TimeoutException tmid))

           in ( state { threads = Map.insert tid t { threadNextTId = succ nextId } threads }
              , ( Thread { threadId      = tid',
                           threadControl = ThreadControl (runIOSim action) ForkFrame,
                           threadStatus  = ThreadRunning,
                           threadMasking = Unmasked,
                           threadThrowTo = [],
                           threadClockId = threadClockId t,
                           threadLabel   = Just "timeout-forked-thread",
                           threadNextTId = 1,
                           threadNextTimerTId
                                         = 1,
                           threadStep    = 0,
                           threadVClock  = insertVClock tid' 0 (threadVClock t),
                           threadPendingVClock
                                         = bottomVClock,
                           threadEffect  = mempty,
                           threadWaitsOn = Set.empty,
                           threadRacy    = threadRacy t
                         }
                , lock
                )
              )


-- | Fork a thread for each fired `newTimeout`, `registerDelay` or
-- `threadDelay` timer.  The thread writes the `TVar` of the timer, which wakes
-- up the threads blocked on it, or wakes up the thread which sleeps in the
-- `threadDelay`.
--
-- The thread is racy if the thread which created the timer is (see
-- `timerThreadId`): then its step races with the steps of other threads at
-- this time which access the `TVar`, e.g. of a thread which reads it when its
-- own `threadDelay` ends, or which throw to the thread which sleeps, so either
-- order is explored.
--
-- These threads run before any other thread (see `RunQueue`): in the default
-- schedule, the timers fire before the other threads run at this time.
--
-- The threads report that the timer fired (`EventTimerFired`,
-- `EventRegisterDelayFired`, `EventThreadDelayFired`) only when they do fire
-- it: a `newTimeout` timer may have been cancelled, and the thread which sleeps
-- in a `threadDelay` may have been interrupted, by a step which comes first.
-- `newTimeout` and `registerDelay` timers report it in the step after the
-- transaction which writes the `TVar`.
--
forkTimerThreads :: forall s a.
                    [(TimeoutId, TimerCompletionInfo s)]
                 -> SimState s a
                 -> ST s (SimState s a)
forkTimerThreads fired simState = foldlM forkTimerThread simState fired
  where
    forkTimerThread :: SimState s a
                    -> (TimeoutId, TimerCompletionInfo s)
                    -> ST s (SimState s a)
    forkTimerThread st (tmid, Timer tid var) = do
      vClock <- readSTRef (tvarVClock var)
      return $ fork st (tid, 0) "timer" vClock
             $ atomicallyThenEmit (EventTimerFired tmid) $
                readTVar var >>= \case
                  TimeoutPending   -> writeTVar var TimeoutFired >> return True
                  TimeoutFired     -> error "MonadTimer(Sim): invariant violation"
                  TimeoutCancelled -> return False

    forkTimerThread st (tmid, TimerRegisterDelay tid var) = do
      vClock <- readSTRef (tvarVClock var)
      return $ fork st (tid, 0) "register delay timer" vClock
             $ atomicallyThenEmit (EventRegisterDelayFired tmid) $
                writeTVar var True >> return True

    forkTimerThread st (_, TimerThreadDelay tid tmid stepId vClock) =
      return $ fork st stepId "thread delay timer" vClock
             $ WakeUpFromDelay tid tmid (Return ())

    forkTimerThread st (_, TimerTimeout {}) = return st

    -- Run the transaction, then emit the event if it returns `True`.
    --
    -- The event should be logged before the transaction commits, in the same
    -- step, since the timer fires when it commits.  But whether it fires is
    -- known only after the transaction ran, so the event is logged in the
    -- next step of the thread.  In the default schedule that step runs right
    -- after the commit, since these threads run first, but in a replayed
    -- schedule steps of other threads may come between the two.
    atomicallyThenEmit :: SimEventType -> STM s Bool -> SimA s ()
    atomicallyThenEmit ev stm =
      unIOSim (atomically stm) $ \wrote ->
        if wrote then EmitEvent ev (Return ())
                 else Return ()


    fork :: SimState s a
         -> StepId
         -- ^ the id of the thread, and the number of its step
         -> ThreadLabel
         -> VectorClock
         -- ^ the vector clock of the step which created the timer: the timer
         -- fires after it
         -> SimA s ()
         -> SimState s a
    fork st@SimState { runqueue, threads } (tid, step) label vClock action =
      let thread = Thread { threadId      = tid,
                            threadControl = ThreadControl action ForkFrame,
                            threadStatus  = ThreadRunning,
                            threadMasking = Unmasked,
                            threadThrowTo = [],
                            threadClockId = ClockId [],
                            threadLabel   = Just label,
                            threadNextTId = 1,
                            threadNextTimerTId
                                          = 1,
                            threadStep    = step,
                            threadVClock  = insertVClock tid step vClock,
                            threadPendingVClock
                                          = bottomVClock,
                            threadEffect  = mempty,
                            threadWaitsOn = Set.empty,
                            threadRacy    = isRacyThreadId tid
                          }
      in -- the thread which fired the previous `threadDelay` timer of the
         -- same thread terminated: timers fire when no thread is runnable
         assert (tid `Map.notMember` threads)
         st { runqueue = insertThread thread runqueue,
              threads  = Map.insert tid thread threads }


data TimeoutLock s =
  TimeoutLock
    TimeoutId
    (TMVar (IOSim s) IOSimThreadId)


-- | Close the lock of a `TimeoutFrame` in the step which leaves it, and
-- return the assassin which holds it, if any.
--
-- We close the `lock` in `ST`, rather than in an action the thread runs
-- later: committing a transaction yields, and the assassin could take the
-- lock, and throw, after the frame is gone.
--
closeTimeoutLock
  :: TimeoutLock s
  -> ST s (Maybe IOSimThreadId)
closeTimeoutLock (TimeoutLock _tmid (TMVar lock)) = do
  v <- execReadTVar lock
  case v of
    -- The assassin has not taken the lock: fill it, so that it never will.
    -- Only the constructor is ever inspected.
    Nothing  -> execWriteTVar lock (Just undefined)
             >> pure Nothing
    Just tid -> pure (Just tid)


-- | Iterate through the control stack to find an enclosing exception handler
-- of the right type, or unwind all the way to the top level for the thread.
--
-- Also return if it's the main thread or a forked thread since we handle the
-- cases differently.
--
unwindControlStack :: forall s a.
                      SomeException
                   -> Thread s a
                   -> Timeouts s
                   -> ( Either Bool (Thread s a)
                      , Timeouts s
                      , [TimeoutLock s]
                      )
                   -- ^ a tuple containing:
                   --
                   -- * returns cleanly or on `MainFrame` / `ForkFrame`
                   -- * timers without the timeout in the `TimeoutFrame`
                   --   corresponding to `e`
                   -- * timeout locks from all `TimeoutFrame`s which we unwind
                   --
unwindControlStack e = \thread timers ->
    case threadControl thread of
      ThreadControl _ ctl ->
        unwind thread ctl timers []
  where
    unwind :: forall s' c.
              Thread s a
           -> ControlStack s' c a
           -> Timeouts s
           -> [TimeoutLock s']
           -> (Either Bool (Thread s' a), Timeouts s, [TimeoutLock s'])
    unwind _  MainFrame                 timers locks = (Left True, timers, reverse locks)
    unwind _  ForkFrame                 timers locks = (Left False, timers, reverse locks)
    unwind thread (MaskFrame _k maskst' ctl) timers locks = unwind thread { threadMasking = maskst' } ctl timers locks

    unwind thread (CatchFrame handler k ctl) timers locks =
      case fromException e of
        -- not the right type, unwind to the next containing handler
        Nothing -> unwind thread ctl timers locks

        -- Ok! We will be able to continue the thread with the handler
        -- followed by the continuation after the catch
        Just e' -> ( Right thread {
                          -- As per async exception rules, the handler is run
                          -- masked
                         threadControl = ThreadControl (handler e')
                                                       (MaskFrame k (threadMasking thread) ctl),
                         threadMasking = atLeastInterruptibleMask (threadMasking thread)
                       }
                   , timers
                   , reverse locks
                   )

    -- Either Timeout fired or the action threw an exception.
    -- - If Timeout fired, then it was possibly during this thread's execution
    --   so we need to run the continuation with a Nothing value.
    -- - If the timeout action threw an exception we need to keep unwinding the
    --   control stack looking for a handler to this exception.
    unwind thread (TimeoutFrame tmid lock k ctl) timers locks =
        case fromException e of
          -- Exception came from timeout expiring
          Just (TimeoutException tmid')  | tmid == tmid' ->
            (Right thread { threadControl = ThreadControl (k Nothing) ctl }, timers', reverse locks)
            -- Exception came from a different exception.  The cleanup of the
            -- lock kills the assassin, which retracts its pending exception, if
            -- any.
          _ -> unwind thread
                      ctl
                      timers'
                      (TimeoutLock tmid lock : locks)
      where
        -- Remove the timeout associated with the 'TimeoutFrame'.
        timers' = IPSQ.delete (coerce tmid) timers

    unwind thread (DelayFrame tmid _k ctl) timers locks =
        unwind thread ctl timers' locks
      where
        -- Remove the timeout associated with the 'DelayFrame'.
        timers' = IPSQ.delete (coerce tmid) timers

    atLeastInterruptibleMask :: MaskingState -> MaskingState
    atLeastInterruptibleMask Unmasked = MaskedInterruptible
    atLeastInterruptibleMask ms       = ms


removeMinimums :: (Coercible Int k, Ord p)
               => IntPSQ p a
               -> Maybe ([k], p, [a], IntPSQ p a)
removeMinimums = \psq -> coerce $
    case IPSQ.minView psq of
      Nothing              -> Nothing
      Just (k, p, x, psq') -> Just (collectAll [k] p [x] psq')
  where
    collectAll ks p xs psq =
      case IPSQ.minView psq of
        Just (k, p', x, psq')
          | p == p' -> collectAll (k:ks) p (x:xs) psq'
        _           -> (reverse ks, p, reverse xs, psq)

traceMany :: [(SI.Time, IOSimThreadId, Int, Maybe ThreadLabel, SimEventType)]
          -> SimTrace a -> SimTrace a
traceMany []                                   trace = trace
traceMany ((time, tid, tstep, tlbl, event):ts) trace =
    SimPORTrace time tid tstep tlbl event (traceMany ts trace)

lookupThreadLabel :: IOSimThreadId -> Map IOSimThreadId (Thread s a) -> Maybe ThreadLabel
lookupThreadLabel tid threads = join (threadLabel <$> Map.lookup tid threads)


-- | The most general method of running 'IOSim' is in 'ST' monad.  One can
-- recover failures or the result from 'SimTrace' with 'traceResult', or access
-- 'TraceEvent's generated by the computation with 'traceEvents'.  A slightly
-- more convenient way is exposed by 'runSimTrace'.
--
runSimTraceST :: forall s a. IOSim s a -> ST s (SimTrace a)
runSimTraceST mainAction =
    controlSimTraceST
      Nothing
      0
      ControlDefault
      (const False)
      mainAction

controlSimTraceST :: Maybe Int
                  -> Int
                  -- ^ debug level, see `explorationDebugLevel`; at 2 or more
                  -- the trace contains `EventRaces`
                  -> ScheduleControl
                  -> (Maybe ThreadLabel -> Bool)
                  -> IOSim s a
                  -> ST s (SimTrace a)
controlSimTraceST limit debugLevel control racyByLabel mainAction =
  SimPORTrace (curTime initialState)
              threadId
              0
              threadLabel
              (EventSimStart control)
  <$> schedule mainThread initialState { control  = control,
                                         control0 = control,
                                         perStepTimeLimit = limit,
                                         racyByLabel,
                                         traceDebug = debugLevel >= 2
                                       }
  where
    threadLabel = Just "main"
    threadRacy  = racyByLabel threadLabel
    threadId    = if threadRacy
                    then RacyThreadId []
                    else ThreadId []
    mainThread  =
      Thread {
        threadId,
        threadControl = ThreadControl (runIOSim mainAction) MainFrame,
        threadStatus  = ThreadRunning,
        threadMasking = Unmasked,
        threadThrowTo = [],
        threadClockId = ClockId [],
        threadLabel,
        threadNextTId = 1,
        threadNextTimerTId
                      = 1,
        threadStep    = 0,
        threadVClock  = insertVClock threadId 0 bottomVClock,
        threadPendingVClock
                      = bottomVClock,
        threadEffect  = mempty,
        threadWaitsOn = Set.empty,
        threadRacy
      }


--
-- Executing STM Transactions
--

execAtomically :: forall s a c.
                  SI.Time
               -> IOSimThreadId
               -> Maybe ThreadLabel
               -> VarId
               -> StmA s a
               -> (StmTxResult s a -> ST s (SimTrace c))
               -> ST s (SimTrace c)
execAtomically !time !tid !tlbl !nextVid0 !action0 !k0 =
    go AtomicallyFrame Map.empty Map.empty [] [] nextVid0 action0
  where
    go :: forall b.
          StmStack s b a
       -> Map TVarId (SomeTVar s)  -- set of vars read
       -> Map TVarId (SomeTVar s)  -- set of vars written
       -> [SomeTVar s]             -- vars written in order (no dups)
       -> [SomeTVar s]             -- vars created in order
       -> VarId                   -- var fresh name supply
       -> StmA s b
       -> ST s (SimTrace c)
    go !ctl !read !written !writtenSeq !createdSeq !nextVid !action =
      assert localInvariant $
      case action of
      ReturnStm x ->
        case ctl of
        AtomicallyFrame -> do
          -- Trace each created TVar
          !ds  <- traverse (\(SomeTVar tvar) -> traceTVarST tvar True) createdSeq
          -- Trace & commit each TVar
          !ds' <- Map.elems <$> traverse
                    (\(SomeTVar tvar) -> do
                        tr <- traceTVarST tvar False
                        !_ <- commitTVar tvar
                        -- Also assert the data invariant that outside a tx
                        -- the undo stack is empty:
                        undos <- readTVarUndos tvar
                        assert (null undos) $ return tr
                    ) written

          -- Return the vars written, so readers can be unblocked
          k0 $ StmTxCommitted x (reverse writtenSeq)
                                (Map.elems read)
                                (reverse createdSeq)
                                (mapMaybe (\TraceValue { traceDynamic }
                                            -> toDyn <$> traceDynamic)
                                          $ ds ++ ds')
                                (mapMaybe traceString $ ds ++ ds')
                                nextVid

        BranchFrame _b k writtenOuter writtenOuterSeq createdOuterSeq ctl' -> do
          -- The branch has successfully completed the transaction. Hence,
          -- the alternative branch can be ignored.
          -- Commit the TVars written in this sub-transaction that are also
          -- in the written set of the outer transaction
          !_ <- traverse_ (\(SomeTVar tvar) -> commitTVar tvar)
                          (Map.intersection written writtenOuter)
          -- Merge the written set of the inner with the outer
          let written'    = Map.union written writtenOuter
              writtenSeq' = filter (\(SomeTVar tvar) ->
                                      tvarId tvar `Map.notMember` writtenOuter)
                                    writtenSeq
                         ++ writtenOuterSeq
              createdSeq' = createdSeq ++ createdOuterSeq
          -- Skip the orElse right hand and continue with the k continuation
          go ctl' read written' writtenSeq' createdSeq' nextVid (k x)

      ThrowStm e -> do
        -- Revert all the TVar writes
        !_ <- traverse_ (\(SomeTVar tvar) -> revertTVar tvar) written
        case ctl of
          AtomicallyFrame -> do
            k0 $ StmTxAborted (Map.elems read) (toException e)

          BranchFrame (CatchStmA h) k writtenOuter writtenOuterSeq createdOuterSeq ctl' -> do
            -- Execute the left side in a new frame with an empty written set.
            -- but preserve ones that were set prior to it, as specified in the
            -- [stm](https://hackage.haskell.org/package/stm/docs/Control-Monad-STM.html#v:catchSTM) package.
            let ctl'' = BranchFrame NoOpStmA k writtenOuter writtenOuterSeq createdOuterSeq ctl'
            go ctl'' read Map.empty [] [] nextVid (h e)

          BranchFrame (OrElseStmA _r) _k writtenOuter writtenOuterSeq createdOuterSeq ctl' -> do
            go ctl' read writtenOuter writtenOuterSeq createdOuterSeq nextVid (ThrowStm e)

          BranchFrame NoOpStmA _k writtenOuter writtenOuterSeq createdOuterSeq ctl' -> do
            go ctl' read writtenOuter writtenOuterSeq createdOuterSeq nextVid (ThrowStm e)

      CatchStm a h k -> do
        -- Execute the left side in a new frame with an empty written set
        let ctl' = BranchFrame (CatchStmA h) k written writtenSeq createdSeq ctl
        go ctl' read Map.empty [] [] nextVid a

      Retry -> do
        -- Always revert all the TVar writes for the retry
        !_ <- traverse_ (\(SomeTVar tvar) -> revertTVar tvar) written
        case ctl of
          AtomicallyFrame -> do
            -- Return vars read, so the thread can block on them
            k0 $! StmTxBlocked $! Map.elems read

          BranchFrame (OrElseStmA b) k writtenOuter writtenOuterSeq createdOuterSeq ctl' -> do
            -- Execute the orElse right hand with an empty written set
            let ctl'' = BranchFrame NoOpStmA k writtenOuter writtenOuterSeq createdOuterSeq ctl'
            go ctl'' read Map.empty [] [] nextVid b

          BranchFrame _ _k writtenOuter writtenOuterSeq createdOuterSeq ctl' -> do
            -- Retry makes sense only within a OrElse context. If it is a branch other than
            -- OrElse left side, then bubble up the `retry` to the frame above.
            -- Skip the continuation and propagate the retry into the outer frame
            -- using the written set for the outer frame
            go ctl' read writtenOuter writtenOuterSeq createdOuterSeq nextVid Retry

      OrElse a b k -> do
        -- Execute the left side in a new frame with an empty written set
        let ctl' = BranchFrame (OrElseStmA b) k written writtenSeq createdSeq ctl
        go ctl' read Map.empty [] [] nextVid a

      NewTVar mkId !mbLabel x k -> do
        !v <- execNewTVar (mkId nextVid) mbLabel x
        -- record a write to the TVar so we know to update its VClock
        let written' = Map.insert (tvarId v) (SomeTVar v) written
        -- save the value: it will be committed or reverted
        !_ <- saveTVar v
        go ctl read written' writtenSeq (SomeTVar v : createdSeq) (succ nextVid) (k v)

      LabelTVar !label tvar k -> do
        !_ <- writeSTRef (tvarLabel tvar) $! (Just label)
        go ctl read written writtenSeq createdSeq nextVid k

      TraceTVar tvar f k -> do
        !_ <- writeSTRef (tvarTrace tvar) (Just f)
        go ctl read written writtenSeq createdSeq nextVid k

      ReadTVar v k
        | tvarId v `Map.member` read -> do
            x <- execReadTVar v
            go ctl read written writtenSeq createdSeq nextVid (k x)
        | otherwise -> do
            x <- execReadTVar v
            let read' = Map.insert (tvarId v) (SomeTVar v) read
            go ctl read' written writtenSeq createdSeq nextVid (k x)

      WriteTVar v x k
        | tvarId v `Map.member` written -> do
            !_ <- execWriteTVar v x
            go ctl read written writtenSeq createdSeq nextVid k
        | otherwise -> do
            !_ <- saveTVar v
            !_ <- execWriteTVar v x
            let written' = Map.insert (tvarId v) (SomeTVar v) written
            go ctl read written' (SomeTVar v : writtenSeq) createdSeq nextVid k

      SayStm msg k -> do
        trace <- go ctl read written writtenSeq createdSeq nextVid k
        -- TODO: step
        return $ SimPORTrace time tid (-1) tlbl (EventSay msg) trace

      OutputStm x k -> do
        trace <- go ctl read written writtenSeq createdSeq nextVid k
        -- TODO: step
        return $ SimPORTrace time tid (-1) tlbl (EventLog x) trace

      LiftSTStm st k -> do
        x <- strictToLazyST st
        go ctl read written writtenSeq createdSeq nextVid (k x)

      FixStm f k -> do
        r <- newSTRef (throw NonTermination)
        x <- unsafeInterleaveST $ readSTRef r
        let k' = unSTM (f x) $ \x' ->
                    LiftSTStm (lazyToStrictST (writeSTRef r x')) (\() -> k x')
        go ctl read written writtenSeq createdSeq nextVid k'

      where
        localInvariant =
            Map.keysSet written
         == Set.fromList ([ tvarId tvar | SomeTVar tvar <- writtenSeq ]
                       ++ [ tvarId tvar | SomeTVar tvar <- createdSeq ])


-- | Special case of 'execAtomically' supporting only var reads and writes
--
execAtomically' :: StmA s () -> ST s [SomeTVar s]
execAtomically' = go Map.empty
  where
    go :: Map TVarId (SomeTVar s)  -- set of vars written
       -> StmA s ()
       -> ST s [SomeTVar s]
    go !written action = case action of
      ReturnStm () -> do
        return (Map.elems written)
      ReadTVar v k  -> do
        x <- execReadTVar v
        go written (k x)
      WriteTVar v x k
        | tvarId v `Map.member` written -> do
            !_ <- execWriteTVar v x
            go written k
        | otherwise -> do
            !_ <- saveTVar v
            !_ <- execWriteTVar v x
            let written' = Map.insert (tvarId v) (SomeTVar v) written
            go written' k
      _ -> error "execAtomically': only for special case of reads and writes"


-- | The end of a transaction, also of the primitives which stand for one
-- (`NewTVarIO`, `ReadTVarIO`).
atomicallyResult :: forall s a b x.
                    Thread s a
                 -> SimState s a
                 -> ControlStack s b a
                 -> (x -> SimA s b)
                 -> StmTxResult s x
                 -> ST s (SimTrace a)
atomicallyResult thread@Thread{ threadId     = tid,
                                threadLabel  = tlbl,
                                threadStep   = tstep,
                                threadVClock = vClock,
                                threadEffect = effect }
                 simstate@SimState{ threads, curTime = time }
                 tctl k = \case
    StmTxCommitted x written read created
                     tvarDynamicTraces tvarStringTraces nextVid' -> do
      (wakeup, wokeby) <- threadsUnblockedByWrites written
      mapM_ (\(SomeTVar tvar) -> unblockAllThreadsFromTVar tvar) written
      vClockRead <- leastUpperBoundTVarVClocks read
      read' <- mapM someTVarToLabelled read
      written' <- mapM someTVarToLabelled written
      let vClock'     = vClock `leastUpperBoundVClock` vClockRead
          effect'     = effect
                     <> readEffects read'
                     <> writeEffects written'
                     <> wakeupEffects unblocked
                     <> waitsOnEffects threads unblocked
          thread'     = thread { threadControl = ThreadControl (k x) tctl,
                                 threadVClock  = vClock',
                                 threadEffect  = effect' }
          (unblocked,
           simstate') = unblockThreads True vClock' wakeup simstate
      sequence_ [ modifySTRef (tvarVClock r) (leastUpperBoundVClock vClock')
                | SomeTVar r <- created ++ written ]
      written'' <- traverse (\(SomeTVar tvar) -> labelledTVarId tvar) written
      created' <- traverse (\(SomeTVar tvar) -> labelledTVarId tvar) created
      -- We deschedule a thread after a transaction... another may have woken up.
      !trace <- deschedule Yield thread' simstate' { nextVid  = nextVid' }
      return $
        SimPORTrace time tid tstep tlbl (EventTxCommitted written'' created' (Just effect')) $
        traceMany
          [ (time, tid', (-1), tlbl', EventTxWakeup vids')
          | tid' <- unblocked
          , let tlbl' = lookupThreadLabel tid' threads
          , let Just vids' = Set.toList <$> Map.lookup tid' wokeby ] $
        traceMany
          [ (time, tid, tstep, tlbl, EventLog tr)
          | tr <- tvarDynamicTraces
          ] $
        traceMany
          [ (time, tid, tstep, tlbl, EventSay str)
          | str <- tvarStringTraces
          ] $
        SimPORTrace time tid tstep tlbl (EventUnblocked unblocked) $
        SimPORTrace time tid tstep tlbl (EventDeschedule Yield) $
          trace

    StmTxAborted read e -> do
      -- schedule this thread to immediately raise the exception
      vClockRead <- leastUpperBoundTVarVClocks read
      read' <- mapM someTVarToLabelled read
      let effect' = effect <> readEffects read'
          thread' = thread { threadControl = ThreadControl (Throw e) tctl,
                             threadVClock  = vClock `leastUpperBoundVClock` vClockRead,
                             threadEffect  = effect' }
      trace <- schedule thread' simstate
      return $ SimPORTrace time tid tstep tlbl (EventTxAborted (Just effect'))
             $ trace

    StmTxBlocked read -> do
      mapM_ (\(SomeTVar tvar) -> blockThreadOnTVar tid tvar) read
      vids <- traverse (\(SomeTVar tvar) -> labelledTVarId tvar) read
      vClockRead <- leastUpperBoundTVarVClocks read
      read' <- mapM someTVarToLabelled read
      let readEffect = readEffects read'
          effect' = effect <> readEffect
          thread' = thread { threadVClock  = vClock `leastUpperBoundVClock` vClockRead,
                             threadEffect  = effect',
                             threadWaitsOn = effectReads readEffect }
      !trace <- deschedule (Blocked BlockedOnSTM) thread' simstate
      return $ SimPORTrace time tid tstep tlbl (EventTxBlocked vids (Just effect'))
             $ SimPORTrace time tid tstep tlbl (EventDeschedule (Blocked BlockedOnSTM))
             $ trace


execNewTVar :: TVarId -> Maybe String -> a -> ST s (TVar s a)
execNewTVar !tvarId !mbLabel x = do
    tvarLabel   <- newSTRef mbLabel
    tvarCurrent <- newSTRef x
    tvarUndo    <- newSTRef []
    tvarBlocked <- newSTRef ([], Set.empty)
    tvarVClock  <- newSTRef bottomVClock
    tvarTrace   <- newSTRef Nothing
    return TVar {tvarId, tvarLabel,
                 tvarCurrent, tvarUndo, tvarBlocked, tvarVClock,
                 tvarTrace}

-- 'execReadTVar' is defined in `Control.Monad.IOSim.Type` and shared with /IOSim/

execWriteTVar :: TVar s a -> a -> ST s ()
execWriteTVar TVar{tvarCurrent} = writeSTRef tvarCurrent
{-# INLINE execWriteTVar #-}

saveTVar :: TVar s a -> ST s ()
saveTVar TVar{tvarCurrent, tvarUndo} = do
    -- push the current value onto the undo stack
    v   <- readSTRef tvarCurrent
    !vs <- readSTRef tvarUndo
    writeSTRef tvarUndo $! v:vs

revertTVar :: TVar s a -> ST s ()
revertTVar TVar{tvarCurrent, tvarUndo} = do
    -- pop the undo stack, and revert the current value
    !vs <- readSTRef tvarUndo
    !_  <- writeSTRef tvarCurrent (head vs)
    writeSTRef tvarUndo $! tail vs
{-# INLINE revertTVar #-}

commitTVar :: TVar s a -> ST s ()
commitTVar TVar{tvarUndo} = do
    !vs <- readSTRef tvarUndo
    -- pop the undo stack, leaving the current value unchanged
    writeSTRef tvarUndo $! tail vs
{-# INLINE commitTVar #-}

readTVarUndos :: TVar s a -> ST s [a]
readTVarUndos TVar{tvarUndo} = readSTRef tvarUndo

-- | Trace a 'TVar'.  It must be called only on 'TVar's that were new or
-- 'written.
traceTVarST :: TVar s a
            -> Bool -- true if it's a new 'TVar'
            -> ST s TraceValue
traceTVarST TVar{tvarCurrent, tvarUndo, tvarTrace} new = do
    mf <- readSTRef tvarTrace
    case mf of
      Nothing -> return TraceValue { traceDynamic = (Nothing :: Maybe ()), traceString = Nothing }
      Just f  -> do
        !vs <- readSTRef tvarUndo
        v   <- readSTRef tvarCurrent
        case (new, vs) of
          (True, _) -> f Nothing v
          (_, _:_)  -> f (Just $ last vs) v
          _         -> error "traceTVarST: unexpected tvar state"



leastUpperBoundTVarVClocks :: [SomeTVar s] -> ST s VectorClock
leastUpperBoundTVarVClocks tvars =
  foldr leastUpperBoundVClock bottomVClock <$>
    sequence [readSTRef (tvarVClock r) | SomeTVar r <- tvars]

--
-- Blocking and unblocking on TVars
--

readTVarBlockedThreads :: TVar s a -> ST s [IOSimThreadId]
readTVarBlockedThreads TVar{tvarBlocked} = fst <$> readSTRef tvarBlocked

blockThreadOnTVar :: IOSimThreadId -> TVar s a -> ST s ()
blockThreadOnTVar tid TVar{tvarBlocked} = do
    (tids, tidsSet) <- readSTRef tvarBlocked
    when (tid `Set.notMember` tidsSet) $ do
      let !tids'    = tid : tids
          !tidsSet' = Set.insert tid tidsSet
      writeSTRef tvarBlocked (tids', tidsSet')

unblockAllThreadsFromTVar :: TVar s a -> ST s ()
unblockAllThreadsFromTVar TVar{tvarBlocked} = do
    writeSTRef tvarBlocked ([], Set.empty)

-- | For each TVar written to in a transaction (in order) collect the threads
-- that blocked on each one (in order).
--
-- Also, for logging purposes, return an association between the threads and
-- the var writes that woke them.
--
threadsUnblockedByWrites :: [SomeTVar s]
                         -> ST s ([IOSimThreadId], Map IOSimThreadId (Set (Labelled TVarId)))
threadsUnblockedByWrites written = do
  tidss <- sequence
             [ (,) <$> labelledTVarId tvar <*> readTVarBlockedThreads tvar
             | SomeTVar tvar <- written ]
  -- Threads to wake up, in wake up order, annotated with the vars written that
  -- caused the unblocking.
  -- We reverse the individual lists because the tvarBlocked is used as a stack
  -- so it is in order of last written, LIFO, and we want FIFO behaviour.
  let wakeup = ordNub [ tid | (_vid, tids) <- tidss, tid <- reverse tids ]
      wokeby = Map.fromListWith Set.union
                                [ (tid, Set.singleton vid)
                                | (vid, tids) <- tidss
                                , tid <- tids ]
  return (wakeup, wokeby)

-- | An additional effect of the step whose writes unblock threads blocked in
-- STM, besides `wakeupEffects`: the step reads all the `TVar`s which the
-- unblocked threads wait on, although its transaction need not read them.
-- Any step of another thread which writes one of those `TVar`s could have
-- unblocked the thread instead; recording them as reads makes this step race
-- with every such step.
--
-- Reversing such a race lets the other step unblock the thread; the thread's
-- next step then races with this step's writes, and reversing that race runs
-- the thread before them, so it sees a different state, e.g. takes the other
-- branch of an `orElse`.
--
-- This is like `interruptEffect` of a `throwTo` which interrupts a blocked
-- transaction.  The effects of the unblocked threads' own steps are not
-- changed: only their wait sets are used.
--
waitsOnEffects :: Map IOSimThreadId (Thread s a) -> [IOSimThreadId] -> Effect
waitsOnEffects threads tids =
    mempty { effectReads = Set.unions [ threadWaitsOn thread
                                      | tid <- tids
                                      , Just thread <- [Map.lookup tid threads]
                                      ] }

ordNub :: Ord a => [a] -> [a]
ordNub = go Set.empty
  where
    go !_ [] = []
    go !s (x:xs)
      | x `Set.member` s = go s xs
      | otherwise        = x : go (Set.insert x s) xs

--
-- Steps
--

-- | Check if two steps can be reordered with a possibly different outcome.
--
racingSteps :: Step -- ^ an earlier step
            -> Step -- ^ a later step
            -> Bool
racingSteps s s' =
     -- is s executed by a racy thread
     isRacyThreadId (stepThreadId s)
     -- steps which belong to the same thread cannot race
  && stepThreadId s /= stepThreadId s'
     -- if s wakes up s' then s and s' cannot race
  && stepThreadId s' `Set.notMember` effectWakeup (stepEffect s)
     -- s effects races with s' effects or either one throws to the other
  && (  stepEffect s `racingEffects` stepEffect s'
     || throwsTo s s'
     || throwsTo s' s
     || cancelsChecked
     )
  where -- s1 throws to the thread of s2.  They race even if s2 has no effect:
        -- what the exception does depends on the state of the thread, which
        -- steps do not record as effects.  Such s2 can
        --
        -- * enter `mask_`, install or leave a handler, or terminate the thread,
        --   so the exception is raised before or after the change;
        -- * unmask, or terminate while masked: before that, a `throwTo` would
        --   block, so a thrower with a pending async exception raises that
        --   exception instead;
        -- * raise the exception, if it reached the thread first: a `throwTo`
        --   to a runnable, interruptible thread replaces what the thread runs
        --   next.
        --
        -- (If the thread was blocked, the `throwTo` woke it up, and the two
        -- steps do not race, see above.)
        --
        -- Reversing s1 and s2 may or may not change the outcome of the
        -- simulation.  Recording changes of the masking state and of the
        -- handlers, termination and output as effects would avoid some of the
        -- reversals which do not.
        throwsTo s1 s2 = stepThreadId s2 `Set.member` effectThrows (stepEffect s1)

        -- s cancels a pending async exception of the thread of s', which
        -- checks its pending async exceptions in s': if s' runs first, the
        -- exception is raised (or the thrower is woken up, if the thread of s'
        -- terminates), and s does not cancel it.
        --
        -- The other order (s checks, s' cancels a pending exception x of the
        -- same thread) does not race:
        --
        -- * if the check acted on x (raised it, or woke up its thrower when
        --   the thread terminated), the thrower is no longer blocked in
        --   `throwTo`, so s' does not cancel x;
        -- * otherwise x was not pending yet, or the check raised another
        --   exception: removing x does not change what the check does, and
        --   the two steps commute.
        cancelsChecked =
             stepThreadId s' `Set.member` effectCancelsPending (stepEffect s)
          && stepThreadId s' `Set.member` effectChecksPending  (stepEffect s')

currentStep :: Thread s a -> Step
currentStep Thread { threadId     = stepThreadId,
                     threadStep   = stepStep,
                     threadEffect = stepEffect,
                     threadVClock = stepVClock
                   } = Step {..}

-- | Step a thread and return the previous `StepId` and its `Effect`.
--
stepThread :: Thread s a -> (Thread s a, Effect)
stepThread thread@Thread { threadId     = tid,
                           threadStep   = tstep,
                           threadVClock = vClock } =
  ( thread { threadStep   = tstep+1,
             threadEffect = mempty,
             threadVClock = insertVClock tid (tstep+1) vClock
           },
    threadEffect thread
  )

-- | 'updateRaces' turns a current 'Step' into 'StepInfo', and updates all
-- 'activeRaces'.
--
-- We take care that steps can only race against threads in their
-- concurrent set. When this becomes empty, a step can be retired into
-- the "complete" category, but only if there are some steps racing
-- with it.
updateRaces :: Thread s a -> SimState s a -> Races
updateRaces Thread { threadId = tid }
            SimState{ races = races@Races { activeRaces = [] } }
  | isNotRacyThreadId tid
  -- There is nothing to update, and a step of a non-racy thread does not race,
  -- so its vector clock is not forced (see `refreshVClock`).
  = races

updateRaces thread@Thread { threadId = tid }
            SimState{ control, threads,
                      races = races@Races { activeRaces, stepLog, stepLogLength } } =
    let
        !newStep@Step{ stepEffect = newEffect } = currentStep thread

        -- The new step follows all the `activeRaces`.
        racesLogged
          | null activeRaces = races
          | otherwise        = races { stepLog       = newStep : stepLog,
                                       stepLogLength = stepLogLength + 1 }

        concurrent0 =
          Map.keysSet (Map.filter (\t -> not (isThreadDone t)
                                      && threadId t `Set.notMember`
                                         effectForks newEffect
                                  ) threads)

        -- A new step to add to the `activeRaces` list, given the
        -- `stepLogLength` after it.
        newStepInfo :: Int -> Maybe StepInfo
        newStepInfo logStart
                     | isNotRacyThreadId tid = Nothing
                       -- non-racy threads do not race

                     | Set.null concurrent   = Nothing
                       -- cannot race with nothing

                     | isBlocking
                     , Set.null (effectChecksPending newEffect)
                                             = Nothing
                     -- no need to defer a blocking transaction

                     | otherwise =
            Just $! StepInfo { stepInfoStep       = newStep',
                               stepInfoControl    = control,
                               stepInfoConcurrent = concurrent,
                               stepInfoNonDep     = [],
                               stepInfoLogStart   = logStart,
                               stepInfoRaces      = []
                             }
          where
            concurrent :: Set IOSimThreadId
            concurrent = concurrent0 Set.\\ effectWakeup newEffect

            isBlocking :: Bool
            isBlocking = isThreadBlocked thread && onlyReadEffect newEffect

            -- A blocking step which checks the pending async exceptions of its
            -- thread is interruptible: a later `throwTo` to the thread races
            -- with it, since if the `throwTo` comes first, the exception is
            -- raised before the step, e.g. outside of a handler which the step
            -- installs.  But there is still no need to defer it after a write:
            -- its reads are dropped, so only throws race with it.
            newStep' :: Step
            newStep' | isBlocking = newStep { stepEffect = newEffect { effectReads = Set.empty } }
                     | otherwise  = newStep

        -- Used to update each `StepInfo` in `activeRaces`: `Nothing` if it does
        -- not change.  Whether `newStep` happened after its step is not
        -- recorded here: the steps which did not are found in the `stepLog`
        -- when it is retired (see `retireStepInfo`).
        updateStepInfo :: StepInfo -> Maybe StepInfo
        updateStepInfo stepInfo@StepInfo { stepInfoStep       = step,
                                           stepInfoConcurrent = concurrent,
                                           stepInfoRaces  } =
          -- if this step depends on the previous step, or is not concurrent,
          -- then any threads that it wakes up become non-concurrent also.
          let !lessConcurrent = concurrent Set.\\ effectWakeup newEffect

              -- `step` happened before `newStep` (`newStep` happened after
              -- `step`)
              happensBefore   = step `happensBeforeStep` newStep in

          if tid `Set.notMember` concurrent
            -- `lessConcurrent` is a subset of `concurrent`
            then if Set.size lessConcurrent == Set.size concurrent
                   then Nothing
                   else Just stepInfo { stepInfoConcurrent = lessConcurrent }

            -- The core of IOSimPOR.  Detect if `newStep` is racing with any
            -- previous steps and update each `StepInfo`.
            else let theseStepsRace = step `racingSteps` newStep
                     -- `newStep` happens after any of the racing steps
                     afterRacingStep = any (`happensBeforeStep` newStep) stepInfoRaces

                     -- We will only record the first race with each thread.
                     -- Reversing the first race makes the next race detectable.
                     -- Thus we remove a thread from the concurrent set after the
                     -- first race.
                     !concurrent'
                       | happensBefore   = Set.delete tid lessConcurrent
                       | theseStepsRace  = Set.delete tid concurrent
                       | afterRacingStep = Set.delete tid concurrent
                       | otherwise       = concurrent

                     -- Here we record discovered races.  We only record a new
                     -- race if we are following the default schedule, to avoid
                     -- finding the same race in different parts of the search
                     -- space.
                     !stepInfoRaces'
                       | theseStepsRace && isDefaultSchedule control
                                   = newStep : stepInfoRaces
                       | otherwise =           stepInfoRaces

            in if    not happensBefore
                  && not theseStepsRace
                  && not afterRacingStep
                  && Set.null (effectForks newEffect)
                 then Nothing
                 else Just stepInfo { stepInfoConcurrent = effectForks newEffect
                                                           `Set.union` concurrent',
                                      stepInfoRaces      = stepInfoRaces'
                                    }

    in case normalizeRaces updateStepInfo racesLogged of
         races'@Races { activeRaces = activeRaces', stepLogLength = logStart } ->
           case newStepInfo logStart of
             Nothing -> races'
             -- `si` is concurrent with some threads, so it is active
             Just si -> races' { activeRaces = si : activeRaces' }


-- | Update each of the `activeRaces`, and retire the ones which are no longer
-- concurrent with any thread: into `completeRaces` if some steps race with
-- them, otherwise they are dropped.  The order of the `activeRaces` is kept,
-- and the retired ones are put, in order, in front of the `completeRaces`.
--
-- `update` gives `Nothing` for a `StepInfo` which does not change.
--
-- It runs once for each step, so it is done in a single pass which allocates
-- only the resulting lists, and keeps the part of the `activeRaces` after the
-- last `StepInfo` which changes.
normalizeRaces :: (StepInfo -> Maybe StepInfo) -> Races -> Races
{-# INLINE normalizeRaces #-}
normalizeRaces update Races{ activeRaces, completeRaces, stepLog, stepLogLength } =
    case go activeRaces of
      -- no step needs the `stepLog` any more
      ([],     complete, _) -> Races [] complete [] 0
      (active, complete, _) -> Races active complete stepLog stepLogLength
  where
    -- The new active and complete `StepInfo`s, and whether the active ones
    -- are the given list unchanged.
    go :: [StepInfo] -> ([StepInfo], [StepInfo], Bool)
    go [] = ([], completeRaces, True)
    go stepInfos@(stepInfo : stepInfos') =
      case go stepInfos' of
        (active, complete, unchanged) ->
          case update stepInfo of
            -- an active `StepInfo` has concurrent threads, so it stays active
            Nothing ->
              assert (not (Set.null (stepInfoConcurrent stepInfo))) $
              if unchanged
                then (stepInfos,          complete, True)
                else (stepInfo  : active, complete, False)

            Just stepInfo'@StepInfo { stepInfoConcurrent, stepInfoRaces }
              | not (Set.null stepInfoConcurrent)
              -> (stepInfo' : active, complete, False)

              | not (null stepInfoRaces)
              , !stepInfo'' <- retireStepInfo stepLog stepLogLength stepInfo'
              -> (active, stepInfo'' : complete, False)

              | otherwise
              -> (active, complete, False)


-- | Retire a step which has races into `completeRaces`: set its
-- `stepInfoNonDep`, the steps of the `stepLog` which follow it and did not
-- happen after it.  Every such retirement must go through this function.
--
-- It forces the whole list, so that it does not keep the `stepLog` alive.
retireStepInfo :: [Step] -> Int -> StepInfo -> StepInfo
retireStepInfo stepLog stepLogLength
               stepInfo@StepInfo { stepInfoStep = step, stepInfoLogStart } =
    stepInfo { stepInfoNonDep = nonDep (stepLogLength - stepInfoLogStart) stepLog }
  where
    nonDep :: Int -> [Step] -> [Step]
    nonDep 0 _ = []
    nonDep n (step' : steps)
      | step `happensBeforeStep` step'
      = nonDep (n - 1) steps
      | otherwise
      = let !steps' = nonDep (n - 1) steps in step' : steps'
    nonDep _ [] = error "retireStepInfo: the step log is too short"


-- When a thread terminates, we remove it from the concurrent thread
-- sets of active races.
threadTerminatesRaces :: IOSimThreadId -> Races -> Races
threadTerminatesRaces tid =
  normalizeRaces
    (\s@StepInfo{ stepInfoConcurrent } ->
      let concurrent' = Set.delete tid stepInfoConcurrent in
      -- `tid` was not concurrent with the step
      if Set.size concurrent' == Set.size stepInfoConcurrent
        then Nothing
        else Just s { stepInfoConcurrent = concurrent' })

-- We assume that steps do not race with later steps after a quiescent
-- period. Quiescent periods end when simulated time advances, thus we
-- are assuming here that all work is completed before a timer
-- triggers.

quiescentRaces :: Races -> Races
quiescentRaces Races{ activeRaces, completeRaces, stepLog, stepLogLength } =
  Races{ activeRaces = [],
         completeRaces = [ retireStepInfo stepLog stepLogLength
                                          s{stepInfoConcurrent = Set.empty}
                         | s <- activeRaces
                         , not (null (stepInfoRaces s))
                         ] ++ completeRaces,
         stepLog       = [],
         stepLogLength = 0 }


--
-- Schedule control
--

controlTargets :: StepId -> ScheduleControl -> Bool
controlTargets stepId
               (ControlAwait (ScheduleMod{ scheduleModTarget }:_)) =
  stepId == scheduleModTarget
controlTargets _stepId _ = False

followControl :: ScheduleControl -> ScheduleControl
followControl (ControlAwait (ScheduleMod { scheduleModInsertion } : mods)) =
               ControlFollow scheduleModInsertion mods
followControl (ControlAwait []) = error "Impossible: followControl (ControlAwait [])"
followControl ControlDefault{}  = error "Impossible: followControl ControlDefault{}"
followControl ControlFollow{}   = error "Impossible: followControl ControlFollow{}"

controlFollows :: StepId -> ScheduleControl -> Bool
controlFollows _stepId  ControlDefault               = True
controlFollows _stepId (ControlFollow [] _)          = True
controlFollows stepId  (ControlFollow (stepId':_) _) = stepId == stepId'
controlFollows stepId  (ControlAwait (smod:_))       = stepId /= scheduleModTarget smod
controlFollows _       (ControlAwait [])             = error "Impossible: controlFollows _ (ControlAwait [])"

advanceControl :: StepId -> ScheduleControl -> ScheduleControl
advanceControl (tid,step) control@(ControlFollow ((tid',step'):sids') tgts)
  | tid /= tid' =
      -- we are switching threads to follow the schedule
      --Debug.trace ("Switching threads from "++show (tid,step)++" to "++show (tid',step')++"\n") $
      control
  | step == step' =
      ControlFollow sids' tgts
  | otherwise =
      error $ concat
            [ "advanceControl ", show (tid,step)
            , " cannot follow step ", show step'
            , "\n"
            ]
advanceControl stepId (ControlFollow [] []) =
  ControlDefault
advanceControl stepId (ControlFollow [] tgts) =
  ControlAwait tgts
advanceControl stepId control =
  assert (not $ controlTargets stepId control) $
  control

--
-- Schedule modifications
--

stepStepId :: Step -> (IOSimThreadId, Int)
stepStepId Step{ stepThreadId = tid, stepStep = n } = (tid,n)

stepInfoToScheduleMods :: StepInfo -> [ScheduleMod]
stepInfoToScheduleMods
  StepInfo{ stepInfoStep    = step,
            stepInfoControl = control,
            stepInfoNonDep  = nondep,
            stepInfoRaces   = races
          } =
  -- It is actually possible for a later step that races with an earlier one
  -- not to *depend* on it in a happens-before sense. But we don't want to try
  -- to follow any steps *after* the later one.
  [ ScheduleMod
      { scheduleModTarget    = stepStepId step
      , scheduleModControl   = control
      , scheduleModInsertion = takeWhile (/=stepStepId step')
                                         (stepStepId `map` reverse nondep)
                            ++ [stepStepId step']
                            -- It should be unnecessary to include the delayed
                            -- step in the insertion, since the default
                            -- scheduling should run it anyway. Removing it may
                            -- help avoid redundant schedules.
                            -- ++ [stepStepId step]
      }
  | step' <- races ]

traceFinalRacesFound :: SimState s a -> SimTrace a -> SimTrace a
traceFinalRacesFound SimState{ control0 = control, races } =
    TraceRacesFound [extendScheduleControl control m | m <- scheduleMods]
  where
    scheduleMods :: [ScheduleMod]
    scheduleMods =
        concatMap stepInfoToScheduleMods
      . completeRaces
      . quiescentRaces
      $ races

-- Extend an existing schedule control with a newly discovered schedule mod
extendScheduleControl' :: ScheduleControl -> ScheduleMod -> ScheduleControl
extendScheduleControl' ControlDefault m = ControlAwait [m]
extendScheduleControl' (ControlAwait mods) m =
  case scheduleModControl m of
    ControlDefault     -> ControlAwait (mods++[m])
    ControlAwait mods' ->
      let common = length mods - length mods' in
      assert (common >= 0 && drop common mods==mods') $
      ControlAwait (take common mods++[m{ scheduleModControl = ControlDefault }])
    ControlFollow stepIds mods' ->
      let common = length mods - length mods' - 1
          m'     = mods !! common
          isUndo = scheduleModTarget m' `elem` scheduleModInsertion m
          m''    = m'{ scheduleModInsertion =
                         takeWhile (/=scheduleModTarget m)
                                   (scheduleModInsertion m')
                         ++
                         scheduleModInsertion m }
      in
      assert (common >= 0) $
      assert (drop (common+1) mods == mods') $
      if isUndo
        then ControlAwait mods          -- reject this mod... it's undoing a previous one
        else ControlAwait (take common mods++[m''])
extendScheduleControl' ControlFollow{} ScheduleMod{} =
  -- note: this case is impossible, since `extendScheduleControl'` first
  -- argument is either the initial `ControlDefault` or a result of calling
  -- `extendScheduleControl'` itself.
  error "Impossible: extendScheduleControl' ControlFollow{} ScheduleMod{}"

extendScheduleControl :: ScheduleControl -> ScheduleMod -> ScheduleControl
extendScheduleControl control m =
  let control' = extendScheduleControl' control m in
  {- Debug.trace (unlines ["",
                        "Extending "++show control,
                        "     with "++show m,
                        "   yields "++show control']) -}
  control'

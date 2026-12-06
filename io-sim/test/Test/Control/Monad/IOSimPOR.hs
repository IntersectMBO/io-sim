{-# LANGUAGE CPP           #-}
{-# LANGUAGE DeriveGeneric #-}

{-# OPTIONS_GHC -Wno-unused-top-binds #-}
{-# OPTIONS_GHC -Wno-incomplete-uni-patterns #-}

module Test.Control.Monad.IOSimPOR (tests) where

import Data.Fixed (Micro)
#if __GLASGOW_HASKELL__ >= 910
import Data.Foldable (traverse_)
#else
import Data.Foldable (foldl', traverse_)
#endif
import Data.Either (isLeft)
import Data.Functor (($>))
import Data.List qualified as List
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set

import System.Exit
import System.IO.Error (ioeGetErrorString, isUserError)

import Control.Exception (ArithException (..), AsyncException, ErrorCall (..))
import Control.Monad
import Control.Monad.Fix
import Control.Monad.Trans.Reader (runReaderT)

import Control.Concurrent.Class.MonadSTM
import Control.Monad.Class.MonadAsync
import Control.Monad.Class.MonadFork
import Control.Monad.Class.MonadSay
import Control.Monad.Class.MonadTest
import Control.Monad.Class.MonadThrow
import Control.Monad.Class.MonadTime.SI
import Control.Monad.Class.MonadTimer.SI
import Control.Monad.IOSim

import GHC.Generics

import Test.Control.Monad.IOSim (ActionDuration, TimeoutDuration,
           WithSanityCheck (..), ignoreSanityCheck, isSanityCheckIgnored,
           singleTimeoutExperiment, withSanityCheck)
import Test.Control.Monad.STM
import Test.Control.Monad.Utils

import Data.List.Trace qualified as Trace
import Test.QuickCheck
import Test.QuickCheck.Monadic (assert, run)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck

import System.IO.Unsafe

import Data.IORef
import Data.Time (secondsToDiffTime)
import Data.Void (Void)
import GHC.Conc (pseq)

tests :: TestTree
tests =
  testGroup "IOSimPOR"
  [ testGroup "schedule exploration"
    [ testProperty "propSimulates"    propSimulates
    , testProperty "propExploration"  propExploration
    , testProperty "no EventRaces"    unit_no_EventRaces
    , testGroup "issue113"
      [ testProperty "wakeup"         unit_issue113_wakeup
      , testProperty "racy"           unit_issue113_racy
      , testProperty "nonDep"         unit_issue113_nonDep
      ]
    , testGroup "throwTo races with a wake-up"
      [ testProperty "thrower runs first"
          (unit_throwTo_races_with_wakeup False)
      , testProperty "writer runs first"
          (unit_throwTo_races_with_wakeup True)
      ]
    , testGroup "cancelled throwTo races with a check of pending exceptions"
      [ testGroup (show checkPoint)
          [ testProperty "canceller runs first"
              (unit_cancelled_throwTo_races_with_check checkPoint False)
          , testProperty "target runs first"
              (unit_cancelled_throwTo_races_with_check checkPoint True)
          ]
      | checkPoint <- [minBound .. maxBound]
      ]
    , testProperty "cancelled throwTo checked by blocking in throwTo"
        unit_cancelled_throwTo_checked_in_throwTo
    , testProperty "cancelled throwTo checked by an expired timeout"
        unit_cancelled_throwTo_checked_by_timeout
    , testGroup "throwTo races with every step of its target"
      [ testGroup "a write"
          [ testProperty (unwords [ if handled then "handled," else "unhandled,"
                                  , runsFirst targetFirst ])
              (unit_throwTo_races_with_target_step handled targetFirst)
          | handled     <- [False, True]
          , targetFirst <- [False, True]
          ]
      , testGroup "entering mask_"
          [ testProperty (runsFirst targetFirst)
              (unit_throwTo_races_with_mask targetFirst)
          | targetFirst <- [False, True]
          ]
      , testGroup "installing a handler"
          [ testProperty (runsFirst targetFirst)
              (unit_throwTo_races_with_handler targetFirst)
          | targetFirst <- [False, True]
          ]
      , testGroup "unmasking"
          [ testProperty (runsFirst targetFirst)
              (unit_throwTo_races_with_unmask targetFirst)
          | targetFirst <- [False, True]
          ]
      , testGroup "terminating while masked"
          [ testProperty (runsFirst targetFirst)
              (unit_throwTo_races_with_masked_termination targetFirst)
          | targetFirst <- [False, True]
          ]
      , testGroup "output"
          [ testProperty (runsFirst targetFirst)
              (unit_throwTo_races_with_output targetFirst)
          | targetFirst <- [False, True]
          ]
      ]
    -- , testProperty "propPermutations" propPermutations
    ]
  , testGroup "IO simulator properties"
    [ testProperty "read/write graph (IOSim)" (withNumTests 1000 prop_stm_graph_sim)
    , testGroup "timeouts"
      [ testProperty "IOSim"                  (withNumTests 1000 prop_timers_ST)
      , testProperty "IOSim: no deadlock"     prop_timeout_no_deadlock_Sim
      , testProperty "timeout"                prop_timeout
      , testProperty "timeouts"               prop_timeouts
      , testProperty "stacked timeouts"       prop_stacked_timeouts
      , testProperty "stacked timeouts: all results explored"
                                              prop_stacked_timeouts_explored
      , testProperty "the action finishes when the timeout fires"
                                              (unit_timeout_tie False)
      , testProperty "a response arrives when the timeout fires"
                                              (unit_timeout_tie True)
      , testProperty "registerDelay fires when a forked thread reads it"
                                              (unit_registerDelay_tie False)
      , testProperty "registerDelay fires when the main thread reads it"
                                              (unit_registerDelay_tie True)
      , testProperty "newTimeout fires when a forked thread reads it"
                                              (unit_newTimeout_tie False)
      , testProperty "newTimeout fires when the main thread reads it"
                                              (unit_newTimeout_tie True)
      , testProperty "newTimeout fires when it is cancelled"
                                              unit_cancelTimeout_tie
      , testProperty "registerDelay timers wake up an orElse"
                                              unit_registerDelay_orElse
      , testProperty "waitEither on asyncs which finish together"
                                              unit_waitEither_tie
      , testProperty "the main thread returns when it is thrown to"
                                              unit_main_thrown_to
      , testProperty "a throwTo races with a blocking step of its target"
                                              unit_throwTo_blocking_step
      , testProperty "threadDelay fires only if it was not interrupted"
                                              unit_threadDelay_fired_event
      , testProperty "newTimeout fires only if it was not cancelled"
                                              unit_newTimeout_fired_event
      , testProperty "threadDelay ends when a forked thread is thrown to"
                                              (unit_threadDelay_tie False)
      , testProperty "threadDelay ends when the main thread is thrown to"
                                              (unit_threadDelay_tie True)
      , testProperty "timers fire first in the default schedule"
                                              unit_timers_fire_first
      , testProperty "timer thread ids do not depend on the schedule"
                                              unit_timer_thread_ids
      , testProperty "{register,thread}Delay" unit_registerDelay_threadDelay
        -- When unmasked, the exception of the assassin is raised as soon as
        -- it is thrown, so the paths these tests are for are never reached.
      , testProperty "assassin: pending throw"
      $ forall_masked_states unit_timeout_assassin_pending_throw
      , testProperty "assassin: holds the lock"
      $ forall_masked_states unit_timeout_assassin_holds_lock
      , testProperty "assassin: frame unwound"
      $ forall_masked_states unit_timeout_assassin_frame_unwound
      , testProperty "forwarded timeout exception"
                                              unit_timeout_forwarded_exception
      ]
    , testProperty "infinite simulation"      prop_explore_endless_simulation
    , testProperty "threadId order (IOSim)"   (withNumTests 1000 prop_threadId_order_order_Sim)
    , testProperty "forkIO order (IOSim)"     (withNumTests 1000 prop_fork_order_ST)
    , testGroup "throw/catch unit tests"
      [ testProperty "0" unit_catch_0
      , testProperty "1" unit_catch_1
      , testProperty "2" unit_catch_2
      , testProperty "3" unit_catch_3
      , testProperty "4" unit_catch_4
      , testProperty "5" unit_catch_5
      , testProperty "6" unit_catch_6
      ]
    , testGroup "masking state"
      [ testProperty "set (IOSim)"
      $ forall_masking_states unit_set_masking_state_ST

      , testProperty "unmask (IOSim)"
      $ forall_masking_states $ \ms  ->
        forall_masking_states $ \ms' -> unit_unmask_ST ms ms'

      , testProperty "fork (IOSim)"
      $ forall_masking_states unit_fork_masking_state_ST

      , testProperty "fork unmask (IOSim)"
      $ forall_masking_states $ \ms  ->
        forall_masking_states $ \ms' -> unit_fork_unmask_ST ms ms'

      , testProperty "catch (IOSim)"
      $ forall_masking_states unit_catch_throwIO_masking_state_ST

      , testProperty "catch: throwTo (IOSim)"
      $ forall_masking_states unit_catch_throwTo_masking_state_ST

      , testProperty "catch: throwTo async (IOSim)"
      $ forall_masking_states unit_catch_throwTo_masking_state_async_ST

      , testProperty "catch: throwTo async blocking (IOSim)"
      $ forall_masking_states unit_catch_throwTo_masking_state_async_mayblock_ST
      ]
    , testGroup "PropertyM callbacks"
      [ testProperty "happy path"      unit_monadicIOSimPOR_0
      , testProperty "failing assert"  unit_monadicIOSimPOR_1
      , testProperty "exception"       unit_monadicIOSimPOR_2
      ]
    , testProperty "evaluate unit test" unit_evaluate_0
    , testGroup "forkIO unit tests"
      [ testProperty "1" unit_fork_1
      ]
    , testGroup "async exception unit tests"
      [ testProperty "1"  unit_async_1
      , testProperty "3"  unit_async_3
      , testProperty "4"  unit_async_4
      , testProperty "5"  unit_async_5
      , testProperty "6"  unit_async_6
      , testProperty "7"  unit_async_7
      , testProperty "8"  unit_async_8
      , testProperty "9"  unit_async_9
      ]
    , testGroup "pending async exceptions: throwTo"
      [ testProperty "not overwritten by throwTo"
          unit_throwTo_does_not_overwrite_pending_exception_ST
      ]
    , testGroup "pending async exceptions"
      [ testProperty "raised when timeout returns, at blocking op"
          unit_timeout_raises_pending_exception_at_blocking_op_ST
      , testProperty "stacked timeouts: inner assassin not leaked"
          unit_timeout_stacked_pending_exception_ST
      , testProperty "forwarded timeout exception, rethrown"
          unit_timeout_forwarded_exception_rethrown_ST
      , testProperty "raised when timeout returns, on unmask"
          unit_timeout_raises_pending_exception_on_unmask_ST
      ]
    , testGroup "throwTo cancellation"
      [ testProperty "interrupted by a pending exception"
          unit_throwTo_interrupted_by_pending_exception_ST
      , testProperty "thrower killed"
          unit_throwTo_thrower_killed_ST
      , testProperty "thrower not woken"
          unit_throwTo_cancelled_thrower_not_woken_ST
      ]
    , testGroup "STM reference semantics"
      [ testProperty "Reference vs Sim"   prop_stm_referenceSim
      ]
    , testGroup "MonadFix instance"
      [ testProperty "purity"     prop_mfix_purity
      , testProperty "purity2"    prop_mfix_purity_2
      , testProperty "tightening" prop_mfix_left_shrinking
      , testProperty "lazy"       prop_mfix_lazy
      ]
    , testGroup "racyByLabel"
      [ testProperty "1" unit_racyByLabel_1
      , testProperty "2" unit_racyByLabel_2
      , testProperty "3" unit_racyByLabel_3
      , testProperty "4" unit_racyByLabel_4
      , testProperty "5" unit_racyByLabel_5
      , testProperty "6" unit_racyByLabel_6
      ]
    ]
  ]

data Step =
    WhenSet Int Int
  | ThrowTo Int
  | Delay Int
  | Timeout TimeoutStep
  deriving (Eq, Ord, Show)

data TimeoutStep =
    NewTimeout    Int
  | CancelTimeout
  | AwaitTimeout
  deriving (Eq, Ord, Show, Generic)

instance Arbitrary Step where
  arbitrary = frequency [(5,do m <- choose (1,20)
                               n <- choose (0,m)
                               return $ WhenSet m n),
                         (1,do NonNegative i <- arbitrary
                               return $ ThrowTo i),
                         (1,do Positive i <- arbitrary
                               return $ Delay i),
                         (1,Timeout <$> arbitrary)]

  shrink (WhenSet m n) = map (WhenSet m) (shrink n) ++
                         map (`WhenSet` n) (filter (>=n) (shrink m))
  shrink (ThrowTo i) = map ThrowTo (shrink i)
  shrink (Delay i)   = map Delay (shrink i)
  shrink (Timeout t) = map Timeout (shrink t)

instance Arbitrary TimeoutStep where
  arbitrary = do Positive i <- arbitrary
                 frequency $ map (fmap return) $
                   [(3,NewTimeout i),
                    (1,CancelTimeout),
                    (3,AwaitTimeout)]

  shrink = genericShrink


newtype Task = Task [Step]
  deriving (Eq, Ord, Show)

instance Arbitrary Task where
  arbitrary = do
    steps <- arbitrary
    return . Task $ normalize steps
  shrink (Task steps) =
    (Task <$> compressSteps steps) ++
    (Task . normalize <$> shrink steps)

normalize :: [Step] -> [Step]
normalize steps = plug steps wsSteps 1000000
  where wsSteps = reverse $ List.sort [s | s@(WhenSet _ _) <- steps]
        plug []              []               _ = []
        plug (WhenSet _ _:s) (WhenSet a b:ws) m = WhenSet (min a m) (min b m):plug s ws (min b m)
        plug (step:s)        ws               m = step:plug s ws m
        plug _               _                _ = error "plug: impossible"

compressSteps :: [Step] -> [[Step]]
compressSteps (WhenSet a b:WhenSet c d:steps) =
  [WhenSet a d:steps] ++ ((WhenSet a b:) <$> compressSteps (WhenSet c d:steps))
compressSteps (s:steps) = (s:) <$> compressSteps steps
compressSteps [] = []

newtype Tasks = Tasks [Task]
  deriving Show

instance Arbitrary Tasks where
  arbitrary = Tasks . fixSymbolicThreadIds <$> scale (min 20) arbitrary
  shrink (Tasks ts) = Tasks . fixSymbolicThreadIds <$>
         removeTask ts ++
         shrink ts ++
         shrinkDelays ts ++
         advanceThrowTo ts ++
         sortTasks ts

fixSymbolicThreadIds :: [Task] -> [Task]
fixSymbolicThreadIds tasks = mapSymThreadIds (`mod` length tasks) tasks

shrinkDelays :: [Task] -> [[Task]]
shrinkDelays tasks
  | null times = []
  | otherwise  = [map (Task . removeTime d) [steps | Task steps <- tasks]
                 | d <- times]
  where times = foldr List.union [] [scanl1 (+) [d | Delay d <- t] | Task t <- tasks]
        removeTime 0 steps = steps
        removeTime _ []    = []
        removeTime d (Delay d':steps)
          | d==d' = steps
          | d< d' = Delay (d'-d):steps
          | d> d' = removeTime (d-d') steps
        removeTime d (s:steps) =
          s:removeTime d steps

removeTask :: [Task] -> [[Task]]
removeTask tasks =
  [ mapThrowTos (fixup i) . map (dontThrowTo i) $ take i tasks++drop (i+1) tasks
  | i <- [0..length tasks-1]]
  where fixup i j | j>i       = j-1
                  | otherwise = j
        dontThrowTo i (Task steps) = Task (filter (/=ThrowTo i) steps)

advanceThrowTo :: [Task] -> [[Task]]
advanceThrowTo [] = []
advanceThrowTo (Task steps:ts) =
  ((:ts) . Task <$> advance steps) ++
  ((Task steps:) <$> advanceThrowTo ts)
  where advance (WhenSet a b:ThrowTo i:steppes) =
          [ThrowTo i:WhenSet a b:steppes] ++ (([WhenSet a b,ThrowTo i]++) <$> advance steppes)
        advance (s:steppes) = (s:) <$> advance steppes
        advance []          = []

mapSymThreadIds :: (Int -> Int) -> [Task] -> [Task]
mapSymThreadIds f tasks = map mapTask tasks
  where mapTask (Task steps) = Task (map mapStep steps)
        mapStep (ThrowTo i) = ThrowTo (f i)
        mapStep s           = s

mapThrowTos :: (Int -> Int) -> [Task] -> [Task]
mapThrowTos f tasks = map mapTask tasks
  where mapTask (Task steps) = Task (map mapStep steps)
        mapStep (ThrowTo i) = ThrowTo (f i)
        mapStep s           = s

sortTasks :: Ord a => [a] -> [[a]]
sortTasks (x:y:xs) | x>y = [y:x:xs] ++ ((x:) <$> sortTasks (y:xs))
sortTasks (x:xs)         = (x:) <$> sortTasks xs
sortTasks []             = []

data Compare = AreEqual | AreNotEqual
  deriving Show

instance Arbitrary Compare where
  arbitrary = frequency [(8, pure AreEqual),
                         (2, pure AreNotEqual)]

  shrink AreEqual    = []
  shrink AreNotEqual = [AreEqual]


interpret :: forall s.
             Compare
          -> TVar (IOSim s) Int
          -> TVar (IOSim s) [ThreadId (IOSim s)]
          -> (Int, Task)
          -> IOSim s (Async (IOSim s) ())
interpret cmp r t (tlbl, Task steps) = async $ do
    labelThisThread (show tlbl)
    (ts, timer) <- atomically $ do
      ts <- readTVar t
      check (not (null ts))
      timer <- newTVar Nothing
      return (ts,timer)
    mapM_ (interpretStep ts timer) steps
  where
    compareFn = case cmp of
      AreEqual    -> (==)
      AreNotEqual -> (/=)
    interpretStep :: [ThreadId (IOSim s)]
                  -> TVar (IOSim s) (Maybe (Timeout s))
                  -> Step
                  -> IOSim s ()
    interpretStep _ _ (WhenSet m n) = atomically $ do
      readTVar r >>= check . compareFn m
      writeTVar r n
    interpretStep ts _     (ThrowTo i) = throwTo (ts !! i) (ExitFailure 0)
    interpretStep _  _     (Delay i)   = threadDelay (fromIntegral i)
    interpretStep _  timer (Timeout tstep) = do
      timerVal <- readTVarIO timer
      case (timerVal,tstep) of
        (_,NewTimeout n)          -> do tout <- newTimeout (fromIntegral n)
                                        atomically $ writeTVar timer (Just tout)
        (Just tout,CancelTimeout) -> cancelTimeout tout
        (Just tout,AwaitTimeout)  -> atomically $ awaitTimeout tout >> return ()
        (Nothing,_)               -> return ()

runTasks :: Compare -> [Task] -> IOSim s (Int,Int)
runTasks cmp tasks = do
  let m = maximum [maxTaskValue t | Task t <- tasks]
  r  <- newTVarIO m
  traceTVarIO r (\_ a -> return (TraceString (show a)))
  t  <- newTVarIO []
  exploreRaces
  ts <- mapM (interpret cmp r t) (zip [1..] tasks)
  atomically $ writeTVar t (asyncThreadId <$> ts)
  traverse_ wait ts -- allow the SUT threads to run
  a  <- readTVarIO r
  return (m,a)

maxTaskValue :: [Step] -> Int
maxTaskValue (WhenSet m _:_) = m
maxTaskValue (_:t)           = maxTaskValue t
maxTaskValue []              = 0

propSimulates :: Compare -> Shrink2 Tasks -> Property
propSimulates cmp (Shrink2 (Tasks tasks)) =
  any (not . null . (\(Task steps)->steps)) tasks ==>
    let trace = runSimTrace (runTasks cmp tasks) in
    case traceResult False trace of
      Right (m,a) -> property (m >= a)
      Left (FailureInternal msg)
                  -> counterexample msg False
      Left x      -> counterexample (ppTrace trace)
                   $ counterexample (show x) True

-- NOTE: This property needs to be executed sequentially, otherwise it fails
-- undeterministically, which `exploreSimTraceST` does.
--
propExploration :: Compare -> Shrink2 Tasks -> Property
propExploration cmp (Shrink2 ts@(Tasks tasks)) =
  not (all (null . (\(Task steps)->steps)) tasks) ==>
    traceNoDuplicates $ \addTrace->
    exploreSimTrace (\a -> a { explorationDebugLevel = 0 })
                    (say (show ts) >> runTasks cmp tasks)
                    $ \_ trace ->
    addTrace trace
    -- TODO: for now @coot is leaving `Trace.ppTrace`, but once we change all
    -- assertions into `FailureInternal`, we can use `ppTrace` instead
    counterexample (Trace.ppTrace show (ppSimEvent 0 0 0) trace) $
             case traceResult False trace of
               Right (m,a) -> property (m >= a)
               Left (FailureInternal msg)
                           -> counterexample msg False
               Left _      -> property True


-- | Unless `explorationDebugLevel` is 2 or more, the trace does not contain
-- `EventRaces`: each one holds the races as they were after a step, so a test
-- which keeps the trace would keep all of them.
--
unit_no_EventRaces :: Property
unit_no_EventRaces =
    exploreSimTrace id experiment $ \_ trace ->
      let events = [ e | (_, _, _, e) <- traceEvents trace ]
      in counterexample (Trace.ppTrace show (ppSimEvent 0 0 0) trace)
       $ not (null events)
         .&&. null [ () | EventRaces {} <- events ]
  where
    experiment :: IOSim s Int
    experiment = do
      exploreRaces
      v <- newTVarIO 0
      forM_ [1, 2] $ \i -> forkIO (atomically (writeTVar v i))
      threadDelay 1
      readTVarIO v

-- | This is a counterexample for a fix included in the commit: "io-sim-por:
-- fixed counterexample in issue #113".  There was a missing wakeup effect when
-- a thread terminates, for threads that were blocked on `throwTo`.
--
unit_issue113_wakeup :: Property
unit_issue113_wakeup =
    propExploration AreEqual (Shrink2 tasks)
  where
    tasks = Tasks [Task [ThrowTo 1, WhenSet 0 0],
                   Task [Delay 1],
                   Task [WhenSet 0 0],
                   Task [WhenSet 1 0, ThrowTo 1]]


-- | This test checks that we don't build a schedule which execute a racing
-- step that depends on something that wasn't added to `stepInfoNonDep`.
--
unit_issue113_racy :: Property
unit_issue113_racy =
    propExploration AreNotEqual (Shrink2 tasks)
  where
    tasks = Tasks [Task [WhenSet 1 0,ThrowTo 1],
                   Task [],
                   Task [ThrowTo 1,WhenSet 0 0],
                   Task [ThrowTo 1]]


-- | This test checks that we don't build a schedule which execute a non
-- dependent step that depends on something that wasn't added to
-- `stepInfoNonDep`.
--
unit_issue113_nonDep :: Property
unit_issue113_nonDep =
    propExploration AreNotEqual (Shrink2 tasks)
  where
    tasks = Tasks [Task [WhenSet 0 0],
                   Task [],
                   Task [WhenSet 0 0],
                   Task [ThrowTo 1,WhenSet 1 1],
                   Task [ThrowTo 5],
                   Task [ThrowTo 1]]


-- | A `throwTo` to a masked thread, which is blocked in STM, races with a write
-- which wakes the thread up:
--
-- * if the exception is thrown first, the thread is blocked, hence
--   interruptible, so the exception is raised at once and the transaction
--   doesn't commit;
-- * if the write is first, the thread is runnable, so the exception is pending
--   until the thread unmasks, after the transaction committed.
--
-- IOSimPOR must explore both orders, whichever of them runs first.
--
unit_throwTo_races_with_wakeup :: Bool -- ^ whether the writer runs first
                               -> Property
unit_throwTo_races_with_wakeup writerFirst =
    once $ exploreSimResults experiment $ \results ->
      counterexample ("explored results: " ++ show (Set.toList results)) $
      results === Set.fromList [False, True]
  where
    -- returns whether the blocked transaction committed
    experiment :: IOSim s Bool
    experiment = do
      flag      <- newTVarIO False
      committed <- newTVarIO False
      t <- async $ mask_ $ atomically $ do
             readTVar flag >>= check
             writeTVar committed True
      let writer  = threadDelay 1 >> atomically (writeTVar flag True)
          thrower = threadDelay 1 >> throwTo (asyncThreadId t) DivideByZero
      -- at time 1, the thread forked last runs first, since it has the larger
      -- thread id
      ws <- if writerFirst
              then do a <- async thrower
                      w <- async writer
                      return [a, w]
              else do w <- async writer
                      a <- async thrower
                      return [w, a]
      _ <- waitCatch t
      traverse_ wait ws
      readTVarIO committed


-- | Where the target of a blocked `throwTo` checks its pending async
-- exceptions.
--
data CheckPoint =
    -- | it unmasks
    CheckOnUnmask
    -- | it writes a `TVar`, then it unmasks
  | CheckOnUnmaskAfterWrite
    -- | it blocks in `threadDelay`, while `MaskedInterruptible`
  | CheckOnBlocking
    -- | it terminates, which wakes up the thrower
  | CheckOnTermination
  deriving (Show, Eq, Enum, Bounded)

-- | @A@ is blocked in `throwTo` to @T@, which is not interruptible until
-- time 1.  At time 1, @B@ kills @A@, which cancels its `throwTo`, and @T@
-- checks its pending async exceptions:
--
-- * if @B@ runs first, the exception from @A@ is never raised in @T@, and the
--   `throwTo` of @A@ is interrupted;
-- * if @T@ runs first, the exception from @A@ is raised in @T@ (or @T@
--   terminates), and the `throwTo` of @A@ returns.  @A@ is masked, so the
--   exception from @B@ is pending until @A@ unmasks.
--
-- IOSimPOR must explore both orders, whichever of them runs first.  In all but
-- `CheckOnUnmask` and `CheckOnTermination`, @T@ takes a step before the
-- check, which does not depend on @B@.
--
unit_cancelled_throwTo_races_with_check
  :: CheckPoint
  -> Bool -- ^ whether the target runs first
  -> Property
unit_cancelled_throwTo_races_with_check checkPoint targetFirst =
    once $ exploreSimResults experiment $ \results ->
      counterexample ("explored results: " ++ show (Set.toList results)) $
      results === Set.fromList [False, True]
  where
    -- returns whether the `throwTo` of `A` was cancelled
    experiment :: IOSim s Bool
    experiment = do
      resA <- newTVarIO Nothing
      aVar <- newEmptyTMVarIO
      v    <- newTVarIO False
      let canceller = do
            threadDelay 1
            atomically (readTMVar aVar) >>= killThread
      -- at time 1, the thread forked last runs first, since it has the larger
      -- thread id
      when targetFirst $ void $ forkIO canceller
      t <- case checkPoint of
        CheckOnUnmask ->
          uninterruptibleMask_ $ forkIOWithUnmask $ \unmask -> do
            threadDelay 1
            void $ try @_ @ErrorCall $ unmask (return ())
        CheckOnUnmaskAfterWrite ->
          uninterruptibleMask_ $ forkIOWithUnmask $ \unmask -> do
            threadDelay 1
            atomically (writeTVar v True)
            void $ try @_ @ErrorCall $ unmask (return ())
        CheckOnBlocking ->
          mask_ $ forkIO $ do
            uninterruptibleMask_ (threadDelay 1)
            void $ try @_ @ErrorCall $ threadDelay 1
        CheckOnTermination ->
          uninterruptibleMask_ $ forkIO $
            threadDelay 1
      a <- mask_ $ forkIO $
             try @_ @SomeException (throwTo t (ErrorCall "from A"))
               >>= atomically . writeTVar resA . Just
      atomically (putTMVar aVar a)
      unless targetFirst $ void $ forkIO canceller
      -- let all the threads run at time 1: the simulation ends when the main
      -- thread returns
      threadDelay 2
      atomically $ readTVar resA >>= maybe retry (return . isLeft)


-- | @A@ is blocked in `throwTo` to @T@, which is not interruptible until
-- time 1.  At time 1, @B@ kills @A@, which cancels its `throwTo`, and @T@
-- checks its pending async exceptions by blocking in `throwTo` to @U@.  @U@
-- raises the exception from @T@ when it blocks in an STM transaction.
--
-- The steps of @U@ which follow the exception from @T@ depend on the check,
-- hence on the cancellation: reversing the race of the cancellation and the
-- check must not schedule them before the check.
--
unit_cancelled_throwTo_checked_in_throwTo :: Property
unit_cancelled_throwTo_checked_in_throwTo =
    once $ exploreSimResults experiment $ \results ->
      counterexample ("explored results: " ++ show (Set.toList results)) $
      results === Set.fromList [False, True]
  where
    -- returns whether the `throwTo` of `A` was cancelled
    --
    -- * `U` and `T` are masked, and not interruptible until time 1;
    -- * `A` blocks in `throwTo` to `T` at time 0: its exception is pending on
    --   `T`;
    -- * `B` kills `A` at time 1.
    --
    -- At time 1, in the default schedule:
    --
    -- 1. `B` kills `A`, which cancels the `throwTo` of `A`: its exception is
    --    dropped from the pending async exceptions of `T`;
    -- 2. `T` calls `throwTo` to `U`, which is not interruptible, so `T` blocks.
    --    Blocking is an interruptible point: `T` checks its pending async
    --    exceptions, and finds none;
    -- 3. `U` blocks in an STM transaction, an interruptible point: it raises the
    --    exception from `T`, and wakes up `T`.
    --
    -- The `throwTo` of `A` is cancelled, and the result is 'True'.
    --
    -- IOSimPOR reverses the race of the cancellation (1) and the check (2): `T`
    -- checks first, raises the exception from `A` instead of blocking, and wakes
    -- up `A`.  The kill from `B` no longer cancels anything, and the result is
    -- 'False'.
    experiment :: IOSim s Bool
    experiment = do
      let t0 = 1
      exploreRaces
      resA  <- newTVarIO Nothing
      never <- newTVarIO False
      u <- mask_ $ forkLabelledIO "U" $ do
             uninterruptibleMask_ (threadDelay t0)
             void $ try @_ @ErrorCall $
               atomically (readTVar never >>= \b -> unless b retry)
      t <- mask_ $ forkLabelledIO "T" $ do
             uninterruptibleMask_ (threadDelay t0)
             void $ try @_ @ErrorCall $ throwTo u (ErrorCall "from T")
      a <- mask_ $ forkLabelledIO "A" $
             try @_ @SomeException (throwTo t (ErrorCall "from A"))
               >>= atomically . writeTVar resA . Just
      -- at time 1, the thread forked last runs first: the canceller
      _b <- forkLabelledIO "B" $ do
        threadDelay t0
        killThread a
      threadDelay 2
      atomically $ readTVar resA >>= maybe retry (return . isLeft)


-- | A cancelled `throwTo`, checked when unwinding to an expired `timeout`.
--
-- The threads:
--
-- * @T@ runs @timeout 2 (uninterruptibleMask_ (threadDelay 4))@, and then
--   writes a `TVar` twice;
-- * @A@ blocks in `throwTo` to @T@ at time 1: its exception is pending on
--   @T@;
-- * the timeout expires at time 2: its exception is pending on @T@ too, and
--   it is raised first, at time 4;
-- * @B@ kills @A@ at time 4, which cancels the `throwTo` of @A@.
--
-- When @T@ unwinds to the expired `timeout`, it checks its pending async
-- exceptions: if the exception from @A@ is still pending, the cleanups of the
-- `timeout` are masked, and it is raised when they end, so @T@ never writes the
-- `TVar`.  If @B@ cancelled it before, @T@ writes the `TVar`.
--
-- The steps of @T@ which follow the unwinding depend on the cancellation.
-- Otherwise reversing the race of the cancellation with a later check of @T@
-- schedules the writes before the cancellation, where @T@ raises the exception
-- from @A@ instead, and the simulation fails with an internal error: @T@ is not
-- runnable.
--
unit_cancelled_throwTo_checked_by_timeout :: Property
unit_cancelled_throwTo_checked_by_timeout =
    once $ exploreSimResults experiment $ \results ->
      counterexample ("explored results: " ++ show (Set.toList results)) $
      results === Set.fromList [(False, False), (True, True)]
  where
    -- returns whether @T@ wrote the `TVar`, and whether the `throwTo` of @A@
    -- was cancelled
    experiment :: IOSim s (Bool, Bool)
    experiment = do
      done <- newTVarIO False
      resA <- newTVarIO Nothing
      t <- forkIO $ do
             _ <- timeout 2 (uninterruptibleMask_ (threadDelay 4))
             atomically (writeTVar done True)
             atomically (writeTVar done True)
      a <- mask_ $ forkIO $ do
             threadDelay 1
             try @_ @SomeException (throwTo t (ErrorCall "from A"))
               >>= atomically . writeTVar resA . Just
      -- at time 4, the thread forked last runs first: the canceller
      _b <- forkIO $ do
        threadDelay 4
        killThread a
      threadDelay 5
      (,) <$> readTVarIO done
          <*> atomically (readTVar resA >>= maybe retry (return . isLeft))


-- | Fork a target, and a thread which throws `DivideByZero` to it at time 1.
--
forkTargetAndThrower
  :: Bool       -- ^ whether the target runs first at time 1
  -> IOSim s () -- ^ the target
  -> IOSim s ()
forkTargetAndThrower targetFirst target = do
    tidVar <- newEmptyTMVarIO
    let thrower = do
          tid <- atomically (readTMVar tidVar)
          threadDelay 1
          throwTo tid DivideByZero
    -- at time 1, the thread forked last runs first, since it has the larger
    -- thread id
    if targetFirst
      then do _ <- forkIO thrower
              forkIO target >>= atomically . putTMVar tidVar
      else do tid <- forkIO target
              _ <- forkIO thrower
              atomically (putTMVar tidVar tid)

runsFirst :: Bool -> String
runsFirst targetFirst
  | targetFirst = "target runs first"
  | otherwise   = "thrower runs first"

-- | A `throwTo` to a runnable, unmasked thread races with the next step of the
-- thread, a write:
--
-- * if the exception is thrown first, the thread raises it instead of
--   writing;
-- * if the thread runs first, it writes, and raises the exception after.
--
-- When the exception is thrown first, the step in which the thread raises it
-- has no other effect: it only unwinds to the handler, or terminates the
-- thread.  IOSimPOR must explore both orders, whichever of them runs first.
--
unit_throwTo_races_with_target_step
  :: Bool -- ^ whether the thread handles the exception
  -> Bool -- ^ whether the thread runs first
  -> Property
unit_throwTo_races_with_target_step handled targetFirst =
    once $ exploreSimResults experiment $ \results ->
      counterexample ("explored results: " ++ show (Set.toList results)) $
      results === Set.fromList [False, True]
  where
    -- returns whether the thread wrote
    experiment :: IOSim s Bool
    experiment = do
      written <- newTVarIO False
      forkTargetAndThrower targetFirst $
        (if handled then handle (\DivideByZero -> return ()) else id) $ do
          threadDelay 1
          atomically (writeTVar written True)
      threadDelay 2
      readTVarIO written


-- | A `throwTo` races with a step of its target which enters `mask_`, although
-- the step has no effect, e.g. it only starts a `timeout`:
--
-- * if the exception is thrown first, the thread raises it before `mask_`;
-- * if the thread runs first, it raises the exception when `mask_` ends,
--   after the write.
--
unit_throwTo_races_with_mask
  :: Bool -- ^ whether the thread runs first
  -> Property
unit_throwTo_races_with_mask targetFirst =
    once $ exploreSimResults experiment $ \results ->
      counterexample ("explored results: " ++ show (Set.toList results)) $
      results === Set.fromList [False, True]
  where
    -- returns whether the thread wrote
    experiment :: IOSim s Bool
    experiment = do
      exploreRaces
      written <- newTVarIO False
      forkTargetAndThrower targetFirst $
        handle (\DivideByZero -> return ()) $ do
          threadDelay 1
          mask_ $ do
            -- starting a `timeout` ends the step
            _ <- timeout 10 (return ())
            atomically (writeTVar written True)
      threadDelay 2
      readTVarIO written


-- | A `throwTo` races with a step of its target which installs a handler,
-- although the step has no effect, e.g. it only starts a `timeout`:
--
-- * if the exception is thrown first, the outer handler catches it;
-- * if the thread runs first, the inner handler catches it.
--
unit_throwTo_races_with_handler
  :: Bool -- ^ whether the thread runs first
  -> Property
unit_throwTo_races_with_handler targetFirst =
    once $ exploreSimResults experiment $ \results ->
      counterexample ("explored results: " ++ show (Set.toList results)) $
      results === Set.fromList ["inner", "outer"]
  where
    -- returns which handler caught the exception
    experiment :: IOSim s String
    experiment = do
      caughtBy <- newTVarIO "none"
      let catchAs name =
            handle (\DivideByZero -> atomically (writeTVar caughtBy name))
      forkTargetAndThrower targetFirst $
        catchAs "outer" $ do
          threadDelay 1
          catchAs "inner" $ do
            -- starting a `timeout` ends the step
            _ <- timeout 10 (return ())
            threadDelay 1
      threadDelay 3
      readTVarIO caughtBy


-- | Fork a target, which starts uninterruptibly masked, and a thrower, which
-- throws @ErrorCall "from thrower"@ to it at time 1.  The thrower is masked,
-- and has an async exception pending, @ErrorCall "pending"@: if its `throwTo`
-- would block, which is an interruptible point, it raises that exception
-- instead.
--
-- Returns a `TMVar` which receives what the thrower raised.
--
forkTargetAndPendingThrower
  :: Bool -- ^ whether the target runs first at time 1
  -> ((forall a. IOSim s a -> IOSim s a) -> IOSim s ())
     -- ^ the target, which gets the function which unmasks it
  -> IOSim s (TMVar (IOSim s) (Either String ()))
forkTargetAndPendingThrower targetFirst target = do
    targetVar  <- newEmptyTMVarIO
    resThrower <- newEmptyTMVarIO
    let forkTarget = uninterruptibleMask_ $ forkIOWithUnmask target
        -- masked; an exception becomes pending during the uninterruptible
        -- delay, and it throws to the target at time 1
        forkThrower = mask_ $ forkIO $ do
          tid <- atomically (readTMVar targetVar)
          tryErrorCall (do uninterruptibleMask_ (threadDelay 1)
                           throwTo tid (ErrorCall "from thrower"))
            >>= atomically . putTMVar resThrower
    -- at time 1, the thread forked last runs first
    thrower <-
      if targetFirst
        then do thrower <- forkThrower
                forkTarget >>= atomically . putTMVar targetVar
                return thrower
        else do forkTarget >>= atomically . putTMVar targetVar
                forkThrower
    _ <- forkIO $ threadDelay 0.5 >> throwTo thrower (ErrorCall "pending")
    return resThrower

-- | Run an action, and return the message of the `ErrorCall` it raised, if
-- any.
--
tryErrorCall :: IOSim s a -> IOSim s (Either String a)
tryErrorCall io = either (\(ErrorCall msg) -> Left msg) Right <$> try io

-- | A `throwTo` races with a step of its target which unmasks, although the
-- step has no other effect than checking the pending async exceptions of the
-- target.  The thrower is masked, and has an async exception pending:
--
-- * if the target unmasks first, the thrower raises its exception in the
--   target;
-- * if the thrower runs first, the target is still masked, so `throwTo`
--   would block, which is an interruptible point: the thrower raises its own
--   pending exception instead, and the target receives nothing.
--
unit_throwTo_races_with_unmask
  :: Bool -- ^ whether the target runs first
  -> Property
unit_throwTo_races_with_unmask targetFirst =
    once $ exploreSimResults experiment $ \results ->
      counterexample ("explored results: " ++ show (Set.toList results)) $
      results === Set.fromList [ (Left "from thrower", Right ())
                               , (Right (), Left "pending")
                               ]
  where
    -- returns what the target and the thrower raised
    experiment :: IOSim s (Either String (), Either String ())
    experiment = do
      resTarget  <- newEmptyTMVarIO
      resThrower <-
        -- masked until it unmasks at time 1
        forkTargetAndPendingThrower targetFirst $ \unmask -> do
          threadDelay 1
          tryErrorCall (unmask (threadDelay 1))
            >>= atomically . putTMVar resTarget
      (,) <$> atomically (readTMVar resTarget)
          <*> atomically (readTMVar resThrower)


-- | A `throwTo` races with the last step of its target, if the target is
-- masked, although the step has no other effect than checking the pending
-- async exceptions of the target.  The thrower is masked, and has an async
-- exception pending:
--
-- * if the target terminates first, the `throwTo` returns;
-- * if the thrower runs first, the target is still masked, so `throwTo`
--   would block, which is an interruptible point: the thrower raises its own
--   pending exception instead.
--
unit_throwTo_races_with_masked_termination
  :: Bool -- ^ whether the target runs first
  -> Property
unit_throwTo_races_with_masked_termination targetFirst =
    once $ exploreSimResults experiment $ \results ->
      counterexample ("explored results: " ++ show (Set.toList results)) $
      results === Set.fromList [Left "pending", Right ()]
  where
    -- returns what the thrower raised
    experiment :: IOSim s (Either String ())
    experiment = do
      resThrower <-
        -- masked until it terminates at time 1
        forkTargetAndPendingThrower targetFirst $ \_unmask ->
          threadDelay 1
      -- the simulation ends when the main thread returns: if it returned at
      -- time 1, a schedule could end before the last step of the target
      threadDelay 2
      atomically (readTMVar resThrower)


-- | A `throwTo` races with a step of its target which says something,
-- although output is not an effect:
--
-- * if the exception is thrown first, the thread raises it instead of saying
--   "done";
-- * if the thread runs first, it says "done", and terminates.
--
unit_throwTo_races_with_output
  :: Bool -- ^ whether the thread runs first
  -> Property
unit_throwTo_races_with_output targetFirst =
    once $ exploreSimOutcomes experiment output $ \outputs ->
      counterexample ("explored outputs: " ++ show (Set.toList outputs)) $
      outputs === Set.fromList [[], ["done"]]
  where
    experiment :: IOSim s ()
    experiment = do
      forkTargetAndThrower targetFirst $ do
        threadDelay 1
        say "done"
      threadDelay 2

    -- what the simulation said
    output :: () -> SimTrace () -> [String]
    output _ = selectTraceEventsSay'


-- | Explore the schedules of a simulation, in which all threads are racy, and
-- check the set of results of all the explored schedules.
--
exploreSimResults :: Ord a
                  => (forall s. IOSim s a)
                  -> (Set a -> Property)
                  -> Property
exploreSimResults sim = exploreSimOutcomes sim const

-- | Like `exploreSimResults`, but the main thread is racy only if the first
-- argument is `True`.  If it is `False`, the simulation runs after
-- `exploreRaces`: the steps of the main thread never start a race, but the
-- threads which it forks, and those which fire its timers, are racy.
--
exploreSimResults' :: Ord a
                   => Bool
                   -- ^ whether the main thread is racy
                   -> (forall s. IOSim s a)
                   -> (Set a -> Property)
                   -> Property
exploreSimResults' mainRacy sim = exploreSimOutcomes' mainRacy sim const

-- | Explore the schedules of a simulation, in which all threads are racy, and
-- check the set of outcomes of all the explored schedules: what @outcome@
-- returns for the result and the trace of each.
--
exploreSimOutcomes :: Ord b
                   => (forall s. IOSim s a)
                   -> (a -> SimTrace a -> b)
                   -> (Set b -> Property)
                   -> Property
exploreSimOutcomes = exploreSimOutcomes' True

-- | Like `exploreSimOutcomes`, but the main thread is racy only if the first
-- argument is `True`, see `exploreSimResults'`.
--
exploreSimOutcomes' :: Ord b
                    => Bool
                    -- ^ whether the main thread is racy
                    -> (forall s. IOSim s a)
                    -> (a -> SimTrace a -> b)
                    -> (Set b -> Property)
                    -> Property
exploreSimOutcomes' mainRacy sim outcome k = ioProperty $ do
    r <- newIORef Set.empty
    return $
           exploreSimTrace
             (if mainRacy then withRacyMainThread else id)
             (unless mainRacy exploreRaces >> sim)
             (\_ trace -> case traceResult False trace of
                 Right a -> ioProperty $
                   atomicModifyIORef' r ((,True) . Set.insert (outcome a trace))
                 Left e  -> counterexample (show e) False)
      -- `.&&.` checks all the explored schedules before the outcomes
      .&&. ioProperty (k <$> readIORef r)


-- Testing propPermutations n should collect every permutation of [1..n] once only.
-- Test manually, and supply a small value of n.
propPermutations :: Int -> Property
propPermutations n =
  traceNoDuplicates $ \addTrace ->
  exploreSimTrace (withRacyMainThread . withScheduleBound 10000) (doit n) $ \_ trace ->
    addTrace trace $
    let Right result = traceResult False trace
     in tabulate "Result" [show result] True

doit :: Int -> IOSim s [Int]
doit n = do
  r <- newTVarIO []
  mapM_ (\i -> forkIO $ atomically $ modifyTVar r (++[i])) [1..n]
  threadDelay 1
  readTVarIO r

traceNoDuplicates :: forall a b.
                     (Show a)
                  => ((a -> b -> b) -> Property)
                  -> Property
-- this NOINLINE pragma is useful for debugging if `r` didn't flow outside of
-- `traceNoDuplicate`.
{-# NOINLINE traceNoDuplicates #-}
traceNoDuplicates k = unsafePerformIO $ do
    r <- newIORef (Map.empty :: Map String Int)
    return $ r `pseq`
             (k (addTrace r) .&&. counterexample "trace counts" (maximum (Map.elems (traceCounts r)) === 1))
  where
    addTrace :: IORef (Map String Int) -> a -> b -> b
    addTrace r t x = unsafePerformIO $ do
      let s = show t
      atomicModifyIORef r
        (\m->
          let m' = Map.insertWith (+) s 1 m
          in (m', ())
        )
      return x

    traceCounts :: IORef (Map String Int) -> Map String Int
    traceCounts r = unsafePerformIO $ readIORef r


-- | Checks that IOSimPOR is capable of analysing an infinite simulation
-- lazily.
--
-- If the test fails with "outer timeout" error it means that 'exploreSimTrace'
-- is not lazy and there's something wrong with IOSimPOR implementation and
-- the trace is being forced way too soon. If, on the other hand, this property
-- fails with "inner timeout" error, it means that 'exploreSimTrace' is somewhat
-- lazy, however the trace is not being lazily generated.
--
--
prop_explore_endless_simulation :: Positive (Small Integer) -> Property
prop_explore_endless_simulation (Positive (Small finalTime)) =
    counterexample "outer timeout"
  $ label (show (secondsToDiffTime finalTime))
  $ within 15000000 -- 15 seconds
  $ exploreSimTrace
      withRacyMainThread sim $ \_ trace -> do
        let l = takeWhile (\(t, _, _, _) -> t < Time (secondsToDiffTime finalTime))
              . traceEvents
              $ trace
         in ioProperty $ do
           r <- timeout 10 $ evaluate (foldl' (flip seq) True l)
           case r of
             Nothing -> return $ counterexample "inner timeout" False
             Just _  -> return (property True)
  where
    thread :: forall s. IOSim s Void
    thread = do
      threadDelay 1
      thread

    sim :: forall s. IOSim s Void
    sim = withAsync thread wait

--
-- IOSim reused properties
--

--
-- Read/Write graph
--

prop_stm_graph_sim :: TestThreadGraph -> Property
prop_stm_graph_sim g =
  traceNoDuplicates $ \addTrace ->
    exploreSimTrace id (prop_stm_graph g) $ \_ trace -> do
      addTrace trace
      $ counterexample (Trace.ppTrace show show trace) $
        case traceResult False trace of
          Right () -> property True
          Left e   -> counterexample (show e) False
        -- TODO: Note that we do not use runSimStrictShutdown here to check
        -- that all other threads finished, but perhaps we should and structure
        -- the graph tests so that's the case.

prop_timers_ST :: TestMicro -> Property
prop_timers_ST (TestMicro xs) =
  let ds = map (realToFrac :: Micro -> DiffTime) xs
   in exploreSimTrace id (test_timers ds) $ \_ trace ->
        case traceResult False trace of
          Right a -> a
          Left e  -> counterexample (show e) False

--
-- Forking
--

prop_fork_order_ST :: Positive Int -> Property
prop_fork_order_ST n =
   exploreSimTrace id (test_fork_order n) $ \_ trace ->
     case traceResult False trace of
       Right a -> a
       Left e  -> counterexample (show e) False

prop_threadId_order_order_Sim :: Positive Int -> Property
prop_threadId_order_order_Sim n =
   exploreSimTrace id (test_threadId_order n) $ \_ trace ->
     case traceResult False trace of
       Right a -> a
       Left e  -> counterexample (show e) False

--
-- MonadFix properties
--

-- | Purity demands that @mfix (return . f) = return (fix f)@.
--
prop_mfix_purity :: Positive Int -> Property
prop_mfix_purity (Positive n) =
   exploreSimTrace withRacyMainThread (mfix (return . factorial)) $ \_ trace ->
     case traceResult False trace of
       Right f -> f n === fix factorial n
       Left e  -> counterexample (show e) False
  where
    factorial :: (Int -> Int) -> Int -> Int
    factorial rec_ k = if k <= 1 then 1 else k * rec_ (k - 1)

prop_mfix_purity_2 :: [Positive Int] -> Property
prop_mfix_purity_2 as =
   -- note: both 'IOSim' expressions are equivalent using 'Monad' and
   -- 'Applicative' laws only.
   exploreSimTrace withRacyMainThread
                   (join $ mfix (return . recDelay)
                       <*> return as') (\_ trace ->
     case traceResult False trace of
       Right a -> a === expected
       Left e  -> counterexample (show e) False)
   .&&.
   exploreSimTrace withRacyMainThread (mfix (return . recDelay) >>= ($ as')) (\_ trace ->
     case traceResult False trace of
       Right a -> a === expected
       Left e  -> counterexample (show e) False)
  where
    as' :: [Int]
    as' = getPositive `map` as

    -- recursive sum using 'threadDelay'
    recDelay :: MonadDelay m
             => ([Int] -> m Time)
             ->  [Int] -> m Time
    recDelay = \rec_ bs ->
                 case bs of
                  []        -> getMonotonicTime
                  (b : bs') -> threadDelay (realToFrac b)
                            >> rec_ bs'

    expected :: Time
    expected = foldl' (flip addTime)
                      (Time 0)
                      (realToFrac `map` as')

prop_mfix_left_shrinking
    :: Int
    -> NonNegative Int
    -> Positive Int
    -> Property
prop_mfix_left_shrinking n (NonNegative d) (Positive i) =
   let mn :: IOSim s Int
       mn = do say ""
               threadDelay (realToFrac d)
               return n
    in exploreSimTrace withRacyMainThread
                       (mfix (\rec_ -> mn >>= \a ->
                                 threadDelay (realToFrac d) $> a : rec_))
                       (\_ trace1 ->
       exploreSimTrace withRacyMainThread
                       (mn >>= \a ->
                           mfix (\rec_ ->
                                    threadDelay (realToFrac d) $> a : rec_))
                       (\_ trace2 ->
         case (traceResult False trace1, traceResult False trace2) of
           (Right a , Right b)  -> take i a === take i b
           (Left  e , Right _)  -> counterexample (show e) False
           (Right _ , Left  e)  -> counterexample (show e) False
           (Left  e , Left  e') -> counterexample (show e ++ " " ++ show e') False))


-- | 'Example 8.2.1' in 'Value Recursion in Monadic Computations'
-- <https://leventerkok.github.io/papers/erkok-thesis.pdf>
--
prop_mfix_lazy :: NonEmptyList Char
               -> Property
prop_mfix_lazy (NonEmpty env) =
   exploreSimTrace withRacyMainThread (withEnv (mfix . replicateHeadM)) (\_ trace ->
     case traceResult False trace of
       Right a -> take samples a === replicate samples (head env)
       Left e  -> counterexample (show e) False)
    where
      samples :: Int
      samples = 10

      replicateHeadM :: MonadFail m
                     => m Char
                     -> String -> m String
      replicateHeadM getChar_ as = do
        -- Note: 'getChar' will be executed only once! This follows from 'fixIO`
        -- semantics.
        a <- getChar_
        return (a : as)

      -- construct 'getChar' using the simulated environment
      withEnv :: (

                   MonadFail m,

                   MonadSTM  m
                 )
              => (m Char -> m a) -> m a
      withEnv k = do
        v <- newTVarIO env
        let getChar_ =
              atomically $ do
                as <- readTVar v
                case as of
                  [] -> error "withEnv: runtime error"
                  (a : as') -> writeTVar v as'
                            $> a
        k getChar_

--
-- Syncronous exceptions
--

unit_catch_0, unit_catch_1, unit_catch_2, unit_catch_3, unit_catch_4,
  unit_catch_5, unit_catch_6, unit_fork_1
  :: Property


--   exploreSimTrace id (withEnv (mfix . replicateHeadM)) (\_ trace ->
--     case traceResult False trace of
--       Right a -> take samples a === replicate samples (head env)
--       Left e  -> counterexample (show e) False)

-- unhandled top level exception
unit_catch_0 =
  exploreSimTrace withRacyMainThread example $ \_ trace ->
    counterexample (List.intercalate "\n" $ map show $ traceEvents trace) $
    counterexample (show $ selectTraceSay trace) $
    selectTraceSay trace === ["before"]
    .&&.
    case traceResult True trace of
      Left (FailureException e) -> property ((Just DivideByZero ==) $ fromException e)
      _                         -> property False
 where
  example :: IOSim s ()
  example = do
    say "before"
    _ <- throwIO DivideByZero
    say "after"

-- normal execution of a catch frame
unit_catch_1 =
  exploreSimTrace withRacyMainThread
                  (do catch (say "inner")
                            (\(_e :: IOError) -> say "handler")
                      say "after")
                  $ \_ trace ->
    selectTraceSay trace === ["inner", "after"]

-- catching an exception thrown in a catch frame
unit_catch_2 =
  exploreSimTrace withRacyMainThread
                  (do catch (do say "inner1"
                                _ <- throwIO DivideByZero
                                say "inner2")
                            (\(_e :: ArithException) -> say "handler")
                      say "after"
                   ) $ \_ trace ->
    selectTraceSay trace === ["inner1", "handler", "after"]

-- not catching an exception of the wrong type
unit_catch_3 =
  exploreSimTrace withRacyMainThread
                  (do catch (do say "inner"
                                throwIO DivideByZero)
                            (\(_e :: IOError) -> say "handler")
                      say "after"
                  ) $ \_ trace ->
    selectTraceSay trace === ["inner"]


-- catching an exception in an outer handler
unit_catch_4 =
  exploreSimTrace withRacyMainThread
                  (do catch (catch (do say "inner"
                                       throwIO DivideByZero)
                                   (\(_e :: IOError) -> say "handler1"))
                            (\(_e :: ArithException) -> say "handler2")
                      say "after"
                  ) $ \_ trace ->
    selectTraceSay trace === ["inner", "handler2", "after"]


-- catching an exception in the inner handler
unit_catch_5 =
  exploreSimTrace withRacyMainThread
                  (do catch (catch (do say "inner"
                                       throwIO DivideByZero)
                                   (\(_e :: ArithException) -> say "handler1"))
                            (\(_e :: ArithException) -> say "handler2")
                      say "after"
                  ) $ \_ trace ->
     selectTraceSay trace === ["inner", "handler1", "after"]

-- catching an exception in the inner handler, rethrowing and catching in outer
unit_catch_6 =
  exploreSimTrace withRacyMainThread
                  (do catch (catch (do say "inner"
                                       throwIO DivideByZero)
                                   (\(e :: ArithException) -> do
                                     say "handler1"
                                     throwIO e))
                            (\(_e :: ArithException) -> say "handler2")
                      say "after"
                   ) $ \_ trace ->
    selectTraceSay trace === ["inner", "handler1", "handler2", "after"]

unit_monadicIOSimPOR_0, unit_monadicIOSimPOR_1, unit_monadicIOSimPOR_2
  :: Property

-- | Basic success case: a PropertyM test can be executed through IOSimPOR.
unit_monadicIOSimPOR_0 =
  monadicIOSimPOR_ $ do
    x <- run (pure (1 :: Int))
    assert (x == 1)

-- | Failing assertions inside PropertyM are reported as property failures.
unit_monadicIOSimPOR_1 =
  expectFailure $
    monadicIOSimPOR_ $ do
      x <- run (pure (1 :: Int))
      assert (x == 2)

-- | Exceptions thrown by the simulation are turned into failing properties via
-- `traceResult False`, matching the manual workaround from issue #229.
unit_monadicIOSimPOR_2 =
  expectFailure $
    monadicIOSimPOR_ $ do
      _ <- run $ evaluate (error "boom" :: ())
      assert True

-- evaluate should catch pure errors
unit_evaluate_0 :: Property
unit_evaluate_0 =
    -- This property also fails if the @error@ is not caught by the sim monad
    -- and instead reaches the QuickCheck driver.
    -- property $ isLeft $ runSim $ evaluate (error "boom" :: ())
  exploreSimTrace withRacyMainThread (evaluate (error "boom" :: ())) $ \_ trace ->
    case traceResult False trace of
      Right _ -> counterexample "didn't fail" False
      Left _  -> property True


-- Try works and we can pass exceptions back from threads.
-- And terminating with an exception is reported properly.
unit_fork_1 =
  exploreSimTrace withRacyMainThread example $ \_ trace ->
    selectTraceSay trace === ["parent", "user error (oh noes!)"]
    .&&. case traceResult True trace of
          Left (FailureException e)
            | Just ioe <- fromException e
            , isUserError ioe
            , ioeGetErrorString ioe == "oh noes!" -> property True
          _                                       -> property False
  where
    example :: IOSim s ()
    example = do
      resVar <- newEmptyTMVarIO
      void $ forkIO $ do
        res <- try (fail "oh noes!")
        atomically (putTMVar resVar (res :: Either SomeException ()))
      say "parent"
      Left e <- atomically (takeTMVar resVar)
      say (show e)
      throwIO e


--
-- Asyncronous exceptions
--

unit_async_1, unit_async_2, unit_async_3, unit_async_4,
  unit_async_5, unit_async_6, unit_async_7, unit_async_8,
  unit_async_9
  :: Property


unit_async_1 =
  exploreSimTrace withRacyMainThread
                  (do tid <- myThreadId
                      say "before"
                      throwTo tid DivideByZero
                      say "after"
                  ) $ \_ trace ->
    selectTraceSay trace === ["before"]


unit_async_2 =
    runSimTraceSay
      (do tid <- myThreadId
          catch (do say "before"
                    throwTo tid DivideByZero
                    say "never")
                (\(_e :: ArithException) -> say "handler"))
 ===
   ["before", "handler"]


unit_async_3 =
  exploreSimTrace withRacyMainThread
                  (do tid <- forkIO $ say "child"
                      threadDelay 1
                      -- child has already terminated when we throw the async exception
                      throwTo tid DivideByZero
                      say "parent done"
                  ) $ \_ trace ->
    selectTraceSay trace === ["child", "parent done"]


unit_async_4 =
  exploreSimTrace withRacyMainThread
                  (do tid <- forkIO $ do
                              say "child"
                              catch (atomically retry)
                                    (\(_e :: ArithException) -> say "handler")
                              say "child done"
                      threadDelay 1
                      throwTo tid DivideByZero
                      threadDelay 1
                      say "parent done"
                  ) $ \_ trace ->
    selectTraceSay trace === ["child", "handler", "child done", "parent done"]


-- If the child wakes up first, it is masked, so the exception is raised in
-- `atomically retry`, which is interruptible.  If the exception comes first, it
-- interrupts `threadDelay`, which is interruptible too, and kills the child.
unit_async_5 =
  once $
  exploreSimOutcomes
                  (do tid <- forkIO $ mask_ $
                               do
                                 say "child"
                                 threadDelay 1
                                 say "child masked"
                                 -- while masked, do a blocking (interruptible) operation
                                 catch (atomically retry)
                                     (\(_e :: ArithException) -> say "handler")
                                 say "child done"
                      -- parent and child wake up on the runqueue at the same time
                      threadDelay 1
                      throwTo tid DivideByZero
                      threadDelay 1
                      say "parent done"
                  ) (\_ trace -> selectTraceSay trace) $ \outcomes ->
    counterexample ("explored outcomes: " ++ show (Set.toList outcomes)) $
    outcomes === Set.fromList
                   [ ["child", "child masked", "handler", "child done", "parent done"]
                   , ["child", "parent done"]
                   ]


unit_async_6 =
  exploreSimTrace withRacyMainThread
                  (do tid <- forkIO $
                               mask_ $ do
                                 say "child"
                                 threadDelay 1
                                 fail "oh noes!"
                      -- parent and child wake up on the runqueue at the same time
                      threadDelay 1
                      throwTo tid DivideByZero
                      -- throwTo blocks but then unblocks because the child dies
                      say "parent done") $ \_ trace ->
    selectTraceSay trace === ["child", "parent done"]


unit_async_7 =
  exploreSimTrace withRacyMainThread
                  (do tid <- forkIO $ do
                               uninterruptibleMask_ $ do
                                 say "child"
                                 threadDelay 1
                                 say "child masked"
                                 -- while masked, do a blocking (interruptible) operation
                                 catch (threadDelay 1)
                                     (\(_e :: ArithException) -> say "handler")
                                 say "child done"
                               say "never"
                      -- parent and child wake up on the runqueue at the same time
                      threadDelay 1
                      throwTo tid DivideByZero
                      threadDelay 1
                      say "parent done") $ \_ trace ->
    selectTraceSay trace === ["child", "child masked", "child done", "parent done"]


unit_async_8 =
  exploreSimTrace withRacyMainThread
                  (uninterruptibleMask_ $ do
                     tid <- forkIO $ atomically retry
                     throwTo tid DivideByZero) $ \_ trace ->
    case traceResult False trace of
      Left FailureDeadlock {} -> property True
      _                       -> property False


unit_async_9 =
  exploreSimTrace withRacyMainThread
                  (do tid <- forkIO $ do
                               uninterruptibleMask_ $ do
                                 say "child"
                                 threadDelay 1
                                 say "child masked"
                                 -- while masked do a blocking operation, but this is
                                 -- an uninterruptible mask so nothing happens
                                 catch (threadDelay 1)
                                     (\(_e :: ArithException) -> say "handler")
                                 say "child done"
                               say "never"
                      threadDelay 1
                      throwTo tid DivideByZero
                      threadDelay 1
                      say "parent done") $ \_ trace ->
    selectTraceSay trace === ["child", "child masked", "child done", "parent done"]


--
-- Tests vs STM operational semantics
--

-- | Compare the behaviour of the STM reference operational semantics with
-- the behaviour of the IO simulator's STM implementation.
--
prop_stm_referenceSim :: SomeTerm -> Property
prop_stm_referenceSim t =
  exploreSimTrace withRacyMainThread (prop_stm_referenceM t) $ \_ trace ->
    case traceResult False trace of
      Right a -> a
      Left e  -> counterexample (show e) False

prop_timeout_no_deadlock_Sim :: Property
prop_timeout_no_deadlock_Sim = -- runSimOrThrow prop_timeout_no_deadlockM
  exploreSimTrace withRacyMainThread prop_timeout_no_deadlockM $ \_ trace ->
    case traceResult False trace of
      Right a -> property a
      Left e  -> counterexample (show e) False

prop_timeout
    :: TimeoutDuration
    -> ActionDuration
    -> Property
prop_timeout intendedTimeoutDuration intendedActionDuration =
    exploreSimTrace withRacyMainThread experiment $ \_ trace ->
        case traceResult False trace of
          Right a -> a
          Left e  -> counterexample (show e) False
  where
    experiment :: IOSim s Property
    experiment = do
      exploreRaces
      withSanityCheck <$> singleTimeoutExperiment intendedTimeoutDuration intendedActionDuration

prop_timeouts
    :: [(TimeoutDuration, ActionDuration)]
    -> Property
prop_timeouts times = exploreSimTrace withRacyMainThread experiment $ \_ trace ->
    case traceResult False trace of
      Right a -> a
      Left e  -> counterexample (show e) False
  where
    experiment :: IOSim s Property
    experiment = do
      exploreRaces
      conjoin' <$>
        sequence
          [ fmap (counterexample ("failure on timeout test #" ++ show n))
            <$> singleTimeoutExperiment intendedTimeoutDuration
                                        intendedActionDuration
          | ((intendedTimeoutDuration,
              intendedActionDuration), n) <- zip times [1 :: Int ..] ]

    maxFailures = 0

    conjoin' :: [WithSanityCheck Property] -> Property
    conjoin' props =
           conjoin (ignoreSanityCheck `map` props)
      .&&. let numFailures = length (filter isSanityCheckIgnored props)
           in counterexample
               ("too many failures: " ++ show numFailures ++ " ≰ " ++ show maxFailures)
               (numFailures <= maxFailures)

data TimeoutResult = OuterTimeout | InnerTimeout | Result
  deriving (Eq, Ord, Show)

-- | Two stacked timeouts around a `threadDelay`.
--
stackedTimeouts :: DiffTime -> DiffTime -> DiffTime -> IOSim s TimeoutResult
stackedTimeouts timeout0 timeout1 actionDuration =
    fn <$> timeout timeout0 (timeout timeout1 (threadDelay actionDuration))
  where
    fn Nothing         = OuterTimeout
    fn (Just Nothing)  = InnerTimeout
    fn (Just (Just _)) = Result

-- | The results which `stackedTimeouts` can return.
--
predictedStackedTimeouts :: DiffTime -> DiffTime -> DiffTime -> [TimeoutResult]
predictedStackedTimeouts timeout0 timeout1 actionDuration
    | timeout0 == 0
    = [OuterTimeout]

    | timeout1 == 0
    = [InnerTimeout]

    | actionDuration < min timeout0 timeout1
    = [Result]

    -- The action finishes when a timeout fires, either of them can win.  This
    -- differs from `IOSim` case; `IOSimPOR` is using different scheduler.
    | actionDuration == min timeout0 timeout1
    = Result : [ OuterTimeout | timeout0 == actionDuration ]
            ++ [ InnerTimeout | timeout1 == actionDuration ]

    | timeout0 < timeout1
    = [OuterTimeout]

    -- both timeouts fire at the same time, either of them can win
    | timeout0 == timeout1
    = [OuterTimeout, InnerTimeout]

    | otherwise -- i.e. timeout0 > timeout1
    = [InnerTimeout]

prop_stacked_timeouts :: DiffTime
                      -> DiffTime
                      -> DiffTime
                      -> Property
prop_stacked_timeouts timeout0 timeout1 actionDuration =
    exploreSimTrace id experiment $ \_ trace ->
      case traceResult False trace of
        Right result -> counterexample ("predicted: " ++ show predicted)
                      $ result === expected
                   .&&. counterexample "the expected result is not predicted"
                                       (expected `elem` predicted)
        Left e       -> counterexample (show e) False
  where
    experiment :: IOSim s TimeoutResult
    experiment = exploreRaces
              >> stackedTimeouts timeout0 timeout1 actionDuration

    predicted :: [TimeoutResult]
    predicted = predictedStackedTimeouts timeout0 timeout1 actionDuration

    -- The result of the only schedule which `IOSimPOR` explores.  The
    -- timeouts run in the main thread, whose thread id is not racy, so its
    -- steps do not start races and a tie is decided by the default schedule:
    -- the action wins a tie with a timeout, and the outer timeout wins a tie
    -- with the inner one.  `prop_stacked_timeouts_explored` runs the timeouts
    -- in a racy thread, and checks that all the `predicted` results are
    -- explored.
    expected :: TimeoutResult
    expected | timeout0 == 0
             = OuterTimeout

             | timeout1 == 0
             = InnerTimeout

             | actionDuration <= min timeout0 timeout1
             = Result

             | timeout0 <= timeout1
             = OuterTimeout

             | otherwise
             = InnerTimeout

-- | Like `prop_stacked_timeouts`, but all threads are racy, including the one
-- which runs the timeouts: all the predicted results must be explored, also
-- when the action finishes when a timeout fires, or when both timeouts fire at
-- the same time.
--
prop_stacked_timeouts_explored :: DiffTime
                               -> DiffTime
                               -> DiffTime
                               -> Property
prop_stacked_timeouts_explored timeout0 timeout1 actionDuration =
    exploreSimResults experiment $ \results ->
        counterexample ("explored results: " ++ show (Set.toList results))
      $ results === Set.fromList predicted
  where
    experiment :: IOSim s TimeoutResult
    experiment =
      async (stackedTimeouts timeout0 timeout1 actionDuration) >>= wait

    predicted :: [TimeoutResult]
    predicted = predictedStackedTimeouts timeout0 timeout1 actionDuration

-- | The action of a `timeout` finishes when the timeout fires, so either of
-- them can win: the action is a `threadDelay` which ends at the deadline, or
-- it waits for a response which arrives at the deadline.  IOSimPOR must
-- explore both results.
--
unit_timeout_tie :: Bool -- ^ whether the action waits for a response
                 -> Property
unit_timeout_tie response =
    once $ exploreSimResults experiment $ \results ->
      counterexample ("explored results: " ++ show (Set.toList results)) $
      results === Set.fromList [Nothing, Just ()]
  where
    experiment :: IOSim s (Maybe ())
    experiment = do
      if response
        then do
          v <- newTVarIO False
          c <- async $ timeout 1 (atomically (readTVar v >>= check))
          s <- async $ threadDelay 1 >> atomically (writeTVar v True)
          wait s
          wait c
        else
          async (timeout 1 (threadDelay 1)) >>= wait

-- | A `registerDelay` timer fires when a thread, whose `threadDelay` ends at
-- the same time, reads its `TVar`: the thread can see it fired or not.
-- IOSimPOR must explore both, also when the main thread reads it.  The main
-- thread is not racy, so its steps never start a race, but the step which
-- fires the timer does.
--
unit_registerDelay_tie :: Bool -- ^ whether the main thread reads the `TVar`
                       -> Property
unit_registerDelay_tie inMain =
    once $ exploreSimResults' False experiment $ \results ->
      counterexample ("explored results: " ++ show (Set.toList results)) $
      results === Set.fromList [False, True]
  where
    experiment :: IOSim s Bool
    experiment = do
      v <- registerDelay 1
      let reader = threadDelay 1 >> readTVarIO v
      if inMain then reader else async reader >>= wait

-- | Like `unit_registerDelay_tie`, but for a `newTimeout` timer.
--
unit_newTimeout_tie :: Bool -- ^ whether the main thread reads the timeout
                    -> Property
unit_newTimeout_tie inMain =
    once $ exploreSimResults' False experiment $ \results ->
      counterexample ("explored results: " ++ show (Set.toList results)) $
      results === Set.fromList [TimeoutPending, TimeoutFired]
  where
    experiment :: IOSim s TimeoutState
    experiment = do
      t <- newTimeout 1
      let reader = threadDelay 1 >> atomically (readTimeout t)
      if inMain then reader else async reader >>= wait

-- | A `newTimeout` timer is cancelled when it fires: `awaitTimeout` can
-- return either result.
--
unit_cancelTimeout_tie :: Property
unit_cancelTimeout_tie =
    once $ exploreSimResults experiment $ \results ->
      counterexample ("explored results: " ++ show (Set.toList results)) $
      results === Set.fromList [False, True]
  where
    -- returns whether the timeout fired
    experiment :: IOSim s Bool
    experiment = do
      t <- newTimeout 1
      c <- async $ threadDelay 1 >> cancelTimeout t
      fired <- atomically (awaitTimeout t)
      -- the simulation ends when the main thread returns: if it did not wait,
      -- a schedule in which it runs first would end before the canceller ran
      wait c
      return fired

-- | Two `registerDelay` timers fire at the same time, and the main thread
-- waits on both in an `orElse`.  In the default schedule, the timer which the
-- first branch checks wakes the thread up, and the other one writes its `TVar`
-- before the thread runs, so the thread takes the first branch.  But the other
-- timer can wake it up first, and then the thread takes the second branch:
-- IOSimPOR must explore both, although the write which does not wake the
-- thread up does not race with what the thread reads.
--
unit_registerDelay_orElse :: Property
unit_registerDelay_orElse =
    once $ exploreSimResults experiment $ \results ->
      counterexample ("explored results: " ++ show (Set.toList results)) $
      results === Set.fromList ["a", "b"]
  where
    experiment :: IOSim s String
    experiment = do
      b <- registerDelay 1
      a <- registerDelay 1
      atomically $ (readTVar a >>= check >> return "a")
          `orElse` (readTVar b >>= check >> return "b")

-- | Like `unit_registerDelay_orElse`, but the `TVar`s are written by two
-- threads which finish at the same time, and the main thread waits for either
-- of them with `waitEither`.
--
unit_waitEither_tie :: Property
unit_waitEither_tie =
    once $ exploreSimResults experiment $ \results ->
      counterexample ("explored results: " ++ show (Set.toList results)) $
      results === Set.fromList [Left 'a', Right 'b']
  where
    experiment :: IOSim s (Either Char Char)
    experiment = do
      b <- async (threadDelay 1 >> return 'b')
      a <- async (threadDelay 1 >> return 'a')
      waitEither a b

-- | The main thread forks a thread which throws to it, and returns.  If the
-- exception comes first, the simulation fails with it, otherwise the main
-- thread returns: IOSimPOR must explore both.  The step in which the main
-- thread raises the unhandled exception races with the `throwTo`.
--
unit_main_thrown_to :: Property
unit_main_thrown_to = once $ ioProperty $ do
    r <- newIORef Set.empty
    return $
           exploreSimTrace withRacyMainThread experiment
             (\_ trace -> ioProperty $
                 atomicModifyIORef' r ((,True) . Set.insert (outcome (traceResult False trace))))
      -- `.&&.` checks all the explored schedules before the outcomes
      .&&. ioProperty (do
             results <- readIORef r
             return $ counterexample ("explored results: " ++ show (Set.toList results))
                    $ results === Set.fromList ["main", "thrown"])
  where
    experiment :: IOSim s String
    experiment = do
      main <- myThreadId
      _ <- forkIO (throwTo main (ErrorCall "thrown"))
      return "main"

    outcome :: Either Failure String -> String
    outcome (Right a) = a
    outcome (Left (FailureException e))
      | Just (ErrorCall m) <- fromException e = m
    outcome (Left f) = show f

-- | A thread wakes up another one, which throws to it, and then installs a
-- handler around a `threadDelay`.  If the thread blocks in the `threadDelay`
-- first, the inner handler catches the exception, otherwise the outer one
-- does: IOSimPOR must explore both, although the step which blocks has no
-- effect but checking the pending async exceptions.
--
unit_throwTo_blocking_step :: Property
unit_throwTo_blocking_step =
    once $ exploreSimResults experiment $ \results ->
      counterexample ("explored results: " ++ show (Set.toList results)) $
      results === Set.fromList ["inner", "outer"]
  where
    experiment :: IOSim s String
    experiment = do
      v <- newEmptyTMVarIO
      r <- newTVarIO "none"
      _ <- forkIO $ do
        t <- atomically (takeTMVar v)
        throwTo t (ErrorCall "thrown")
      _ <- forkIO $ handle (\(ErrorCall _) -> atomically (writeTVar r "outer")) $ do
        myThreadId >>= atomically . putTMVar v
        handle (\(ErrorCall _) -> atomically (writeTVar r "inner")) (threadDelay 10)
      threadDelay 20
      readTVarIO r

-- | A thread sleeps in `threadDelay` inside `mask_`, and another thread throws
-- to it when the delay ends.  The trace reports that the delay fired only in
-- the schedules in which the thread woke up, not when the exception
-- interrupted the delay first.
--
unit_threadDelay_fired_event :: Property
unit_threadDelay_fired_event =
    once $ exploreSimOutcomes experiment outcome $ \results ->
      counterexample ("explored results: " ++ show (Set.toList results)) $
      results === Set.fromList [(True, True), (False, False)]
  where
    -- returns whether the thread woke up, and its id
    experiment :: IOSim s (Bool, IOSimThreadId)
    experiment = do
      woke <- newTVarIO False
      -- if the thread wakes up, it is masked, so it records it before the
      -- exception is raised
      t <- forkIO $ handle (\(ErrorCall _) -> return ()) $ mask_ $ do
        threadDelay 1
        atomically (writeTVar woke True)
      _ <- forkIO $ threadDelay 1 >> throwTo t (ErrorCall "thrown")
      threadDelay 2
      a <- readTVarIO woke
      return (a, t)

    -- whether the thread woke up, and whether the trace reports that its
    -- delay fired
    outcome :: (Bool, IOSimThreadId)
            -> SimTrace (Bool, IOSimThreadId)
            -> (Bool, Bool)
    outcome (a, t) trace =
      ( a
      , not $ null [ () | (_, tid, _, EventThreadDelayFired _) <- traceEvents trace
                        , tid == t ]
      )

-- | A `newTimeout` timer is cancelled when it expires.  The trace reports that
-- the timer fired only in the schedules in which the thread which fires it
-- writes its `TVar`, not when it was cancelled first.
--
unit_newTimeout_fired_event :: Property
unit_newTimeout_fired_event =
    once $ exploreSimOutcomes experiment outcome $ \results ->
      counterexample ("explored results: " ++ show (Set.toList results)) $
      results === Set.fromList [(True, True), (False, False)]
  where
    experiment :: IOSim s ()
    experiment = do
      exploreRaces
      t <- newTimeout 1
      _ <- forkIO $ threadDelay 1 >> cancelTimeout t
      threadDelay 2

    -- whether the thread which fires the timer wrote its `TVar`, and whether
    -- the trace reports that the timer fired
    outcome :: () -> SimTrace () -> (Bool, Bool)
    outcome _ trace =
      ( not $ null [ () | (_, _, Just "timer", EventTxCommitted (_ : _) _ _) <- events ]
      , not $ null [ () | (_, _, _, EventTimerFired _) <- events ]
      )
      where
        events = traceEvents trace

-- | A thread sleeps in `threadDelay` inside `mask_`, and another thread throws
-- to it when the delay ends.  If the exception comes first, it interrupts
-- `threadDelay`, which is interruptible.  If the thread wakes up first, it is
-- masked, so the exception is raised after it unmasks.  IOSimPOR must explore
-- both, also when the main thread sleeps.  The main thread is not racy, so its
-- steps never start a race, but the step which wakes it up does.
--
unit_threadDelay_tie :: Bool -- ^ whether the main thread sleeps
                     -> Property
unit_threadDelay_tie inMain =
    once $ exploreSimResults' False experiment $ \results ->
      counterexample ("explored results: " ++ show (Set.toList results)) $
      results === Set.fromList [False, True]
  where
    -- returns whether the thread woke up before the exception was raised
    experiment :: IOSim s Bool
    experiment = do
      woke <- newTVarIO False
      let sleeper =
            handle (\(_ :: ArithException) -> return ()) $ do
              mask_ $ do
                threadDelay 1
                atomically (writeTVar woke True)
              -- if the exception did not interrupt the first `threadDelay`, it
              -- is raised when `mask_` ends, or in this one
              threadDelay 1
      if inMain
        then do
          tid <- myThreadId
          _ <- forkIO (threadDelay 1 >> throwTo tid DivideByZero)
          sleeper
        else do
          a <- async sleeper
          threadDelay 1
          throwTo (asyncThreadId a) DivideByZero
          wait a
      readTVarIO woke

-- | In the default schedule, `registerDelay` and `newTimeout` timers fire
-- before the other threads run at that time, as in `IOSim`, even before the
-- main thread, whose thread id is not racy, while the threads which fire the
-- timers are racy.
--
unit_timers_fire_first :: Property
unit_timers_fire_first =
    once $
    case traceResult False (controlSimTrace Nothing ControlDefault (const False) experiment) of
      Right result -> result === (True, TimeoutFired)
      Left e       -> counterexample (show e) False
  where
    experiment :: IOSim s (Bool, TimeoutState)
    experiment = do
      exploreRaces
      v <- registerDelay 1
      t <- newTimeout 1
      threadDelay 1
      (,) <$> readTVarIO v <*> atomically (readTimeout t)

-- | The thread which fires a `registerDelay` timer has the same id in every
-- schedule: it is made of the id of the thread which created the timer, and of
-- the number of the timer among the ones which that thread created.  So it
-- does not depend on the order in which threads create timers, and it does not
-- change the ids of the threads which the creator forks later.
--
-- Two threads create a timer each, in a step which writes the same `TVar`, so
-- both orders are explored.
--
unit_timer_thread_ids :: Property
unit_timer_thread_ids =
    once $ exploreSimOutcomes experiment outcome $ \outcomes ->
      counterexample ("explored outcomes: " ++ show (Set.toList outcomes)) $
           -- the two threads created their timers in either order
           Set.map (\(_, order, _) -> order) outcomes
             === Set.fromList [[a, b], [b, a]]
      .&&. -- in every schedule, the same threads fired them, and the timer of
           -- the main thread did not change the ids of the threads it forked
           Set.map (\(ids, _, firedBy) -> (ids, firedBy)) outcomes
             === Set.singleton ( (a, b)
                               , Map.fromList [ (a, RacyTimerThreadId [1] 1)
                                              , (b, RacyTimerThreadId [2] 1)
                                              ]
                               )
  where
    a, b :: IOSimThreadId
    a = RacyThreadId [1]
    b = RacyThreadId [2]

    experiment :: IOSim s (IOSimThreadId, IOSimThreadId)
    experiment = do
      v <- newTVarIO (0 :: Int)
      _ <- registerDelay 1
      let creator = registerDelay 1 >> atomically (modifyTVar' v succ)
      ta <- forkIO creator
      tb <- forkIO creator
      -- the timers fire at time 1
      threadDelay 2
      return (ta, tb)

    -- the ids of the two threads, the order in which they created their
    -- timers, and the thread which fired the timer of each
    outcome :: (IOSimThreadId, IOSimThreadId)
            -> SimTrace (IOSimThreadId, IOSimThreadId)
            -> ( (IOSimThreadId, IOSimThreadId)
               , [IOSimThreadId]
               , Map IOSimThreadId IOSimThreadId
               )
    outcome ids@(ta, tb) trace =
        ( ids
        , map snd created
        , Map.fromList [ (tid, firer)
                       | (tmid, tid) <- created
                       , Just firer <- [lookup tmid fired]
                       ]
        )
      where
        events = traceEvents trace
        created = [ (tmid, tid)
                  | (_, tid, _, EventRegisterDelayCreated tmid _ _) <- events
                  , tid `elem` [ta, tb]
                  ]
        -- the thread which fires a timer reports it
        fired = [ (tmid, tid)
                | (_, tid, _, EventRegisterDelayFired tmid) <- events ]

unit_registerDelay_threadDelay :: Property
unit_registerDelay_threadDelay =
    exploreSimTrace id experiment $ \_ trace ->
        counterexample (ppTrace_ trace)
      . either (\e -> counterexample (show e) False) id
      . traceResult False
      $ trace
  where
    experiment :: IOSim s Property
    experiment = do
      v0 <- registerDelay 2
      v1 <- newTVarIO False

      _ <- forkIO $ do
        threadDelay 1
        atomically $ writeTVar v1 True

      atomically $ do
        b0 <- readTVar v0
        b1 <- readTVar v1
        check $ b0 || b1

      let delay = 2
      t0 <- getMonotonicTime
      threadDelay delay
      t1 <- getMonotonicTime

      return (t1 `diffTime` t0 === delay)

unit_timeouts_and_async_exceptions_1 :: Property
unit_timeouts_and_async_exceptions_1 =
    exploreSimTrace withRacyMainThread experiment $ \_ trace ->
        counterexample (ppTrace_ trace)
      . either (\e -> counterexample (show e) False) id
      . traceResult False
      $ trace
  where
    delay = 1

    experiment :: IOSim s Property
    experiment = do
      exploreRaces
      tid <- forkIO $ void $
        timeout delay (atomically retry)

      threadDelay (delay / 2)
      killThread tid
      threadDelay 1
      return $ property True


unit_timeouts_and_async_exceptions_2 :: Property
unit_timeouts_and_async_exceptions_2 =
    exploreSimTrace withRacyMainThread experiment $ \_ trace ->
        counterexample (ppTrace_ trace)
      . either (\e -> counterexample (show e) False) id
      . traceResult False
      $ trace
  where
    delay = 1

    experiment :: IOSim s Property
    experiment = do
      exploreRaces
      tid <- forkIO $ void $
        timeout delay (atomically retry) `catch` (\(_ :: AsyncException) -> return Nothing)

      threadDelay (delay / 2)
      killThread tid
      threadDelay 1
      return $ property True


unit_timeouts_and_async_exceptions_3 :: Property
unit_timeouts_and_async_exceptions_3 =
    exploreSimTrace withRacyMainThread experiment $ \_ trace ->
        counterexample (ppTrace_ trace)
      . either (\e -> counterexample (show e) False) id
      . traceResult False
      $ trace
  where
    delay = 1

    experiment :: IOSim s Property
    experiment = do
      exploreRaces
      tid <- forkIO $ void $
        timeout delay (atomically retry `catch` (\(_ :: AsyncException) -> return ()))

      threadDelay (delay / 2)
      killThread tid
      threadDelay 1
      return $ property True


-- | Similar to `ioProperty`, but explores races with `IOSimPOR`.
-- `exploreRaces` is enabled at the start of the `IOSim s` property.
--
ioSimPORProperty
  :: Testable property
  => Bool
  -- ^ if True the property will fail if there are any threads which
  -- didn't terminate when the main thread terminated.
  -> (forall s. IOSim s property)
  -> Property
ioSimPORProperty strict iosim =
    exploreSimTrace id (exploreRaces >> iosim) $ \_ trace ->
        counterexample (ppTrace_ trace)
      . either (\e -> counterexample (show e) False)
               property
      . traceResult strict
      $ trace


-- | The assassin of a `timeout` throws while the timed thread is masked and
-- runnable, so its exception is pending when the action finishes.  It must
-- not be raised after `timeout` returns (#269).
--
-- `timeout` runs in a forked thread, so that the steps of the timed thread
-- are racy: the steps of the main thread never start a race.
--
unit_timeout_assassin_pending_throw :: MaskingState -> Property
unit_timeout_assassin_pending_throw ms =
    ioSimPORProperty False experiment
  where
    experiment :: IOSim s Property
    experiment = do
      flag <- newTVarIO False
      w <- async $ threadDelay 1 >> atomically (writeTVar flag True)
      r <- waitCatch =<< async (setMaskingState_ ms $
             timeout 1 (atomically (readTVar flag >>= check)))
      -- The simulation ends when the main thread returns: if it did not wait
      -- for the writer, the writer would not run in the schedules in which
      -- the assassin throws first, and their race would not be explored.
      wait w
      return $ case r of
        Left e  -> counterexample (show e) False
        Right _ -> property True


-- | The timed thread catches the `TimeoutException` of its `timeout`, and
-- another thread throws it back while the timed thread is masked within the
-- frame.  Leaving the frame must only retract the assassin's exception, not
-- the forwarded one: otherwise the forwarding thread stays blocked in
-- `throwTo` forever.
--
unit_timeout_forwarded_exception :: Property
unit_timeout_forwarded_exception =
    ioSimPORProperty False experiment
  where
    experiment :: IOSim s Property
    experiment = do
      tid  <- myThreadId
      done <- newEmptyTMVarIO
      r <- try $ mask_ $ do
        _ <- timeout 1 $ do
          -- `threadDelay` is interruptible, the timeout fires here
          r' <- try (threadDelay 2)
          case r' :: Either SomeException () of
            Left e   -> void $ forkIO $ throwTo tid e
                                     >> atomically (putTMVar done ())
            Right () -> return ()
          -- let the forked thread block in `throwTo`
          uninterruptibleMask_ (threadDelay 1)
        -- an interruptible point: the forwarded exception is raised here
        atomically (takeTMVar done)
      -- the forwarding thread finished
      atomically (takeTMVar done)
      return $ counterexample (show r)
             $ isLeft (r :: Either SomeException ())


-- | The assassin of a `timeout` takes the lock, but the action finishes
-- before it throws.  The exception must not be raised after `timeout`
-- returns (#269).
--
-- `timeout` runs in a forked thread, so that the steps of the timed thread
-- are racy: the steps of the main thread never start a race.
--
unit_timeout_assassin_holds_lock :: MaskingState -> Property
unit_timeout_assassin_holds_lock ms =
    ioSimPORProperty False experiment
  where
    experiment :: IOSim s Property
    experiment = do
      r <- waitCatch =<< async (setMaskingState_ ms $
             timeout 1 (threadDelay 1 >> atomically (return ())))
      return $ case r of
        Left e  -> counterexample (show e) False
        Right _ -> property True


-- | The action throws at the deadline, and the exception unwinds through the
-- `TimeoutFrame` and is caught outside of it.  The assassin must not throw
-- after the frame is left, and its exception must not be pending (#269).
--
-- `timeout` runs in a forked thread, so that the steps of the timed thread
-- are racy: the steps of the main thread never start a race.
--
unit_timeout_assassin_frame_unwound :: MaskingState -> Property
unit_timeout_assassin_frame_unwound ms =
    ioSimPORProperty False experiment
  where
    experiment :: IOSim s Property
    experiment = do
      r <- waitCatch =<< async (do
             r <- try $ setMaskingState_ ms $
                    timeout 1 ( threadDelay 1
                             >> atomically (return ())
                             >> throwIO DivideByZero)
             -- an interruptible point, a stale exception would be raised here
             threadDelay 1
             return (r :: Either ArithException (Maybe ())))
      return $ case r of
        Left e                    -> counterexample (show e) False
        -- the timeout won
        Right (Right Nothing)     -> property True
        Right (Left DivideByZero) -> property True
        Right r'                  -> counterexample (show r') False

--
-- MonadMask properties
--

unit_set_masking_state_ST :: MaskingState -> Property
unit_set_masking_state_ST ms =
  exploreSimTrace withRacyMainThread (prop_set_masking_state ms) $ \_ trace ->
    case traceResult False trace of
      Right a -> a
      Left e  -> counterexample (show e) False

unit_unmask_ST :: MaskingState -> MaskingState -> Property
unit_unmask_ST ms ms' =
  exploreSimTrace withRacyMainThread (prop_unmask ms ms') $ \_ trace ->
    case traceResult False trace of
      Right a -> a
      Left e  -> counterexample (show e) False

unit_fork_masking_state_ST :: MaskingState -> Property
unit_fork_masking_state_ST ms =
  exploreSimTrace withRacyMainThread (prop_fork_masking_state ms) $ \_ trace ->
    case traceResult False trace of
      Right a -> a
      Left e  -> counterexample (show e) False

unit_fork_unmask_ST :: MaskingState -> MaskingState -> Property
unit_fork_unmask_ST ms ms' =
  exploreSimTrace withRacyMainThread (prop_fork_unmask ms ms') $ \_ trace ->
    case traceResult False trace of
      Right a -> a
      Left e  -> counterexample (show e) False

unit_catch_throwIO_masking_state_ST :: MaskingState -> Property
unit_catch_throwIO_masking_state_ST ms =
  exploreSimTrace withRacyMainThread (prop_catch_throwIO_masking_state ms) $ \_ trace ->
    case traceResult False trace of
      Right a -> a
      Left e  -> counterexample (show e) False

unit_catch_throwTo_masking_state_ST :: MaskingState -> Property
unit_catch_throwTo_masking_state_ST ms =
  exploreSimTrace withRacyMainThread (prop_catch_throwTo_masking_state ms) $ \_ trace ->
    case traceResult False trace of
      Right a -> a
      Left e  -> counterexample (show e) False

unit_catch_throwTo_masking_state_async_ST :: MaskingState -> Property
unit_catch_throwTo_masking_state_async_ST ms =
  exploreSimTrace withRacyMainThread (prop_catch_throwTo_masking_state_async ms) $ \_ trace ->
    case traceResult False trace of
      Right a -> a
      Left e  -> counterexample (show e) False

unit_catch_throwTo_masking_state_async_mayblock_ST :: MaskingState -> Property
unit_catch_throwTo_masking_state_async_mayblock_ST ms =
  exploreSimTrace withRacyMainThread (prop_catch_throwTo_masking_state_async_mayblock ms) $ \_ trace ->
    case traceResult False trace of
      Right a -> a
      Left e  -> counterexample (show e) False

unit_timeout_raises_pending_exception_at_blocking_op_ST :: Property
unit_timeout_raises_pending_exception_at_blocking_op_ST =
    once $ ioSimPORProperty False
         $ prop_timeout_raises_pending_exception_at_blocking_op

-- | The simulation also fails if any thread, e.g. the inner assassin, is
-- still running or blocked when the main thread returns.
--
unit_timeout_stacked_pending_exception_ST :: Property
unit_timeout_stacked_pending_exception_ST =
    once $ ioSimPORProperty True
         $ prop_timeout_stacked_pending_exception

unit_throwTo_does_not_overwrite_pending_exception_ST :: Property
unit_throwTo_does_not_overwrite_pending_exception_ST =
    once $ ioSimPORProperty False
         $ prop_throwTo_does_not_overwrite_pending_exception

unit_timeout_forwarded_exception_rethrown_ST :: Property
unit_timeout_forwarded_exception_rethrown_ST =
    once $ ioSimPORProperty False
         $ prop_timeout_forwarded_exception_rethrown

unit_timeout_raises_pending_exception_on_unmask_ST :: Property
unit_timeout_raises_pending_exception_on_unmask_ST =
    once $ ioSimPORProperty False
         $ prop_timeout_raises_pending_exception_on_unmask

unit_throwTo_interrupted_by_pending_exception_ST :: Property
unit_throwTo_interrupted_by_pending_exception_ST =
    once $ ioSimPORProperty False
         $ prop_throwTo_interrupted_by_pending_exception

unit_throwTo_thrower_killed_ST :: Property
unit_throwTo_thrower_killed_ST =
    once $ ioSimPORProperty False $ prop_throwTo_thrower_killed

unit_throwTo_cancelled_thrower_not_woken_ST :: Property
unit_throwTo_cancelled_thrower_not_woken_ST = once $
    exploreSimTrace id
      (exploreRaces >> prop_throwTo_cancelled_thrower_not_woken)
      $ \_ trace ->
        counterexample (ppTrace_ trace)
      . either (\e -> counterexample (show e) False) id
      . traceResult False
      $ trace


prop_racyByLabel :: (Maybe ThreadLabel -> Bool)
                 -> Bool
                 -> (forall s. IOSim s IOSimThreadId)
                 -> Property
prop_racyByLabel racyByLabel expected sim =
    exploreSimTrace (withRacyByLabel racyByLabel)
                    sim $ \_ trace ->
      case traceResult False trace of
        Right tid -> counterexample (ppTrace trace)
                   $ isRacyThreadId tid === expected
        Left e    -> counterexample (show e) False
  where
    isRacyThreadId RacyThreadId{}      = True
    isRacyThreadId ThreadId{}          = False
    isRacyThreadId RacyTimerThreadId{} = True
    isRacyThreadId TimerThreadId{}     = False


unit_racyByLabel_1
  , unit_racyByLabel_2
  , unit_racyByLabel_3
  , unit_racyByLabel_4 :: Property

unit_racyByLabel_1 = once $
    prop_racyByLabel
      (\case Nothing -> False
             Just "x" -> True
             Just{}  -> False
      )
      True
      sim
  where
    sim :: IOSim s IOSimThreadId
    sim = forkLabelledIO "x" (pure ())

unit_racyByLabel_2 = once $
    prop_racyByLabel
      (\case Nothing -> False
             Just "x" -> True
             Just{}  -> False
      )
      False
      sim
  where
    sim :: IOSim s IOSimThreadId
    sim = forkIO (labelThisThread "x")

-- main thread is racy
unit_racyByLabel_3 = once $
    prop_racyByLabel
      (const True)
      True
      sim
  where
    sim :: IOSim s IOSimThreadId
    sim = myThreadId

unit_racyByLabel_4 = once $
    prop_racyByLabel
      (\case Nothing -> False
             Just "x" -> True
             Just{}  -> False
      )
      True
      sim
  where
    sim :: IOSim s IOSimThreadId
    sim = asyncThreadId <$> asyncLabelled "x" (pure ())

-- | Every labelled `fork` and `async` function passes the label to `Fork`.
--
unit_racyByLabel_5 :: Property
unit_racyByLabel_5 = once $ conjoin
    [ counterexample (show fork)
    $ prop_racyByLabel (== Just "x") True
    $ fst <$> runLabelledFork fork "x" (pure ())
    | fork <- [minBound .. maxBound]
    ]

-- | Like 'unit_racyByLabel_5' but in `ReaderT`, whose instances must pass the
-- label to the underlying monad rather than label the thread after it was
-- forked.
--
unit_racyByLabel_6 :: Property
unit_racyByLabel_6 = once $ conjoin
    [ counterexample (show fork)
    $ prop_racyByLabel (== Just "x") True
    $ fmap fst $ flip runReaderT () $ runLabelledFork fork "x" (pure ())
    | fork <- [minBound .. maxBound]
    ]

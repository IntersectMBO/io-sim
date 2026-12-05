{-# LANGUAGE DataKinds          #-}
{-# LANGUAGE DeriveAnyClass     #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia        #-}
{-# LANGUAGE PatternSynonyms    #-}
{-# LANGUAGE RoleAnnotations    #-}
{-# LANGUAGE ViewPatterns       #-}

-- | Common types shared between `IOSim` and `IOSimPOR`.
--
module Control.Monad.IOSim.CommonTypes
  ( IOSimThreadId (RacyThreadId, ThreadId, RacyTimerThreadId, TimerThreadId)
  , isRacyThreadId
  , isTimerThreadId
  , ppIOSimThreadId
  , StepId
  , ppStepId
  , childThreadId
  , TVarId (..)
  , VarId
  , TimeoutId (..)
  , ClockId (..)
  , VectorClock (..)
  , ppVectorClock
  , unTimeoutId
  , ThreadLabel
  , TVarLabel
  , TVar (..)
  , SomeTVar (..)
  , someTVarToLabelled
  , Deschedule (..)
  , ThreadStatus (..)
  , BlockedReason (..)
  , Labelled (..)
  , ppLabelled
  , Unique (..)
    -- * Utils
  , ppList
  ) where

import Control.DeepSeq (NFData (..))
import Control.Monad.Class.MonadSTM (TraceValue)
import Control.Monad.ST.Lazy

import NoThunks.Class

import Data.Binary.Get (Get, getWord32be, getWord8, runGet)
import Data.Binary.Put (Put, execPut, putWord32be, putWord8)
import Data.ByteString.Builder.Extra (smallChunkSize, toLazyByteStringWith,
           untrimmedStrategy)
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Short (ShortByteString)
import Data.ByteString.Short qualified as SBS
import Data.Hashable
import Data.Int (Int32, Int64)
import Data.List (intercalate, intersperse)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Monoid (Sum (..))
import Data.Set (Set)
import Data.STRef.Lazy
import Data.Word (Word32, Word8)
import GHC.Generics
import Quiet


-- | A thread id.
--
-- /IOSimPOR/: 'RacyThreadId' indicates that this thread is taken into account
-- when discovering races.  A thread is marked as racy iff one of the following
-- conditions is satisfied:
--
-- * `Control.Monad.Class.MonadTest.exploreRaces` was
-- executed in it; or
-- * it's a thread forked by a racy thread; or
-- * it is forked with one of `forkLabelledIO`, `asyncLabelled`,
--   `withAsyncLabelled` or similar, and `explorationRacyByLabel` callback match
--   the thread label.
--
-- /IOSimPOR/ also runs a thread for each `registerDelay`, `newTimeout` or
-- `threadDelay` timer which fires, see 'RacyTimerThreadId'.
--
-- A thread id is one of 'RacyThreadId', 'ThreadId', 'RacyTimerThreadId' or
-- 'TimerThreadId'.  These are pattern synonyms over a packed encoding, which
-- `IOSimPOR` compares in its hottest loops (`Set` and `Map` operations in
-- `updateRaces`): comparing two packed ids is a @memcmp@ rather than a walk
-- down two lists.
--
-- The encoding is a tag byte (the constructor), then each element @i@ of the
-- path as a big-endian @Word32@ @i + 2^31@, a four byte @0@ terminator, and
-- for a timer thread its timer number encoded as a path element.  It preserves
-- the order a derived 'Ord' would give: by constructor, then by path, then by
-- timer number.  The order is load-bearing: it decides the default schedule
-- (see @schedule@).  Path elements and timer numbers are in
-- @[-(2^31 - 1), 2^31 - 1]@.
--
newtype IOSimThreadId = IOSimThreadId ShortByteString
  deriving stock    (Eq, Ord, Generic)
  deriving anyclass NFData
  deriving NoThunks via OnlyCheckWhnfNamed "IOSimThreadId" IOSimThreadId

instance Hashable IOSimThreadId

-- | A racy thread (`IOSimPOR` only), shown in the trace with curly braces,
-- e.g. `Thread {2,3}`.
pattern RacyThreadId :: [Int] -> IOSimThreadId
pattern RacyThreadId is <- (viewThreadId -> RacyThreadIdView is)
  where RacyThreadId is = encodeThreadId racyThreadIdTag is Nothing

-- | A non racy thread.  They have higher priority than racy threads in
-- `IOSimPOR` scheduler.
pattern ThreadId :: [Int] -> IOSimThreadId
pattern ThreadId is <- (viewThreadId -> ThreadIdView is)
  where ThreadId is = encodeThreadId threadIdTag is Nothing

-- | A racy thread which fires a `registerDelay`, `newTimeout` or
-- `threadDelay` timer (`IOSimPOR` only).  @RacyTimerThreadId is n@ fires the
-- @n@-th `registerDelay` or `newTimeout` timer created by the thread with id
-- @is@, which was racy then, or for @n = 0@ one of its `threadDelay` timers.
-- Shown in the trace as e.g. `Timer {2,3}#1`.
pattern RacyTimerThreadId :: [Int] -> Int -> IOSimThreadId
pattern RacyTimerThreadId is n <- (viewThreadId -> RacyTimerThreadIdView is n)
  where RacyTimerThreadId is n = encodeThreadId racyTimerThreadIdTag is (Just n)

-- | A non racy thread which fires a `registerDelay`, `newTimeout` or
-- `threadDelay` timer, shown in the trace as e.g. `Timer [2,3]#1`, see
-- 'RacyTimerThreadId'.
pattern TimerThreadId :: [Int] -> Int -> IOSimThreadId
pattern TimerThreadId is n <- (viewThreadId -> TimerThreadIdView is n)
  where TimerThreadId is n = encodeThreadId timerThreadIdTag is (Just n)

{-# COMPLETE RacyThreadId, ThreadId, RacyTimerThreadId, TimerThreadId #-}

-- | Shown as a value of a type with the four constructors would be.
instance Show IOSimThreadId where
    showsPrec d tid = showParen (d > 10) $ case tid of
      RacyThreadId is        -> showString "RacyThreadId " . showsPrec 11 is
      ThreadId is            -> showString "ThreadId " . showsPrec 11 is
      RacyTimerThreadId is n -> showString "RacyTimerThreadId " . showsPrec 11 is
                              . showChar ' ' . showsPrec 11 n
      TimerThreadId is n     -> showString "TimerThreadId " . showsPrec 11 is
                              . showChar ' ' . showsPrec 11 n

data IOSimThreadIdView =
    RacyThreadIdView      [Int]
  | ThreadIdView          [Int]
  | RacyTimerThreadIdView [Int] Int
  | TimerThreadIdView     [Int] Int

racyThreadIdTag, threadIdTag, racyTimerThreadIdTag, timerThreadIdTag :: Word8
racyThreadIdTag      = 0
threadIdTag          = 1
racyTimerThreadIdTag = 2
timerThreadIdTag     = 3

encodeThreadId :: Word8 -> [Int] -> Maybe Int -> IOSimThreadId
encodeThreadId tag is n =
    IOSimThreadId . SBS.toShort . BL.toStrict
  -- `runPut` would start with a buffer of about 4KB; instead we write into a
  -- buffer of the size of the encoding, which `BL.toStrict` returns without
  -- a copy.  `size` is only a hint for the first buffer: if it is too small
  -- the result is still correct, at the cost of a copy.
  . toLazyByteStringWith (untrimmedStrategy size smallChunkSize) BL.empty
  . execPut
  $ encoding
  where
    layout :: Monoid a => (Word8 -> a) -> (Word32 -> a) -> a
    {-# INLINE layout #-}
    layout byte word =
           byte tag
        <> foldMap (word . element) is
        <> word 0 -- path terminator
        <> foldMap (word . element) n
      where
        element :: Int -> Word32
        element i
          -- exclude `minBound` which would be encoded as `0`, the path terminator
          | i >  fromIntegral (minBound :: Int32)
          , i <= fromIntegral (maxBound :: Int32)
          -- in `Int64`, since `0x80000000` is out of the range of a 32-bit `Int`
          = fromIntegral (fromIntegral i + 0x80000000 :: Int64)

          | otherwise
          = error ("IOSimThreadId: " ++ show i ++ " is out of range")

    -- the sizes of `putWord8` and `putWord32be`
    size :: Int
    size = getSum (layout (const 1) (const 4))

    encoding :: Put
    encoding = layout putWord8 putWord32be

viewThreadId :: IOSimThreadId -> IOSimThreadIdView
viewThreadId (IOSimThreadId sbs) =
    runGet getView (BL.fromStrict (SBS.fromShort sbs))
  where
    getView :: Get IOSimThreadIdView
    getView = do
      tag  <- getWord8
      path <- getPath
      case tag of
        0 -> pure (RacyThreadIdView path)
        1 -> pure (ThreadIdView path)
        2 -> RacyTimerThreadIdView path <$> getElement
        3 -> TimerThreadIdView path <$> getElement
        _ -> fail ("IOSimThreadId: unknown tag " ++ show tag)

    -- path elements up to the `0` terminator
    getPath :: Get [Int]
    getPath = do
      w <- getWord32be
      if w == 0
        then pure []
        else (fromElement w :) <$> getPath

    getElement :: Get Int
    getElement = fromElement <$> getWord32be

    fromElement :: Word32 -> Int
    -- in `Int64`, since `0x80000000` is out of the range of a 32-bit `Int`
    fromElement w = fromIntegral (fromIntegral w - 0x80000000 :: Int64)

-- | The tag byte, read directly: `isRacyThreadId` and `isTimerThreadId` are
-- used in the scheduler on every step.
threadIdTagOf :: IOSimThreadId -> Word8
threadIdTagOf (IOSimThreadId sbs) = SBS.index sbs 0
{-# INLINE threadIdTagOf #-}

-- | 'RacyThreadId' or 'RacyTimerThreadId'; checks the tag only.
isRacyThreadId :: IOSimThreadId -> Bool
isRacyThreadId tid = tag == racyThreadIdTag || tag == racyTimerThreadIdTag
  where tag = threadIdTagOf tid
{-# INLINE isRacyThreadId #-}

-- | 'RacyTimerThreadId' or 'TimerThreadId'; checks the tag only.
isTimerThreadId :: IOSimThreadId -> Bool
isTimerThreadId tid = threadIdTagOf tid >= racyTimerThreadIdTag
{-# INLINE isTimerThreadId #-}

ppIOSimThreadId :: IOSimThreadId -> String
ppIOSimThreadId (RacyThreadId as) = "Thread {"++ intercalate "," (map show as) ++"}"
ppIOSimThreadId     (ThreadId as) = "Thread " ++ show as
ppIOSimThreadId (RacyTimerThreadId as n) = "Timer {"++ intercalate "," (map show as) ++"}#" ++ show n
ppIOSimThreadId     (TimerThreadId as n) = "Timer " ++ show as ++ "#" ++ show n

childThreadId :: Bool
              -- ^ 'threadRacy' flag for 'IOSimPOR'
              -> IOSimThreadId
              -> Int
              -- ^ 'threadNextTId'
              -> IOSimThreadId
childThreadId _     (RacyThreadId is) i = RacyThreadId (is ++ [i])
childThreadId False (ThreadId     is) i = ThreadId     (is ++ [i])
childThreadId True  (ThreadId     is) i = RacyThreadId (is ++ [i])
-- a thread which fires a timer only writes the timer's `TVar`, or wakes up the
-- thread which sleeps in a `threadDelay`
childThreadId _     tid@RacyTimerThreadId {} _ =
    error ("childThreadId: " ++ ppIOSimThreadId tid ++ " fires a timer, it does not fork")
childThreadId _     tid@TimerThreadId {}     _ =
    error ("childThreadId: " ++ ppIOSimThreadId tid ++ " fires a timer, it does not fork")

-- | Execution step in `IOSimPOR` is identified by the thread id and
-- a monotonically increasing number (thread specific).
--
type StepId = (IOSimThreadId, Int)

ppStepId :: (IOSimThreadId, Int) -> String
ppStepId (tid, step) | step < 0
                     = concat [ppIOSimThreadId tid, ".-"]
ppStepId (tid, step) = concat [ppIOSimThreadId tid, ".", show step]


type VarId = Int
-- | 'TVar's are used to emulate other shared variables. Each one comes with
-- its own id constructor.
data TVarId =
    TVarId  !VarId
    -- ^ a `TVar`
  | TMVarId !VarId
    -- ^ a `TMVar` simulated by a `TVar`.
  | MVarId  !VarId
    -- ^ an `MVar` simulated by a `TVar`.
  | TQueueId !VarId
    -- ^ a 'TQueue` simulated by a `TVar`.
  | TBQueueId !VarId
    -- ^ a 'TBQueue` simulated by a `TVar`.
  | TSemId !VarId
    -- ^ a 'TSem` simulated by a `TVar`.
  -- TODO: `TChan`
  deriving (Eq, Ord, Show)
newtype TimeoutId   = TimeoutId Int   deriving (Eq, Ord, Enum, Show)
newtype ClockId     = ClockId   [Int] deriving (Eq, Ord, Show)
-- | A vector clock of the race window (`vClockEpoch`) in which it was last
-- updated.  Races never span a time advance, so a clock of an earlier window
-- tells nothing about the steps of the current one: joining it with a clock of
-- the current window drops it.
data VectorClock = VectorClock { vClockEpoch    :: !Int,
                                 getVectorClock :: !(Map IOSimThreadId Int) }
  deriving Generic
  deriving Show via Quiet VectorClock

ppVectorClock :: VectorClock -> String
ppVectorClock (VectorClock _ m) = "VectorClock " ++ "[" ++ concat (intersperse ", " (ppStepId <$> Map.toList m)) ++ "]"

unTimeoutId :: TimeoutId -> Int
unTimeoutId (TimeoutId a) = a

type ThreadLabel = String
type TVarLabel   = String

data TVar s a = TVar {

       -- | The identifier of this var.
       --
       tvarId      :: !TVarId,

       -- | Label.
       tvarLabel   :: !(STRef s (Maybe TVarLabel)),

       -- | The var's current value
       --
       tvarCurrent :: !(STRef s a),

       -- | A stack of undo values. This is only used while executing a
       -- transaction.
       --
       tvarUndo    :: !(STRef s [a]),

       -- | Thread Ids of threads blocked on a read of this var. It is
       -- represented in reverse order of thread wakeup, without duplicates.
       --
       -- To avoid duplicates efficiently, the operations rely on a copy of the
       -- thread Ids represented as a set.
       --
       tvarBlocked :: !(STRef s ([IOSimThreadId], Set IOSimThreadId)),

       -- | The vector clock of the current value.
       --
       tvarVClock  :: !(STRef s VectorClock),

       -- | Callback to construct a trace which will be attached to the dynamic
       -- trace each time the `TVar` is committed.
       tvarTrace   :: !(STRef s (Maybe (Maybe a -> a -> ST s TraceValue)))
     }

instance Eq (TVar s a) where
    TVar {tvarId = a} == TVar {tvarId = b} = a == b

data SomeTVar s where
  SomeTVar :: !(TVar s a) -> SomeTVar s

someTVarToLabelled :: SomeTVar s -> ST s (Labelled (SomeTVar s))
someTVarToLabelled tv@(SomeTVar var) = do
  lbl <- readSTRef (tvarLabel var)
  pure (Labelled tv lbl)

data Deschedule = Yield
                | Interruptable
                | Blocked BlockedReason
                | Terminated
                | Sleep
  deriving Show

data ThreadStatus = ThreadRunning
                  | ThreadBlocked BlockedReason
                  | ThreadDone
  deriving (Eq, Show)

data BlockedReason = BlockedOnSTM
                   | BlockedOnDelay
                   | BlockedOnThrowTo !IOSimThreadId
                     -- ^ blocked in `throwTo` to the given thread
  deriving (Eq, Show)

-- | A labelled value.
--
-- For example 'labelThread' or `labelTVar' will insert a label to `IOSimThreadId`
-- (or `TVarId`).
data Labelled a = Labelled {
    l_labelled :: !a,
    l_label    :: !(Maybe String)
  }
  deriving (Eq, Ord, Generic, Functor)
  deriving Show via Quiet (Labelled a)

ppLabelled :: (a -> String) -> Labelled a -> String
ppLabelled pp Labelled { l_labelled = a, l_label = Nothing  } = pp a
ppLabelled pp Labelled { l_labelled = a, l_label = Just lbl } = concat ["Labelled ", pp a, " ", lbl]

-- | Abstract unique symbols à la "Data.Unique".
newtype Unique s = MkUnique{ unMkUnique :: Integer }
  deriving stock   (Eq, Ord)
  deriving newtype NFData
type role Unique nominal

instance Hashable (Unique s) where
  hash = fromInteger . unMkUnique
  hashWithSalt = defaultHashWithSalt

--
-- Utils
--

ppList :: (a -> String) -> [a] -> String
ppList pp as = "[" ++ concat (intersperse ", " (map pp as)) ++ "]"

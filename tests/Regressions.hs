{-# LANGUAGE BinaryLiterals      #-}
{-# LANGUAGE CPP                 #-}
{-# LANGUAGE MagicHash           #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications    #-}
{-# LANGUAGE UnboxedTuples       #-}
{-# OPTIONS_GHC -Wno-x-partial #-}
module Regressions (tests) where

import Control.Exception     (evaluate)
import Control.Monad         (replicateM)
import Data.Bits             (shiftL)
import Data.Char             (digitToInt)
import Data.Coerce           (coerce)
import Data.Functor.Identity (Identity (..))
import Data.Hashable         (Hashable (..))
import Data.List             (delete, sort)
import Data.Maybe            (fromJust, isJust, isNothing)
import Data.Typeable         (Typeable)
import GHC.Exts              (touch#)
import GHC.IO                (IO (..))
import Numeric.Natural       (Natural)
import System.Mem            (performGC)
import System.Mem.Weak       (deRefWeak, mkWeakPtr)
import System.Random         (randomIO)
import Test.HUnit            (Assertion, assert, assertFailure, (@?=))
import Test.QuickCheck
import Test.Tasty            (TestTree, testGroup)
import Test.Tasty.HUnit      (testCase)
import Test.Tasty.QuickCheck (testProperty)
import Util.Key              (Key, collisionAtHash, incKey)

import qualified Data.HashMap.Internal       as HMI
import qualified Data.HashMap.Internal.Array as A
import qualified Data.HashMap.Lazy           as HML
import qualified Data.HashMap.Strict         as HMS
import qualified Data.HashSet                as HS
import qualified Test.Tasty                  as Tasty

import qualified Data.Foldable  as Foldable
import qualified Data.List      as List
import           NoThunks.Class (OnlyCheckWhnf (..), noThunksInValues)

issue32 :: Assertion
issue32 = assert $ isJust $ HMS.lookup 7 m'
  where
    ns = [0..16] :: [Int]
    m = HMS.fromList (zip ns (repeat []))
    m' = HMS.delete 10 m

------------------------------------------------------------------------
-- Issue #39

-- First regression

issue39 :: Assertion
issue39 = assert $ hm1 == hm2
  where
    hm1 = HMS.fromList ([a, b] `zip` [1, 1 :: Int ..])
    hm2 = HMS.fromList ([b, a] `zip` [1, 1 :: Int ..])
    a = (1, -1) :: (Int, Int)
    b = (-1, 1) :: (Int, Int)

-- Second regression

newtype Keys = Keys [Int]
  deriving Show

instance Arbitrary Keys where
  arbitrary = sized $ \l -> do
    pis <- replicateM (l+1) positiveInt
    return (Keys $ prefixSum pis)

  shrink (Keys ls) =
    let l = length ls
    in if l == 1
          then []
          else [ Keys (dropAt i ls) | i <- [0..l-1] ]

positiveInt :: Gen Int
positiveInt = (+1) . abs <$> arbitrary

prefixSum :: [Int] -> [Int]
prefixSum = loop 0
  where
    loop _      []     = []
    loop prefix (l:ls) = let n = l + prefix
                         in n : loop n ls

dropAt :: Int -> [a] -> [a]
dropAt _ []                 = []
dropAt i (l:ls) | i == 0    = ls
                | otherwise = l : dropAt (i-1) ls

propEqAfterDelete :: Keys -> Bool
propEqAfterDelete (Keys keys) =
  let keyMap = mapFromKeys keys
      k      = head keys
  in  HMS.delete k keyMap == mapFromKeys (delete k keys)

mapFromKeys :: [Int] -> HMS.HashMap Int ()
mapFromKeys keys = HMS.fromList (zip keys (repeat ()))

------------------------------------------------------------------------
-- Issue #254

-- Key type that always collides.
newtype KC = KC Int
  deriving (Eq, Ord, Show)
instance Hashable KC where
  hashWithSalt salt _ = salt

touch :: a -> IO ()
touch a = IO (\s -> (# touch# a s, () #))

-- We want to make sure that old values in the HashMap are evicted when new values are inserted,
-- even if they aren't evaluated. To do that, we use the WeakPtr trick described at
-- http://simonmar.github.io/posts/2018-06-20-Finding-fixing-space-leaks.html.
-- We insert a value named oldV into the HashMap, then insert over it, checking oldV is no longer reachable.
--
-- To make the test robust, it's important that oldV isn't hoisted up to the top or shared.
-- To do that, we generate it randomly.
issue254Lazy :: Assertion
issue254Lazy = do
  i :: Int <- randomIO
  let oldV = error $ "Should not be evaluated: " ++ show i
  weakV <- mkWeakPtr oldV Nothing -- add the ability to test whether oldV is alive
  mp <- evaluate $ HML.insert (KC 1) (error "Should not be evaluated") $ HML.fromList [(KC 0, "1"), (KC 1, oldV)]
  performGC
  res <- deRefWeak weakV -- gives Just if oldV is still alive
  touch mp -- makes sure that we didn't GC away the whole HashMap, just oldV
  assert $ isNothing res

-- Like issue254Lazy, but using strict HashMap
issue254Strict :: Assertion
issue254Strict = do
  i :: Int <- randomIO
  let oldV = show i
  weakV <- mkWeakPtr oldV Nothing
  mp <- evaluate $ HMS.insert (KC 1) "3" $ HMS.fromList [(KC 0, "1"), (KC 1, oldV)]
  performGC
  res <- deRefWeak weakV
  touch mp
  assert $ isNothing res

------------------------------------------------------------------------
-- Issue #379


issue379Union :: Assertion
issue379Union = do
  let m0 = HMS.fromList [(KC 1, ()), (KC 2, ())]
  let m1 = HMS.fromList [(KC 2, ()), (KC 3, ())]
  let u = m0 `HMS.union` m1
  mThunkInfo <- noThunksInValues mempty (Foldable.toList u)
  assert $ isNothing mThunkInfo

issue379StrictUnionWith :: Assertion
issue379StrictUnionWith = do
  let m0 = HMS.fromList [(KC 1, 10), (KC 2, 20 :: Int)]
  let m1 = HMS.fromList [(KC 2, 20), (KC 3, 30)]
  let u = HMS.unionWith (+) m0 m1
  mThunkInfo <- noThunksInValues mempty (Foldable.toList u)
  assert $ isNothing mThunkInfo

issue379StrictUnionWithKey :: Assertion
issue379StrictUnionWithKey = do
  let m0 = HMS.fromList [(KC 1, 10), (KC 2, 20 :: Int)]
  let m1 = HMS.fromList [(KC 2, 20), (KC 3, 30)]
  let u = HMS.unionWithKey (\(KC i) v0 v1 -> i + v0 + v1) m0 m1
  mThunkInfo <- noThunksInValues mempty (Foldable.toList u)
  assert $ isNothing mThunkInfo

issue379StrictUnionWithCollisionLeaf :: Assertion
issue379StrictUnionWithCollisionLeaf = do
  let m0 = HMS.fromList [(KC 1, 10), (KC 2, 20 :: Int)]
  let u = HMS.unionWith (+) m0 (HMS.singleton (KC 2) 20)
  mThunkInfo <- noThunksInValues mempty (Foldable.toList u)
  assert $ isNothing mThunkInfo

-- Another key type that always collides.
--
-- Note (sjakobi): The KC newtype of Int somehow can't be used to demonstrate
-- the space leak in issue379LazyUnionWith. This type does the trick.
newtype SC = SC String
  deriving (Eq, Ord, Show)
instance Hashable SC where
  hashWithSalt salt _ = salt

issue379LazyUnionWith :: Assertion
issue379LazyUnionWith = do
  i :: Int <- randomIO
  let k = SC (show i)
  weakK <- mkWeakPtr k Nothing -- add the ability to test whether k is alive
  let f :: Int -> Int
      f x = error ("Should not be evaluated " ++ show x)
  let m = HML.fromList [(SC "1", f 1), (SC "2", f 2), (k, f 3)]
  let u = HML.unionWith (+) m m
  Just v <- evaluate $ HML.lookup k u
  performGC
  res <- deRefWeak weakK -- gives Just if k is still alive
  touch v -- makes sure that we didn't GC away the combined value
  assert $ isNothing res

------------------------------------------------------------------------
-- Issue #381

issue381mapMaybe :: Assertion
issue381mapMaybe = do
  let m0 = HMS.fromList [(KC 1, 10), (KC 2, 20 :: Int)]
  let m1 = HMS.mapMaybe (Just . (+ 1)) m0
  mThunkInfo <- noThunksInValues mempty (Foldable.toList m1)
  assert $ isNothing mThunkInfo

issue381mapMaybeWithKey :: Assertion
issue381mapMaybeWithKey = do
  let m0 = HMS.fromList [(KC 1, 10), (KC 2, 20 :: Int)]
  let m1 = HMS.mapMaybeWithKey (\(KC k) v -> Just (k + v)) m0
  mThunkInfo <- noThunksInValues mempty (Foldable.toList m1)
  assert $ isNothing mThunkInfo

------------------------------------------------------------------------
-- Issue #382

issue382 :: Assertion
issue382 = do
  i :: Int <- randomIO
  let k = SC (show i)
  weakK <- mkWeakPtr k Nothing -- add the ability to test whether k is alive
  let f :: Int -> Int -> Int
      f x = error ("Should not be evaluated " ++ show x)
  let m = HML.fromListWith f [(k, 1), (k, 2)]
  Just v <- evaluate $ HML.lookup k m
  performGC
  res <- deRefWeak weakK -- gives Just if k is still alive
  touch v -- makes sure that we didn't GC away the combined value
  assert $ isNothing res

------------------------------------------------------------------------
-- Issue #383

-- Custom Functor to prevent interference from alterF rules
newtype MyIdentity a = MyIdentity a
instance Functor MyIdentity where
  fmap f (MyIdentity x) = MyIdentity (f x)

issue383 :: Assertion
issue383 = do
  i :: Int <- randomIO
  let f Nothing = MyIdentity (Just (fromIntegral @Int @Natural (abs i)))
      f Just{}  = MyIdentity (error "Impossible")
  let (MyIdentity m) = HMS.alterF f () mempty
  mThunkInfo <- noThunksInValues mempty (Foldable.toList m)
  assert $ isNothing mThunkInfo

------------------------------------------------------------------------
-- Issue #420

issue420 :: Assertion
issue420 = do
  let k1 :: Int = 1 `shiftL` 10
  let k2 :: Int = 2 `shiftL` 10
  let s0 = HS.fromList [k1, k2]
  let s1 = s0 `HS.intersection` s0
  assert $ k1 `HS.member` s1
  assert $ k2 `HS.member` s1

------------------------------------------------------------------------
-- Issue 491

issue491 :: TestTree
issue491 = Tasty.localOption (Tasty.mkTimeout 1000000) $ testGroup "issue491" $
    [ testCase "1" $ assert $ m [0, -1] `HML.isSubmapOf` m [0, -1]
    , testCase "2" $ assert $ m [1, 0b11111] `HML.isSubmapOf` m [1, 0b11111]
    , testCase "3" $ assert $ m [0, 1] `HML.isSubmapOf` m [0, 1, 0b11111]
    ]
  where m = HS.toMap . HS.fromList @Int

------------------------------------------------------------------------
-- Issue #599

issue599 :: TestTree
issue599 = testGroup "issue599"
    [ testCase "Empty" $ noThunksAfterAlterF []
    , testCase "Leaf, different hash" $ noThunksAfterAlterF [k1]
    , testCase "Leaf, same hash" $ noThunksAfterAlterF [kB]
    , testCase "BitmapIndexed" $ noThunksAfterAlterF [k1, k2]
    , testCase "Collision" $ noThunksAfterAlterF [kB, kC]
    , testCase "Leaf, present key" $ noThunksAfterAlterF [kA]
    , testCase "Collision, present key" $ noThunksAfterAlterF [kA, kB]
    , testCase "present key, unused default" $ do
        let f = Identity . Just . maybe (error "Should not be evaluated") opaqueSucc
        m <- evaluate $ runIdentity $ HMS.alterF f kA (HMS.singleton kA 1)
        assert $ m == HMS.singleton kA 2
    ]
  where
    (kA, kB, kC, _) = collisionAtHash 0
    k1 = incKey kA
    k2 = incKey k1

    noThunksAfterAlterF ks = do
      v <- randomIO
      let m = issue599AlterF v kA (HMS.fromList [(k, 0) | k <- ks])
      mThunkInfo <- noThunksInValues mempty (Foldable.toList m)
      assert $ isNothing mThunkInfo

-- The shape of the function makes the "alterFinsertWith" rule fire.
issue599AlterF :: Int -> Key -> HMS.HashMap Key Int -> HMS.HashMap Key Int
issue599AlterF v k m =
  runIdentity $ HMS.alterF (Identity . Just . maybe (opaqueSucc v) opaqueSucc) k m

opaqueSucc :: Int -> Int
opaqueSucc = succ
{-# NOINLINE opaqueSucc #-}

------------------------------------------------------------------------
-- Issue #601

-- | A key that hashes to the number it spells: @hash (Numeral "33") == 33@.
newtype Numeral = Numeral String
  deriving Eq

instance Hashable Numeral where
  -- Whether 'issue601' triggers the bug is sensitive to how this is written.
  hash (Numeral s) = Foldable.foldl' (\h c -> 10 * h + digitToInt c) 0 s
  hashWithSalt salt k = hashWithSalt salt (hash k)

-- 'HS.fromList' used to build the set with in-place inserts in a pure fold.
-- GHC could therefore share the set for the known prefix between the calls
-- of @fromListWithPrefix@, and the second call below returned [1, 2, 33, 65].
issue601 :: Assertion
issue601 = do
  -- 33 and 65 go to the root slot that 1 occupies.
  hashes (fromListWithPrefix [Numeral "33"]) @?= [1, 2, 33]
  hashes (fromListWithPrefix [Numeral "65"]) @?= [1, 2, 65]
  where
    fromListWithPrefix :: [Numeral] -> HS.HashSet Numeral
    fromListWithPrefix ks = HS.fromList ([Numeral "1", Numeral "2"] ++ ks)
    {-# NOINLINE fromListWithPrefix #-}

    hashes = sort . map hash . HS.toList

------------------------------------------------------------------------
-- Issue #613

data Side = L | R
  deriving (Eq, Show)

-- | A key that records which map it comes from. '==' ignores the 'Side'.
data Sided = Sided Side Key
  deriving Show

instance Eq Sided where
  Sided _ a == Sided _ b = a == b

instance Hashable Sided where
  hashWithSalt salt (Sided _ k) = hashWithSalt salt k

-- | When a key occurs in both maps, the first map's key is kept and passed to
-- the combining function.
issue613 :: TestTree
issue613 = testGroup "issue613"
    [ testGroup "HashSet"
        [ t "union" List.union $ \a b ->
            HS.toList (HS.union (HMS.keysSet a) (HMS.keysSet b))
        , t "intersection" List.intersect $ \a b ->
            HS.toList (HS.intersection (HMS.keysSet a) (HMS.keysSet b))
        ]
    , testGroup "Lazy"
        [ t "union" List.union $ \a b -> HML.keys (HML.union a b)
        , t "intersection" List.intersect $ \a b -> HML.keys (HML.intersection a b)
        , t "unionWithKey, key" List.union $ \a b ->
            HML.keys (HML.unionWithKey (\_ _ y -> y) a b)
        , t "unionWithKey, argument" List.union $ \a b ->
            HML.elems (HML.unionWithKey (\k _ _ -> k) a b)
        , t "intersectionWithKey, key" List.intersect $ \a b ->
            HML.keys (HML.intersectionWithKey (\_ _ y -> y) a b)
        , t "intersectionWithKey, argument" List.intersect $ \a b ->
            HML.elems (HML.intersectionWithKey (\k _ _ -> k) a b)
        , t "differenceWithKey, key" const $ \a b ->
            HML.keys (HML.differenceWithKey (\_ _ y -> Just y) a b)
        , t "differenceWithKey, argument" const $ \a b ->
            HML.elems (HML.differenceWithKey (\k _ _ -> Just k) a b)
        ]
    , testGroup "Strict"
        [ t "unionWithKey, key" List.union $ \a b ->
            HMS.keys (HMS.unionWithKey (\_ _ y -> y) a b)
        , t "unionWithKey, argument" List.union $ \a b ->
            HMS.elems (HMS.unionWithKey (\k _ _ -> k) a b)
        , t "intersectionWithKey, key" List.intersect $ \a b ->
            HMS.keys (HMS.intersectionWithKey (\_ _ y -> y) a b)
        , t "intersectionWithKey, argument" List.intersect $ \a b ->
            HMS.elems (HMS.intersectionWithKey (\k _ _ -> k) a b)
        , t "differenceWithKey, key" const $ \a b ->
            HMS.keys (HMS.differenceWithKey (\_ _ y -> Just y) a b)
        , t "differenceWithKey, argument" const $ \a b ->
            HMS.elems (HMS.differenceWithKey (\k _ _ -> Just k) a b)
        ]
    ]
  where
    (kA, kB, kC, _) = collisionAtHash 0

    -- These cover every pairing of empty map, leaf, collision, BitmapIndexed
    -- and Full. The Full node contains a leaf or a collision for kA's hash.
    subsets = List.subsequences [kA, kB, kC, incKey kA] ++ [full, kB : full]
    full = take 32 (iterate incKey kA)

    mk :: Side -> [Key] -> HMS.HashMap Sided Sided
    mk side ks = HMS.fromList [(k, k) | k <- map (Sided side) ks]

    t :: String
      -> ([Key] -> [Key] -> [Key])
      -- ^ The keys expected in the result
      -> (HMS.HashMap Sided Sided -> HMS.HashMap Sided Sided -> [Sided])
      -> TestTree
    t name model f = testCase name $ sequence_
      [ sort [(k, show side) | Sided side k <- f (mk L ks1) (mk R ks2)] @?=
          sort [(k, show (if k `elem` ks1 then L else R)) | k <- model ks1 ks2]
      | ks1 <- subsets, ks2 <- subsets ]

------------------------------------------------------------------------
-- GHC #27507

-- See Note [Collision loops and the key] in Data.HashMap.Internal.
collisionLeaves :: TestTree
collisionLeaves = testGroup "Collision leaves are not thunks"
    [ testGroup "Strict"
        [ t "insert, key present" $ \v -> sInsert kA v ab
        , t "insert, key absent" $ \v -> sInsert kC v ab
        , t "insertWith, key present" $ \v -> sInsertWith kA v ab
        , t "insertWith, key absent" $ \v -> sInsertWith kC v ab
        , t "adjust" $ \v -> sAdjust v kA ab
        , t "update" $ \v -> sUpdate v kA ab
        , t "alter, key present" $ \v -> sAlter v kA ab
        , t "alter, key absent" $ \v -> sAlter v kC ab
        , t "alterF, key present" $ \v -> fromJust (sAlterF v kA ab)
        , t "alterF, key absent" $ \v -> fromJust (sAlterF v kC ab)
        , t "unionWith, leaf and collision" $ \v -> sUnionWith (HMS.singleton kA v) ab
        , t "unionWith, collision and leaf, key present" $ \v -> sUnionWith ab (HMS.singleton kA v)
        , t "unionWith, collision and leaf, key absent" $ \v -> sUnionWith ab (HMS.singleton kC v)
        , t "unionWith, two collisions" $ \v -> sUnionWith ab (HMS.fromList [(kA, v), (kC, v)])
        , t "differenceWith" $ \v -> sDifferenceWith ab (HMS.singleton kA v)
        , t "intersectionWith, two collisions" $ \v -> sIntersectionWith ab (HMS.fromList [(kA, v), (kB, v)])
        , t "fromList, key present" $ \v -> sFromList [(kA, 0), (kB, 0), (kA, v)]
        , t "fromList, key absent" $ \v -> sFromList [(kA, 0), (kB, 0), (kC, v)]
        , t "fromListWith, key present" $ \v -> sFromListWith [(kA, 0), (kB, 0), (kA, v)]
        , t "fromListWith, key absent" $ \v -> sFromListWith [(kA, 0), (kB, 0), (kC, v)]
        ]
    , testGroup "Lazy"
        [ t "insert, key present" $ \v -> lInsert kA v ab
        , t "insert, key absent" $ \v -> lInsert kC v ab
        , t "insertWith, key present" $ \v -> lInsertWith kA v ab
        , t "insertWith, key absent" $ \v -> lInsertWith kC v ab
        , t "adjust" $ \v -> lAdjust v kA ab
        , t "update" $ \v -> lUpdate v kA ab
        , t "alter, key present" $ \v -> lAlter v kA ab
        , t "alter, key absent" $ \v -> lAlter v kC ab
        , t "alterF, key present" $ \v -> fromJust (lAlterF v kA ab)
        , t "alterF, key absent" $ \v -> fromJust (lAlterF v kC ab)
        , t "unionWith, leaf and collision" $ \v -> lUnionWith (HML.singleton kA v) ab
        , t "unionWith, collision and leaf, key present" $ \v -> lUnionWith ab (HML.singleton kA v)
        , t "unionWith, collision and leaf, key absent" $ \v -> lUnionWith ab (HML.singleton kC v)
        , t "unionWith, two collisions" $ \v -> lUnionWith ab (HML.fromList [(kA, v), (kC, v)])
        , t "differenceWith" $ \v -> lDifferenceWith ab (HML.singleton kA v)
        , t "intersectionWith, two collisions" $ \v -> lIntersectionWith ab (HML.fromList [(kA, v), (kB, v)])
        , t "fromList, key present" $ \v -> lFromList [(kA, 0), (kB, 0), (kA, v)]
        , t "fromList, key absent" $ \v -> lFromList [(kA, 0), (kB, 0), (kC, v)]
        , t "fromListWith, key present" $ \v -> lFromListWith [(kA, 0), (kB, 0), (kA, v)]
        , t "fromListWith, key absent" $ \v -> lFromListWith [(kA, 0), (kB, 0), (kC, v)]
        ]
    ]
  where
    (kA, kB, kC, _) = collisionAtHash 0
    ab = HMS.fromList [(kA, 0), (kB, 0)]

    t :: String -> (Int -> HMS.HashMap Key Int) -> TestTree
    t name f = testCase name $ do
      v <- randomIO
      -- Only to WHNF: reading the leaves would evaluate a thunk.
      m <- evaluate (f v)
      case m of
        HMI.Collision _ ary -> do
          let leaves = coerce (A.toList ary) :: [OnlyCheckWhnf (HMI.Leaf Key Int)]
          mThunkInfo <- noThunksInValues mempty leaves
          assert $ isNothing mThunkInfo
        _ -> assertFailure "Expected a Collision"

-- The wrappers below are NOINLINE and overloaded in the key type, so that
-- the operations are not specialized to 'Key', which can hide the thunk.

sInsert, lInsert :: Hashable k => k -> Int -> HMS.HashMap k Int -> HMS.HashMap k Int
sInsert = HMS.insert
lInsert = HML.insert
{-# NOINLINE sInsert #-}
{-# NOINLINE lInsert #-}

sInsertWith, lInsertWith :: Hashable k => k -> Int -> HMS.HashMap k Int -> HMS.HashMap k Int
sInsertWith = HMS.insertWith (+)
lInsertWith = HML.insertWith (+)
{-# NOINLINE sInsertWith #-}
{-# NOINLINE lInsertWith #-}

sAdjust, lAdjust :: Hashable k => Int -> k -> HMS.HashMap k Int -> HMS.HashMap k Int
sAdjust v = HMS.adjust (+ v)
lAdjust v = HML.adjust (+ v)
{-# NOINLINE sAdjust #-}
{-# NOINLINE lAdjust #-}

sUpdate, lUpdate :: Hashable k => Int -> k -> HMS.HashMap k Int -> HMS.HashMap k Int
sUpdate v = HMS.update (Just . (+ v))
lUpdate v = HML.update (Just . (+ v))
{-# NOINLINE sUpdate #-}
{-# NOINLINE lUpdate #-}

sAlter, lAlter :: Hashable k => Int -> k -> HMS.HashMap k Int -> HMS.HashMap k Int
sAlter v = HMS.alter (const (Just v))
lAlter v = HML.alter (const (Just v))
{-# NOINLINE sAlter #-}
{-# NOINLINE lAlter #-}

-- In 'Maybe', none of the alterF rewrite rules apply.
sAlterF, lAlterF
  :: Hashable k => Int -> k -> HMS.HashMap k Int -> Maybe (HMS.HashMap k Int)
sAlterF v = HMS.alterF (const (Just (Just v)))
lAlterF v = HML.alterF (const (Just (Just v)))
{-# NOINLINE sAlterF #-}
{-# NOINLINE lAlterF #-}

sUnionWith, lUnionWith
  :: Hashable k => HMS.HashMap k Int -> HMS.HashMap k Int -> HMS.HashMap k Int
sUnionWith = HMS.unionWith (+)
lUnionWith = HML.unionWith (+)
{-# NOINLINE sUnionWith #-}
{-# NOINLINE lUnionWith #-}

sDifferenceWith, lDifferenceWith
  :: Hashable k => HMS.HashMap k Int -> HMS.HashMap k Int -> HMS.HashMap k Int
sDifferenceWith = HMS.differenceWith (\x y -> Just (x + y))
lDifferenceWith = HML.differenceWith (\x y -> Just (x + y))
{-# NOINLINE sDifferenceWith #-}
{-# NOINLINE lDifferenceWith #-}

sIntersectionWith, lIntersectionWith
  :: Hashable k => HMS.HashMap k Int -> HMS.HashMap k Int -> HMS.HashMap k Int
sIntersectionWith = HMS.intersectionWith (+)
lIntersectionWith = HML.intersectionWith (+)
{-# NOINLINE sIntersectionWith #-}
{-# NOINLINE lIntersectionWith #-}

sFromList, lFromList :: Hashable k => [(k, Int)] -> HMS.HashMap k Int
sFromList = HMS.fromList
lFromList = HML.fromList
{-# NOINLINE sFromList #-}
{-# NOINLINE lFromList #-}

sFromListWith, lFromListWith :: Hashable k => [(k, Int)] -> HMS.HashMap k Int
sFromListWith = HMS.fromListWith (+)
lFromListWith = HML.fromListWith (+)
{-# NOINLINE sFromListWith #-}
{-# NOINLINE lFromListWith #-}

------------------------------------------------------------------------
-- Issue #612

issue612 :: TestTree
issue612 = testGroup "issue612"
    [ testCase "BitmapIndexed" $ do
        s <- evaluate $ HMS.keysSet $ mapWithKeys $ kA : kB : take 3 keys
        case HS.toMap s of
          t@HMI.BitmapIndexed{} -> assertNoThunks t
          _                     -> assertFailure "Expected a BitmapIndexed"
    , testCase "Full" $ do
        s <- evaluate $ HMS.keysSet $ mapWithKeys $ kA : kB : take 100 keys
        case HS.toMap s of
          t@HMI.Full{} -> assertNoThunks t
          _            -> assertFailure "Expected a Full"
    ]
  where
    (kA, kB, k0, _) = collisionAtHash 0
    keys = iterate incKey (incKey k0)

    mapWithKeys :: [Key] -> HMS.HashMap Key Int
    mapWithKeys ks = HMS.fromList (zip ks [0..])

    assertNoThunks :: HMI.HashMap Key () -> Assertion
    assertNoThunks t = case t of
      HMI.Empty               -> pure ()
      HMI.Leaf _ (HMI.L _ v)  -> assertWhnf [v]
      HMI.BitmapIndexed _ ary -> assertNoThunksInChildren (A.toList ary)
      HMI.Full ary            -> assertNoThunksInChildren (A.toList ary)
      HMI.Collision _ ary     -> do
        assertWhnf (A.toList ary)
        assertWhnf [v | HMI.L _ v <- A.toList ary]

    assertNoThunksInChildren ts = do
      -- Before recursing, which evaluates the children.
      assertWhnf ts
      mapM_ assertNoThunks ts

    assertWhnf :: forall a. Typeable a => [a] -> Assertion
    assertWhnf xs = do
      mThunkInfo <- noThunksInValues mempty (coerce xs :: [OnlyCheckWhnf a])
      assert $ isNothing mThunkInfo

------------------------------------------------------------------------
-- Strict adjust without a change

-- | The strict 'HMS.adjust' returns the original map if the key is absent or
-- the value stays the same.
adjustUnchanged :: TestTree
adjustUnchanged = testGroup "Strict adjust returns the original map"
    [ testGroup name
        [ t "Empty, key absent" kA []
        , t "Leaf, key present" kA [kA]
        , t "Leaf, key absent" kA [k1]
        , t "Leaf, key absent, same hash" kA [kB]
        , t "Collision, key present" kA [kA, kB]
        , t "Collision, key absent" kA [kB, kC]
        , t "BitmapIndexed, key present" kA [kA, k1]
        , t "BitmapIndexed, key absent" kA [k1, incKey k1]
        , t "Full, key present" kA full
        , t "Full, key present in a Collision" kA (kB : full)
        ]
    | (name, f) <- [("adjust", sAdjustKeep), ("alterF", sAlterFKeep)]
    , let t :: String -> Key -> [Key] -> TestTree
          t caseName k ks = testCase caseName $ do
            m <- evaluate $ HMS.fromList (zip ks [0..])
            m' <- evaluate $ f k m
            assert $ HMI.ptrEq m m'
    ]
  where
    (kA, kB, kC, _) = collisionAtHash 0
    k1 = incKey kA
    full = take 32 (iterate incKey kA)

-- Polymorphic, so that GHC can't unbox and rebox the value.
keep :: a -> a
keep x = x
{-# NOINLINE keep #-}

sAdjustKeep :: Key -> HMS.HashMap Key Int -> HMS.HashMap Key Int
sAdjustKeep = HMS.adjust keep
{-# NOINLINE sAdjustKeep #-}

-- The shape of the function makes the "alterFadjust" rule fire.
sAlterFKeep :: Key -> HMS.HashMap Key Int -> HMS.HashMap Key Int
sAlterFKeep k m = runIdentity $ HMS.alterF (Identity . fmap keep) k m
{-# NOINLINE sAlterFKeep #-}

------------------------------------------------------------------------
-- * Test list

tests :: TestTree
tests = testGroup "Regression tests"
    [
      testCase "issue32" issue32
    , testCase "issue39a" issue39
    , testProperty "issue39b" propEqAfterDelete
    , testCase "issue254 lazy" issue254Lazy
    , testCase "issue254 strict" issue254Strict
    , testGroup "issue379"
          [ testCase "Lazy.unionWith" issue379LazyUnionWith
          , testCase "union" issue379Union
          , testCase "Strict.unionWith" issue379StrictUnionWith
          , testCase "Strict.unionWithKey" issue379StrictUnionWithKey
          , testCase "Strict.unionWith, collision and leaf" issue379StrictUnionWithCollisionLeaf
          ]
    , testGroup "issue381"
          [ testCase "mapMaybe" issue381mapMaybe
          , testCase "mapMaybeWithKey" issue381mapMaybeWithKey
          ]
    , testCase "issue382" issue382
    , testCase "issue383" issue383
    , testCase "issue420" issue420
    , issue491
    , issue599
    , testCase "issue601" issue601
    , issue613
    , collisionLeaves
    , issue612
    , adjustUnchanged
    ]

{-# OPTIONS_GHC -fno-warn-orphans #-} -- because of Arbitrary (HashMap k v)

module Strictness (tests) where

import Control.Arrow                (second)
import Control.Exception            (SomeException, try)
import Control.Monad                (guard)
import Control.Monad.ST             (runST, stToIO)
import Control.Monad.ST.Unsafe      (unsafeIOToST)
import Data.Either                  (isLeft)
import Data.Foldable                (Foldable (..))
import Data.Hashable                (Hashable)
import Data.HashMap.Strict          (HashMap)
import Data.IORef                   (modifyIORef, modifyIORef', newIORef,
                                     readIORef)
import Data.Maybe                   (fromMaybe, isJust)
import Data.STRef                   (modifySTRef', newSTRef, readSTRef)
import Test.ChasingBottoms.IsBottom
import Test.QuickCheck              (Arbitrary (..), Property, ioProperty,
                                     (.&&.), (===))
import Test.QuickCheck.Function
import Test.QuickCheck.Poly         (A)
import Test.Tasty                   (TestTree, testGroup)
import Test.Tasty.QuickCheck        (testProperty)
import Text.Show.Functions          ()
import Util.Key                     (Key)

import Prelude hiding (Foldable (..))

import qualified Data.HashMap.Internal.Strict as HMI
import qualified Data.HashMap.Strict          as HM

instance (Hashable k, Arbitrary k, Arbitrary v) => Arbitrary (HashMap k v) where
  arbitrary = HM.fromList <$> arbitrary
  shrink = fmap HM.fromList . shrink . HM.toList

------------------------------------------------------------------------
-- * Properties

------------------------------------------------------------------------
-- ** Strict module

pSingletonKeyStrict :: Int -> Bool
pSingletonKeyStrict v = isBottom $ HM.singleton (bottom :: Key) v

pSingletonValueStrict :: Key -> Bool
pSingletonValueStrict k = isBottom $ HM.singleton k (bottom :: Int)

pLookupDefaultKeyStrict :: Int -> HashMap Key Int -> Bool
pLookupDefaultKeyStrict def m = isBottom $ HM.lookupDefault def bottom m

pFindWithDefaultKeyStrict :: Int -> HashMap Key Int -> Bool
pFindWithDefaultKeyStrict def m = isBottom $ HM.findWithDefault def bottom m

pAdjustKeyStrict :: (Int -> Int) -> HashMap Key Int -> Bool
pAdjustKeyStrict f m = isBottom $ HM.adjust f bottom m

pAdjustValueStrict :: Key -> HashMap Key Int -> Bool
pAdjustValueStrict k m
    | k `HM.member` m = isBottom $ HM.adjust (const bottom) k m
    | otherwise       = case HM.keys m of
        []     -> True
        (k':_) -> isBottom $ HM.adjust (const bottom) k' m

pInsertKeyStrict :: Int -> HashMap Key Int -> Bool
pInsertKeyStrict v m = isBottom $ HM.insert bottom v m

pInsertValueStrict :: Key -> HashMap Key Int -> Bool
pInsertValueStrict k m = isBottom $ HM.insert k bottom m

pInsertWithKeyStrict :: (Int -> Int -> Int) -> Int -> HashMap Key Int -> Bool
pInsertWithKeyStrict f v m = isBottom $ HM.insertWith f bottom v m

pInsertWithValueStrict :: (Int -> Int -> Int) -> Key -> Int -> HashMap Key Int
                       -> Bool
pInsertWithValueStrict f k v m
    | HM.member k m = isBottom $ HM.insertWith (const2 bottom) k v m
    | otherwise     = isBottom $ HM.insertWith f k bottom m

pFromListKeyStrict :: Bool
pFromListKeyStrict = isBottom $ HM.fromList [(undefined :: Key, 1 :: Int)]

pFromListValueStrict :: Key -> Bool
pFromListValueStrict k = isBottom $ HM.fromList [(k, undefined)]

pFromListWithKeyStrict :: (Int -> Int -> Int) -> Bool
pFromListWithKeyStrict f =
    isBottom $ HM.fromListWith f [(undefined :: Key, 1 :: Int)]

-- The strictness properties of 'fromListWith' are not entirely
-- trivial.
-- fromListWith f kvs is strict in the first value seen for each
-- key, but potentially lazy in the rest: the combining function
-- could be lazy in the "new" value. fromListWith must, however,
-- be strict in whatever value is actually inserted into the map.
-- Getting all these properties specified efficiently seems tricky.
-- Since it's not hard, we verify that the converted HashMap has
-- no unforced values. Rather than trying to go into detail for the
-- rest, this test compares the strictness behavior of fromListWith
-- to that of insertWith. The latter should be easier to specify
-- and (if we choose to do so) test thoroughly.
--
-- We'll fake up a representation of things that are possibly
-- bottom by using Nothing to represent bottom. The combining
-- (partial) function is represented by a "lazy total" function
-- Maybe a -> Maybe a -> Maybe a, along with a function determining
-- whether the result should be non-bottom, Maybe a -> Maybe a -> Bool,
-- indicating how the combining function should behave if neither
-- argument, just the first argument, just the second argument,
-- or both arguments are bottom. It would be quite tempting to
-- just use Maybe A -> Maybe A -> Maybe A, but that would not
-- necessarily be continuous.
pFromListWithValueResultStrict :: [(Key, Maybe A)]
                               -> Fun (Maybe A, Maybe A) A
                               -> Fun (Maybe A, Maybe A) Bool
                               -> Property
pFromListWithValueResultStrict lst comb_lazy calc_good_raw
         = all (all isJust) recovered .&&. (recovered === recover (fmap recover fake_map))
  where
    recovered :: Maybe (HashMap Key (Maybe A))
    recovered = recover (fmap recover real_map)
    -- What we get out of the conversion using insertWith
    fake_map = foldl' (\m (k,v) -> HM.insertWith real_comb k v m) HM.empty real_list

    -- A continuous version of calc_good_raw
    calc_good Nothing Nothing = cgr Nothing Nothing
    calc_good Nothing y@(Just _) = cgr Nothing Nothing || cgr Nothing y
    calc_good x@(Just _) Nothing = cgr Nothing Nothing || cgr x Nothing
    calc_good x y = cgr Nothing Nothing || cgr Nothing y || cgr x Nothing || cgr x y
    cgr = curry $ apply calc_good_raw

    -- The Maybe A -> Maybe A -> Maybe A that we're after, representing a
    -- potentially less total function than comb_lazy
    comb x y = apply comb_lazy (x, y) <$ guard (calc_good x y)

    -- What we get out of the conversion using fromListWith
    real_map = HM.fromListWith real_comb real_list

    -- A list that may have actual bottom values in it.
    real_list = map (second (fromMaybe bottom)) lst

    -- A genuinely partial function mirroring comb
    real_comb x y = fromMaybe bottom $ comb (recover x) (recover y)

    recover :: a -> Maybe a
    recover a = a <$ guard (not $ isBottom a)

pTraverseWithKeyValueStrict :: Key -> HashMap Key Int -> Bool
pTraverseWithKeyValueStrict k m =
    fmap isBottom (HM.traverseWithKey f (HM.insert k 0 m)) == Just True
  where
    f k' v = Just (if k' == k then bottom else v)

pTraverseWithKeyInSTValueStrict :: Key -> HashMap Key Int -> Bool
pTraverseWithKeyInSTValueStrict k m =
    isBottom $ runST $ HM.traverseWithKey f (HM.insert k 0 m)
  where
    f k' v = pure (if k' == k then bottom else v)

pTraverseWithKeyInIOValueStrict :: Key -> HashMap Key Int -> Property
pTraverseWithKeyInIOValueStrict k m =
    ioProperty $ isBottom <$> HM.traverseWithKey f (HM.insert k 0 m)
  where
    f k' v = pure (if k' == k then bottom else v)

-- Bottom results must not keep any action from running.
pTraverseWithKeyInSTRunsAllActions :: HashMap Key Int -> Property
pTraverseWithKeyInSTRunsAllActions m = ioProperty $ do
    ref <- stToIO (newSTRef (0 :: Int))
    _ <- stToIO $
      HM.traverseWithKey (\_ _ -> bottom <$ modifySTRef' ref (+ 1)) m
    n <- stToIO (readSTRef ref)
    pure (n === HM.size m)

pTraverseWithKeyInIORunsAllActions :: HashMap Key Int -> Property
pTraverseWithKeyInIORunsAllActions m = ioProperty $ do
    ref <- newIORef (0 :: Int)
    _ <- HM.traverseWithKey (\_ _ -> bottom <$ modifyIORef' ref (+ 1)) m
    n <- readIORef ref
    pure (n === HM.size m)

pTraverseWithKeySTValueStrict :: Key -> HashMap Key Int -> Bool
pTraverseWithKeySTValueStrict k m =
    isBottom $ runST $ HM.traverseWithKeyST f (HM.insert k 0 m)
  where
    f k' v = pure (if k' == k then bottom else v)

pTraverseWithKeyIOValueStrict :: Key -> HashMap Key Int -> Property
pTraverseWithKeyIOValueStrict k m = ioProperty $ do
    r <- try' $ HM.traverseWithKeyIO f (HM.insert k 0 m)
    pure (isLeft r)
  where
    f k' v = pure (if k' == k then bottom else v)

-- With only bottom results, no action must run after the first one.
pTraverseWithKeySTStopsAtBottom :: HashMap Key Int -> Property
pTraverseWithKeySTStopsAtBottom m = ioProperty $ do
    ref <- stToIO (newSTRef (0 :: Int))
    _ <- try' $ stToIO $
      HM.traverseWithKeyST (\_ _ -> bottom <$ modifySTRef' ref (+ 1)) m
    n <- stToIO (readSTRef ref)
    pure (n === min 1 (HM.size m))

pTraverseWithKeyIOStopsAtBottom :: HashMap Key Int -> Property
pTraverseWithKeyIOStopsAtBottom m = ioProperty $ do
    ref <- newIORef (0 :: Int)
    _ <- try' $
      HM.traverseWithKeyIO (\_ _ -> bottom <$ modifyIORef' ref (+ 1)) m
    n <- readIORef ref
    pure (n === min 1 (HM.size m))

-- The targets of the "traverseWithKey/ST" and "traverseWithKey/IO" rules are
-- tested by name, so that the tests don't depend on the rules firing.
type TraverseIO =
    (Key -> Int -> IO Int) -> HashMap Key Int -> IO (HashMap Key Int)

thenForceST :: TraverseIO
thenForceST f =
    stToIO . HMI.traverseWithKeyThenForceST (\k v -> unsafeIOToST (f k v))

pRuleTargetIsTraverseWithKey
  :: TraverseIO -> Fun (Key, Int) Int -> HashMap Key Int -> Property
pRuleTargetIsTraverseWithKey trav f m = ioProperty $ do
    ref <- newIORef []
    m' <- trav (\k v -> g k v <$ modifyIORef ref ((k, v) :)) m
    kvs <- readIORef ref
    pure $ (reverse kvs, m') === HM.traverseWithKey (\k v -> ([(k, v)], g k v)) m
  where
    g = applyFun2 f

pRuleTargetValueStrict :: TraverseIO -> Key -> HashMap Key Int -> Property
pRuleTargetValueStrict trav k m =
    ioProperty $ isBottom <$> trav f (HM.insert k 0 m)
  where
    f k' v = pure (if k' == k then bottom else v)

pRuleTargetRunsAllActions :: TraverseIO -> HashMap Key Int -> Property
pRuleTargetRunsAllActions trav m = ioProperty $ do
    ref <- newIORef (0 :: Int)
    _ <- trav (\_ _ -> bottom <$ modifyIORef' ref (+ 1)) m
    n <- readIORef ref
    pure (n === HM.size m)

try' :: IO (HashMap Key Int) -> IO (Either SomeException (HashMap Key Int))
try' = try

------------------------------------------------------------------------
-- * Test list

tests :: TestTree
tests = testGroup "Strictness"
    [
    -- Basic interface
      testGroup "HashMap.Strict"
      [ testProperty "singleton is key-strict" pSingletonKeyStrict
      , testProperty "singleton is value-strict" pSingletonValueStrict
      , testProperty "member is key-strict" $ keyStrict HM.member
      , testProperty "lookup is key-strict" $ keyStrict HM.lookup
      , testProperty "lookupDefault is key-strict" pLookupDefaultKeyStrict
      , testProperty "findWithDefault is key-strict" pFindWithDefaultKeyStrict
      , testProperty "! is key-strict" $ keyStrict (flip (HM.!))
      , testProperty "delete is key-strict" $ keyStrict HM.delete
      , testProperty "adjust is key-strict" pAdjustKeyStrict
      , testProperty "adjust is value-strict" pAdjustValueStrict
      , testProperty "insert is key-strict" pInsertKeyStrict
      , testProperty "insert is value-strict" pInsertValueStrict
      , testProperty "insertWith is key-strict" pInsertWithKeyStrict
      , testProperty "insertWith is value-strict" pInsertWithValueStrict
      , testProperty "fromList is key-strict" pFromListKeyStrict
      , testProperty "fromList is value-strict" pFromListValueStrict
      , testProperty "fromListWith is key-strict" pFromListWithKeyStrict
      , testProperty "fromListWith is value-strict" pFromListWithValueResultStrict
      , testProperty "traverseWithKey is value-strict" pTraverseWithKeyValueStrict
      , testProperty "traverseWithKey in ST is value-strict" pTraverseWithKeyInSTValueStrict
      , testProperty "traverseWithKey in IO is value-strict" pTraverseWithKeyInIOValueStrict
      , testProperty "traverseWithKey in ST runs all actions" pTraverseWithKeyInSTRunsAllActions
      , testProperty "traverseWithKey in IO runs all actions" pTraverseWithKeyInIORunsAllActions
      , testGroup "traverseWithKeyThenForceST"
        [ testProperty "traverseWithKey" $ pRuleTargetIsTraverseWithKey thenForceST
        , testProperty "value-strict" $ pRuleTargetValueStrict thenForceST
        , testProperty "runs all actions" $ pRuleTargetRunsAllActions thenForceST
        ]
      , testGroup "traverseWithKeyThenForceIO"
        [ testProperty "traverseWithKey" $
          pRuleTargetIsTraverseWithKey HMI.traverseWithKeyThenForceIO
        , testProperty "value-strict" $
          pRuleTargetValueStrict HMI.traverseWithKeyThenForceIO
        , testProperty "runs all actions" $
          pRuleTargetRunsAllActions HMI.traverseWithKeyThenForceIO
        ]
      , testProperty "traverseWithKeyST is value-strict" pTraverseWithKeySTValueStrict
      , testProperty "traverseWithKeyIO is value-strict" pTraverseWithKeyIOValueStrict
      , testProperty "traverseWithKeyST stops at a bottom result" pTraverseWithKeySTStopsAtBottom
      , testProperty "traverseWithKeyIO stops at a bottom result" pTraverseWithKeyIOStopsAtBottom
      ]
    ]

------------------------------------------------------------------------
-- * Utilities

keyStrict :: (Key -> HashMap Key Int -> a) -> HashMap Key Int -> Bool
keyStrict f m = isBottom $ f bottom m

const2 :: a -> b -> c -> a
const2 x _ _ = x

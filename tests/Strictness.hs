{-# OPTIONS_GHC -fno-warn-orphans #-} -- because of Arbitrary (HashMap k v)

module Strictness (tests) where

import Control.Arrow                (second)
import Control.Monad                (guard)
import Data.Foldable                (Foldable (..))
import Data.Functor.Const           (Const (..))
import Data.Functor.Identity        (Identity (..))
import Data.Hashable                (Hashable (..))
import Data.HashMap.Strict          (HashMap)
import Data.Maybe                   (fromMaybe, isJust)
import Test.ChasingBottoms.IsBottom
import Test.QuickCheck              (Arbitrary (..), Property, conjoin, (.&&.),
                                     (===))
import Test.QuickCheck.Function
import Test.QuickCheck.Poly         (A)
import Test.Tasty                   (TestTree, testGroup)
import Test.Tasty.HUnit             (assertBool, testCase)
import Test.Tasty.QuickCheck        (testProperty)
import Text.Show.Functions          ()
import Util.Key                     (Key)

import Prelude hiding (Foldable (..))

import qualified Data.HashMap.Lazy   as HML
import qualified Data.HashMap.Strict as HM
import qualified Data.HashSet        as HS

instance (Hashable k, Arbitrary k, Arbitrary v) => Arbitrary (HashMap k v) where
  arbitrary = HM.fromList <$> arbitrary
  shrink = fmap HM.fromList . shrink . HM.toList

------------------------------------------------------------------------
-- * Properties

------------------------------------------------------------------------
-- ** Strict module

pSingletonValueStrict :: Key -> Bool
pSingletonValueStrict k = isBottom $ HM.singleton k (bottom :: Int)

pAdjustValueStrict :: Key -> HashMap Key Int -> Bool
pAdjustValueStrict k m
    | k `HM.member` m = isBottom $ HM.adjust (const bottom) k m
    | otherwise       = case HM.keys m of
        []     -> True
        (k':_) -> isBottom $ HM.adjust (const bottom) k' m

pInsertValueStrict :: Key -> HashMap Key Int -> Bool
pInsertValueStrict k m = isBottom $ HM.insert k bottom m

pInsertWithValueStrict :: (Int -> Int -> Int) -> Key -> Int -> HashMap Key Int
                       -> Bool
pInsertWithValueStrict f k v m
    | HM.member k m = isBottom $ HM.insertWith (const2 bottom) k v m
    | otherwise     = isBottom $ HM.insertWith f k bottom m

pUpsertValueStrict :: Fun (Maybe Int) (Maybe Int) -> Key -> HashMap Key Int
                   -> Property
pUpsertValueStrict f0 k0 m = conjoin
    [ isBottom (HM.upsert f k m) === isBottom (HM.alter (Just . f) k m)
    | k <- k0 : take 1 (HM.keys m) ]
  where
    f = fromMaybe bottom . applyFun f0

pAlterFValueStrict :: Fun (Maybe Int) (Maybe (Maybe Int)) -> Key -> HashMap Key Int
                   -> Property
pAlterFValueStrict f0 k0 m = conjoin
    [ isBottom (runIdentity (HM.alterF (Identity . f) k m)) === isBottom (HM.alter f k m)
    | k <- k0 : take 1 (HM.keys m) ]
  where
    f = fmap (fromMaybe bottom) . applyFun f0

pFromListUpsertValueStrict :: Fun (A, Maybe Int) (Maybe Int) -> [(Key, A)]
                           -> Property
pFromListUpsertValueStrict f0 kvs =
    isBottom (HM.fromListUpsert f kvs) ===
    isBottom (foldl' (\m (k, x) -> HM.upsert (f x) k m) HM.empty kvs)
  where
    f x = fromMaybe bottom . applyFun2 f0 x

pFromListValueStrict :: Key -> Bool
pFromListValueStrict k = isBottom $ HM.fromList [(k, undefined)]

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

------------------------------------------------------------------------
-- ** Key-strictness

-- | 'hash' and '==' ignore their arguments, so only the function under test
-- can force the key. Hashing a 'Key' would force it.
data LazyKey = LazyKey

instance Eq LazyKey where
  _ == _ = True

instance Hashable LazyKey where
  hashWithSalt salt _ = salt

-- The values are @()@, so that inserting into the singleton map can take the
-- shortcut that returns the original map.
forcesKey :: String -> (LazyKey -> HashMap LazyKey () -> a) -> TestTree
forcesKey name f = testCase name $ do
  assertBool "empty map" $ isBottom $ f bottom HM.empty
  assertBool "singleton map" $ isBottom $ f bottom (HM.singleton LazyKey ())

keyStrictnessTests :: TestTree
keyStrictnessTests = testGroup "Key arguments are forced"
    [ testGroup "HashMap.Lazy and HashMap.Strict"
      [ forcesKey "member" HM.member
      , forcesKey "lookup" HM.lookup
      , forcesKey "!?" $ flip (HM.!?)
      , forcesKey "findWithDefault" $ HM.findWithDefault ()
      , forcesKey "!" $ flip (HM.!)
      , forcesKey "lookupKey" HM.lookupKey
      , forcesKey "delete" HM.delete
      ]
    , testGroup "HashMap.Lazy"
      [ forcesKey "insert" $ \k -> HML.insert k ()
      , forcesKey "insertWith" $ \k -> HML.insertWith const k ()
      , forcesKey "adjust" $ HML.adjust id
      , forcesKey "update" $ HML.update Just
      , forcesKey "upsert" $ HML.upsert (const ())
      , forcesKey "alter" $ HML.alter id
      , forcesKey "alterF, Const" $ HML.alterF (\_ -> Const ())
      , forcesKey "alterF, Maybe" $ HML.alterF (\_ -> Nothing)
      , forcesKey "fromList" $ \k m -> HML.fromList (HML.toList m ++ [(k, ())])
      , forcesKey "fromListUpsert" $ \k m ->
          HML.fromListUpsert (\_ _ -> ()) (HML.toList m ++ [(k, ())])
      ]
    , testGroup "HashMap.Strict"
      [ forcesKey "insert" $ \k -> HM.insert k ()
      , forcesKey "insertWith" $ \k -> HM.insertWith const k ()
      , forcesKey "adjust" $ HM.adjust id
      , forcesKey "update" $ HM.update Just
      , forcesKey "upsert" $ HM.upsert (const ())
      , forcesKey "alter" $ HM.alter id
      , forcesKey "alterF, Const" $ HM.alterF (\_ -> Const ())
      , forcesKey "alterF, Maybe" $ HM.alterF (\_ -> Nothing)
      , forcesKey "fromList" $ \k m -> HM.fromList (HM.toList m ++ [(k, ())])
      , forcesKey "fromListUpsert" $ \k m ->
          HM.fromListUpsert (\_ _ -> ()) (HM.toList m ++ [(k, ())])
      ]
    , testGroup "HashSet"
      [ forcesKey "lookupElement" $ \k -> HS.lookupElement k . HS.fromMap
      , forcesKey "insert" $ \k -> HS.insert k . HS.fromMap
      ]
    ]

------------------------------------------------------------------------
-- * Test list

tests :: TestTree
tests = testGroup "Strictness"
    [
    -- Basic interface
      testGroup "HashMap.Strict"
      [ testProperty "singleton is value-strict" pSingletonValueStrict
      , testProperty "adjust is value-strict" pAdjustValueStrict
      , testProperty "insert is value-strict" pInsertValueStrict
      , testProperty "insertWith is value-strict" pInsertWithValueStrict
      , testProperty "upsert is value-strict" pUpsertValueStrict
      , testProperty "alterF is value-strict" pAlterFValueStrict
      , testProperty "fromList is value-strict" pFromListValueStrict
      , testProperty "fromListWith is value-strict" pFromListWithValueResultStrict
      , testProperty "fromListUpsert is value-strict" pFromListUpsertValueStrict
      ]
    , keyStrictnessTests
    ]

------------------------------------------------------------------------
-- * Utilities

const2 :: a -> b -> c -> a
const2 x _ _ = x

module Properties.Array (tests) where

import Control.Monad.ST      (runST)
import Data.STRef            (modifySTRef, newSTRef, readSTRef)
import Test.QuickCheck       (Fun, Property, applyFun, (===))
import Test.QuickCheck.Poly  (A, B)
import Test.Tasty            (TestTree, testGroup)
import Test.Tasty.QuickCheck (testProperty)

import qualified Data.HashMap.Internal.Array as A

tests :: TestTree
tests = testGroup "Data.HashMap.Internal.Array"
    [ testProperty "traverseST" pTraverseST
    ]

-- | 'A.traverse' in the writer applicative: the arguments of the actions in
-- order, and the results.
model :: Fun A B -> [A] -> ([A], [B])
model f xs = A.toList <$> A.traverse (\x -> ([x], applyFun f x)) (fromList xs)

fromList :: [a] -> A.Array a
fromList xs = A.fromList (length xs) xs

pTraverseST :: Fun A B -> [A] -> Property
pTraverseST f xs = y === model f xs
  where
    y = runST $ do
      ref <- newSTRef []
      ary <- A.traverseST (\x -> applyFun f x <$ modifySTRef ref (x :)) (fromList xs)
      args <- readSTRef ref
      pure (reverse args, A.toList ary)

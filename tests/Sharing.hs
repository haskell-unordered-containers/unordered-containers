{-# LANGUAGE BangPatterns  #-}
{-# LANGUAGE CPP           #-}
{-# LANGUAGE MagicHash     #-}
{-# LANGUAGE UnboxedTuples #-}
-- SpecConstr runs only with -O2.
{-# OPTIONS_GHC -O2 #-}

-- | Tests that keys and nodes are stored as they are, not copied.
-- See Note [Hiding boxes from SpecConstr] in "Data.HashMap.Internal".
module Sharing (tests) where

import Test.Tasty (TestTree, testGroup)

-- Older GHCs haven't been checked. Before 9.4, worker/wrapper can copy keys, too.
#if __GLASGOW_HASKELL__ >= 910
import Control.Exception     (evaluate)
import Data.Functor.Identity (Identity (..))
import Data.Hashable         (Hashable)
import Data.HashMap.Internal (HashMap (..), Leaf (..), ptrEq)
import Test.Tasty.HUnit      (assertBool, testCase)
import Util.Key              (Key, collisionAtHash)

import qualified Data.HashMap.Internal.Array as A
import qualified Data.HashMap.Lazy           as HML
import qualified Data.HashMap.Strict         as HMS
import qualified Data.HashSet                as HS

tests :: TestTree
tests = testGroup "Sharing"
  [ testGroup "Keys aren't copied"
    [ testGroup "Int" $ keyTests id intOps
    , testGroup "(Int, Int)" $ keyTests (\i -> (i, i)) pairOps
    ]
  , testGroup "Nodes aren't copied"
    [ testGroup "specialised" $ nodeTests keyNodeOps
    , testGroup "not specialised" $ nodeTests polyNodeOps
    ]
  ]

------------------------------------------------------------------------
-- Keys

type KeyOp k = (String, k -> HashMap k Int -> HashMap k Int)

-- INLINE, so that the operations are specialised to the key type.
keyOps :: Hashable k => [KeyOp k]
keyOps =
  [ ("Lazy.insert", \k -> HML.insert k 1)
  , ("Lazy.insertWith", \k -> HML.insertWith (+) k 1)
  , ("Lazy.adjust", HML.adjust (+ 1))
  , ("Lazy.upsert", HML.upsert (maybe 1 (+ 1)))
  , ("Lazy.alterF", \k -> runIdentity . HML.alterF (Identity . Just . maybe 1 (+ 1)) k)
  , ("Lazy.fromList", \k m -> HML.fromList (HML.toList m ++ [(k, 1)]))
  , ("Lazy.fromListWith", \k m -> HML.fromListWith (+) (HML.toList m ++ [(k, 1)]))
  , ("Strict.insert", \k -> HMS.insert k 1)
  , ("Strict.insertWith", \k -> HMS.insertWith (+) k 1)
  , ("Strict.adjust", HMS.adjust (+ 1))
  , ("Strict.upsert", HMS.upsert (maybe 1 (+ 1)))
  , ("Strict.alterF", \k -> runIdentity . HMS.alterF (Identity . Just . maybe 1 (+ 1)) k)
  , ("Strict.fromList", \k m -> HMS.fromList (HMS.toList m ++ [(k, 1)]))
  , ("Strict.fromListWith", \k m -> HMS.fromListWith (+) (HMS.toList m ++ [(k, 1)]))
  , ("HashSet.insert", \k m -> 1 <$ HS.toMap (HS.insert k (HML.keysSet m)))
  , ("HashSet.fromList", \k m -> 1 <$ HS.toMap (HS.fromList (HML.keys m ++ [k])))
  ]
{-# INLINE keyOps #-}

intOps :: [KeyOp Int]
intOps = keyOps
{-# NOINLINE intOps #-}

pairOps :: [KeyOp (Int, Int)]
pairOps = keyOps
{-# NOINLINE pairOps #-}

keyTests :: Hashable k => (Int -> k) -> [KeyOp k] -> [TestTree]
keyTests mkKey ops =
  [ testCase (name ++ ", key " ++ desc) $ do
      m <- evaluate $ HMS.fromList [(mkKey i, i) | i <- [1000 .. 1099]]
      k <- evaluate $ mkKey i0
      r <- evaluate $ op k m
      let given = k : HMS.keys m
      assertBool "the result has a key that is neither the argument nor from the original map" $
        all (`isOneOf` given) (HMS.keys r)
  | (name, op) <- ops
  , (desc, i0) <- [("present", 1050), ("absent", 5000)]
  ]
{-# NOINLINE keyTests #-}

-- | Pointer equality with one of the elements
isOneOf :: a -> [a] -> Bool
isOneOf !x = any (\ !y -> ptrEq x y)

------------------------------------------------------------------------
-- Nodes

type NodeOp k = (String, HashMap k Int -> HashMap k Int -> HashMap k Int)

-- | Operations that return the first map if the maps have no common keys
differences :: Hashable k => [NodeOp k]
differences =
  [ ("difference", HML.difference)
  , ("Lazy.differenceWith", HML.differenceWith (\_ _ -> Nothing))
  , ("Strict.differenceWith", HMS.differenceWith (\_ _ -> Nothing))
  ]
{-# INLINE differences #-}

unions :: Eq k => [NodeOp k]
unions =
  [ ("union", HML.union)
  , ("Lazy.unionWith", HML.unionWith (+))
  , ("Strict.unionWith", HMS.unionWith (+))
  ]
{-# INLINE unions #-}

data NodeOps k = NodeOps [NodeOp k] [NodeOp k]

keyNodeOps :: NodeOps Key
keyNodeOps = NodeOps differences unions
{-# NOINLINE keyNodeOps #-}

polyNodeOps :: Hashable k => NodeOps k
polyNodeOps = NodeOps differences unions
{-# NOINLINE polyNodeOps #-}

nodeTests :: NodeOps Key -> [TestTree]
nodeTests (NodeOps diffs uns) =
  [ testCase (name ++ ", collision vs. " ++ desc) $ do
      a <- evaluate $ HMS.fromList $ (k1, 1) : (k2, 2) : rest
      b <- evaluate $ HMS.fromList [(k, 0) | k <- ks]
      r <- evaluate $ op a b
      assertBool "the original map isn't returned" $ ptrEq a r
  | (name, op) <- diffs
  , (desc, ks) <- others
  , rest <- [[], [(key 1, 3)]]
  ] ++
  [ testCase (name ++ ", " ++ desc) $ do
      a <- evaluate $ HMS.fromList [(key i, i) | i <- [0, 3 .. 3000]]
      b <- evaluate $ HMS.fromList [(k, i) | i <- [1, 31 .. 3000], k <- keysAt i]
      let (x, y) = if flipped then (b, a) else (a, b)
      r <- evaluate $ op x y
      assertBool "the result has a leaf or collision node that is in neither map" $
        all (`isOneOf` (bottomNodes a ++ bottomNodes b)) (bottomNodes r)
  | (name, op) <- uns
  , (size, flipped) <- [("large vs. small", False), ("small vs. large", True)]
  , (kind, keysAt) <- [("leaves", \i -> [key i]), ("collisions", \i -> [key i, key' i])]
  , let desc = size ++ ", " ++ kind
  ]
  where
    h = 0
    (k1, k2, _, _) = collisionAtHash h
    key i = case collisionAtHash i of (k, _, _, _) -> k
    key' i = case collisionAtHash i of (_, k, _, _) -> k
    -- Hashes that agree with h in the first 5 bits, but not in all
    others =
      [ ("leaf", [key (h + 32)])
      , ("collision", [key (h + 32), key' (h + 32)])
      , ("branch without its hash bits", [key (h + 32), key (h + 64)])
      , ("branch with its hash bits", [key (h + 32), key (h + 1024)])
      , ("full node", key (h + 1024) : [key (h + 32 * i) | i <- [1 .. 31]])
      ]

-- | The 'Leaf' and 'Collision' nodes
bottomNodes :: HashMap k v -> [HashMap k v]
bottomNodes t = case t of
  Empty             -> []
  Leaf _ (L _ _)    -> [t]
  Collision _ _     -> [t]
  BitmapIndexed _ a -> concatMap bottomNodes (A.toList a)
  Full a            -> concatMap bottomNodes (A.toList a)
#else
tests :: TestTree
tests = testGroup "Sharing" []
#endif

{-# LANGUAGE InstanceSigs #-}

module Main where

import Data.Char (toLower)

---------------------------------------------------------
-- HC18T1: mapToLower Function with fmap
---------------------------------------------------------
mapToLower :: [Char] -> [Char]
mapToLower = fmap toLower

---------------------------------------------------------
-- HC18T2: Functor Instance for Tree
---------------------------------------------------------
data Tree a = Empty | Node a (Tree a) (Tree a) deriving (Show, Eq)

instance Functor Tree where
    fmap _ Empty = Empty
    fmap f (Node x l r) = Node (f x) (fmap f l) (fmap f r)

---------------------------------------------------------
-- HC18T3: incrementTreeValues Function
---------------------------------------------------------
incrementTreeValues :: Num a => Tree a -> Tree a
incrementTreeValues = fmap (+1)

---------------------------------------------------------
-- HC18T4: mapToBits Function
---------------------------------------------------------
mapToBits :: [Bool] -> [Char]
mapToBits = fmap (\b -> if b then '1' else '0')

---------------------------------------------------------
-- HC18T5: Functor Instance for Either
---------------------------------------------------------
instance Functor (Either e) where
    fmap _ (Left x) = Left x
    fmap f (Right y) = Right (f y)

---------------------------------------------------------
-- HC18T6: applyToMaybe Function
---------------------------------------------------------
applyToMaybe :: (a -> b) -> Maybe a -> Maybe b
applyToMaybe = fmap

---------------------------------------------------------
-- HC18T7: fmapTuple Function
---------------------------------------------------------
fmapTuple :: (b -> c) -> (a, b) -> (a, c)
fmapTuple = fmap

---------------------------------------------------------
-- HC18T8: identityLawCheck Function
---------------------------------------------------------
identityLawCheck :: Functor f => f a -> Bool
identityLawCheck x = fmap id x == x

---------------------------------------------------------
-- HC18T9: compositionLawCheck Function
---------------------------------------------------------
compositionLawCheck :: Functor f => (b -> c) -> (a -> b) -> f a -> Bool
compositionLawCheck f g x = fmap (f . g) x == (fmap f . fmap g) x

---------------------------------------------------------
-- HC18T10: nestedFmap Function
---------------------------------------------------------
nestedFmap :: (a -> b) -> [[a]] -> [[b]]
nestedFmap f = fmap (fmap f)

---------------------------------------------------------
-- MAIN FUNCTION: Demonstrates all HC18 Tasks
---------------------------------------------------------
main :: IO ()
main = do
    putStrLn "--- HC18T1: mapToLower ---"
    print $ mapToLower "HeLLo WoRLd"

    putStrLn "\n--- HC18T2 & HC18T3: Tree Functor and incrementTreeValues ---"
    let tree = Node 1 (Node 2 Empty Empty) (Node 3 Empty Empty)
    print $ fmap (*2) tree
    print $ incrementTreeValues tree

    putStrLn "\n--- HC18T4: mapToBits ---"
    print $ mapToBits [True, False, True, False]

    putStrLn "\n--- HC18T5: Functor Either ---"
    print $ fmap (+10) (Right 5 :: Either String Int)
    print $ fmap (+10) (Left "error" :: Either String Int)

    putStrLn "\n--- HC18T6: applyToMaybe ---"
    print $ applyToMaybe (+3) (Just 7)
    print $ applyToMaybe (+3) Nothing

    putStrLn "\n--- HC18T7: fmapTuple ---"
    print $ fmapTuple (*2) ("ignored", 10)

    putStrLn "\n--- HC18T8: identityLawCheck ---"
    print $ identityLawCheck [1,2,3]
    print $ identityLawCheck (Just 5)

    putStrLn "\n--- HC18T9: compositionLawCheck ---"
    print $ compositionLawCheck (*2) (+3) [1,2,3]
    print $ compositionLawCheck (*2) (+3) (Just 5)

    putStrLn "\n--- HC18T10: nestedFmap ---"
    print $ nestedFmap (+1) [[1,2],[3,4]]

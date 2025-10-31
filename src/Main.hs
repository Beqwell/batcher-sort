module Main (main) where

import GHC.Conc (setNumCapabilities, getNumCapabilities)
import System.IO (hFlush, stdout)
import Text.Read (readMaybe)
import Control.DeepSeq (NFData, force)
import Control.Parallel.Strategies (rpar, rseq, runEval)

-- parse "3 1 4" -> [3,1,4]
parseIntList :: String -> [Int]
parseIntList s = map read $ words s

-- ===== Batcher odd-even mergesort =====
oddEvenMerge :: Ord a => [a] -> [a] -> [a]
oddEvenMerge xs ys =
  let evens = merge (every2 xs) (every2 ys)       -- merge evens
      odds  = merge (every2 (drop 1 xs)) (every2 (drop 1 ys)) -- merge odds
      inter = interleave evens odds               -- combine
  in adjSwap inter                                -- one swap pass
  where
    merge [] bs = bs
    merge as [] = as
    merge (a:as) (b:bs)
      | a <= b    = a : merge as (b:bs)
      | otherwise = b : merge (a:as) bs

    every2 :: [a] -> [a]
    every2 zs = [x | (x,i) <- zip zs ([0..] :: [Int]), even i]

    interleave :: [a] -> [a] -> [a]
    interleave (e:es) (o:os) = e : o : interleave es os
    interleave es []         = es
    interleave [] os         = os

    adjSwap :: Ord a => [a] -> [a]
    adjSwap []       = []
    adjSwap [x]      = [x]
    adjSwap (x:rest) = x : pairSwap rest
      where
        pairSwap (a:b:rs)
          | a <= b    = a : b : pairSwap rs
          | otherwise = b : a : pairSwap rs
        pairSwap rs = rs

-- sequential version
oesort :: Ord a => [a] -> [a]
oesort []  = []
oesort [x] = [x]
oesort xs  =
  let (as, bs) = split xs
      sa = oesort as
      sb = oesort bs
  in oddEvenMerge sa sb
  where
    split :: [a] -> ([a], [a])
    split =
      foldr
        (\(i, v) (l,r) -> if even (i :: Int) then (v:l, r) else (l, v:r))
        ([],[])
      . zip ([0..] :: [Int])

-- parallel version
parOESort :: (NFData a, Ord a) => Int -> [a] -> [a]
parOESort _ []  = []
parOESort _ [x] = [x]
parOESort depth xs
  | depth <= 0 = oesort xs
  | otherwise  =
      let (as, bs) = split xs
      in runEval $ do
           a <- rpar (force (parOESort (depth-1) as))
           b <- rpar (force (parOESort (depth-1) bs))
           rseq a
           rseq b
           pure (oddEvenMerge a b)
  where
    split :: [a] -> ([a], [a])
    split =
      foldr
        (\(i, v) (l,r) -> if even (i :: Int) then (v:l, r) else (l, v:r))
        ([],[])
      . zip ([0..] :: [Int])

-- compute recursion depth from k
depthFromK :: Int -> Int
depthFromK k
  | k <= 1    = 0
  | otherwise = floor (logBase 2 (fromIntegral k :: Double))

-- convert list to string
showListInline :: Show a => [a] -> String
showListInline = unwords . map show

main :: IO ()
main = do
  putStrLn "Enter number of threads k:"
  putStr "> "
  hFlush stdout
  mk <- readMaybe <$> getLine
  k <- case mk of
         Just v | v >= 1 -> pure v
         _               -> do
           putStrLn "Invalid k, using k=1."
           pure 1

  content <- readFile "input.txt"
  let arr = parseIntList content

  setNumCapabilities k
  caps <- getNumCapabilities
  putStrLn $ "Capabilities set to: " ++ show caps

  let d   = depthFromK caps
      res = parOESort d arr

  writeFile "output.txt" (showListInline res)
  putStrLn "Result in output.txt"

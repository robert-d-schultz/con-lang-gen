module Main where

import ClassyPrelude

import Data.Random
import System.Random (setStdGen, mkStdGen)
import System.Random.Stateful (globalStdGen)
import System.Directory

import LoadStuff

import Data.Language

import Gen.LanguageTree

import Out.Language

import Latex.Language

main :: IO ()
main = do
  -- Seed
  input <- putStr "Enter seed: " *> getLine
  let seed = hashWithSalt 1 input
  setStdGen $ mkStdGen seed

  idata <- loadInputData
  mData <- loadMeaningData
  tree <- newSample $ makeLanguageTree idata mData
  let name = getName $ getLanguage tree
  exist <- doesDirectoryExist $ "out/" ++ unpack name ++ " language family"

  if exist then putStrLn "Language family already generated" *> main else
    writeLanguageTree seed tree *> writeLatex tree

-- Sample an RVar from the (seeded) global StdGen
newSample :: RVar a -> IO a
newSample i = runRVar i globalStdGen

module Main where

import Test.Tasty.QuickCheck
import qualified IParse
import Test.Tasty

main :: IO ()
main = defaultMain tests

tests :: TestTree
tests = IParse.tests

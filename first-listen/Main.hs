module Main (main) where

import FirstListen (firstListen)
import System.Environment (getArgs)
import System.Exit (die)

main :: IO ()
main = getArgs >>= firstListen >>= either die putStr

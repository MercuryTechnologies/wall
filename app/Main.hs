module Main (main) where

import Data.IORef (newIORef)

import Wall (wallMain)
import Wall.Fixture (emptyWorld, exampleBricks)

main :: IO ()
main = newIORef emptyWorld >>= wallMain . exampleBricks

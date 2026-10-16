module Main (main) where

import Data.IORef (newIORef)

import Wall (wallMain)
import Wall.Fixture (emptyWorld, exampleBricks, fixtureCapabilities)

main :: IO ()
main = wallMain exampleBricks (\use -> newIORef emptyWorld >>= use . fixtureCapabilities)

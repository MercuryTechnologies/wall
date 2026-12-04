module Main (main) where

import Data.IORef (newIORef)

import Wall (wallMain)
import Wall.Fixture (demoRegistry, emptyWorld, worldBackend)

main :: IO ()
main = wallMain demoRegistry (\use -> newIORef emptyWorld >>= use . worldBackend)

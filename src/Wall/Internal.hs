{-# OPTIONS_HADDOCK hide #-}

module Wall.Internal (
  retagRegistry,
  combineRegistries,
  retagMasons,
  combineMasons,
) where

import Wall.Masons (Masons, SomeMason, masonEntries, mkMasons)
import Wall.Registry (Registry, mkRegistry, registryBricks)

retagRegistry :: Registry from -> Registry to
retagRegistry = mkRegistry . registryBricks

combineRegistries :: [Registry app] -> Registry app
combineRegistries = mkRegistry . concatMap registryBricks

retagMasons :: Masons from m -> Masons to m
retagMasons = mkMasons . masonEntries

combineMasons :: [Masons app m] -> Masons app m
combineMasons = mkMasons . concatMap masonEntries

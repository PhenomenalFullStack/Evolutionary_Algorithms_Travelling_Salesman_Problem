{-# LANGUAGE NoRebindableSyntax #-}
{-# OPTIONS_GHC -fno-warn-missing-import-lists #-}
{-# OPTIONS_GHC -w #-}
module PackageInfo_tsp_ea (
    name,
    version,
    synopsis,
    copyright,
    homepage,
  ) where

import Data.Version (Version(..))
import Prelude

name :: String
name = "tsp_ea"
version :: Version
version = Version [0,1,0,0] []

synopsis :: String
synopsis = "Evolutionary Algorithm for the Travelling Salesman Problem"
copyright :: String
copyright = ""
homepage :: String
homepage = ""

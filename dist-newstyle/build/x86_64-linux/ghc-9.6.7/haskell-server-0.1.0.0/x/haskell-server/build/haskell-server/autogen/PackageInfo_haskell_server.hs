{-# LANGUAGE NoRebindableSyntax #-}
{-# OPTIONS_GHC -fno-warn-missing-import-lists #-}
{-# OPTIONS_GHC -w #-}
module PackageInfo_haskell_server (
    name,
    version,
    synopsis,
    copyright,
    homepage,
  ) where

import Data.Version (Version(..))
import Prelude

name :: String
name = "haskell_server"
version :: Version
version = Version [0,1,0,0] []

synopsis :: String
synopsis = "Haskell Web Service"
copyright :: String
copyright = ""
homepage :: String
homepage = "https://wp.etech21.net/"

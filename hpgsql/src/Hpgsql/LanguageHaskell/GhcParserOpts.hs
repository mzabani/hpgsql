{-# LANGUAGE CPP #-}
{-# OPTIONS_GHC -Wno-missing-fields #-}

module Hpgsql.LanguageHaskell.GhcParserOpts (fakeSettings) where

import GHC.Platform (genericPlatform)
import GHC.Settings
import GHC.Settings.Config (cProjectVersion)
import GHC.Utils.Fingerprint (fingerprint0)
#if MIN_VERSION_ghc_lib_parser(9,14,0)
import GHC.Data.FastString (fsLit)
import GHC.Unit.Types (UnitId (..))
#endif

-- | Fake GHC 'Settings' with only the fields the parser needs.
-- All other fields are left undefined; this is why we suppress
-- the missing-fields warning for this module only.
fakeSettings :: Settings
#if MIN_VERSION_ghc_lib_parser(9,14,0)
fakeSettings =
  Settings
    { sGhcNameVersion = GhcNameVersion "ghc" cProjectVersion,
      sFileSettings = FileSettings {},
      sTargetPlatform = genericPlatform,
      sPlatformMisc = PlatformMisc {},
      sUnitSettings = UnitSettings {unitSettings_baseUnitId = UnitId (fsLit "base")},
      sToolSettings = ToolSettings {toolSettings_opt_P_fingerprint = fingerprint0}
    }
#else
fakeSettings =
  Settings
    { sGhcNameVersion = GhcNameVersion "ghc" cProjectVersion,
      sFileSettings = FileSettings {},
      sTargetPlatform = genericPlatform,
      sPlatformMisc = PlatformMisc {},
      sToolSettings = ToolSettings {toolSettings_opt_P_fingerprint = fingerprint0}
    }
#endif

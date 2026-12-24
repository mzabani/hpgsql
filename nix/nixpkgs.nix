{   system ? builtins.currentSystem
  , threading ? builtins.getEnv "HPGSQL_THREADED"
}:
let
    disableThreaded = threading == "-threaded";
    ourOwnHaskellPkgsOverlay = final: prev:
      let
        sourceOverrides = prev.haskell.lib.compose.packageSourceOverrides {
          hpgsql = ../hpgsql;
          hpgsql-tests = ../hpgsql-tests;
          hpgsql-benchmarks = ../hpgsql-benchmarks;
          hpgsql-simple-compat = ../hpgsql-simple-compat;
          hpgsql-simple-compat-tests = ../hpgsql-simple-compat-tests;
        };
        dontCheckOverrides = hsSelf: hsSuper:
          let maybeDisableThreaded = if disableThreaded
                then final.haskell.lib.compose.disableCabalFlag "threaded"
                else drv: drv;
          in {
            # The pinned nixpkgs defaults to crypton 1.0.6, which still uses memory
            hpgsql = final.haskell.lib.compose.appendConfigureFlag "--ghc-options=-Werror" (final.haskell.lib.dontCheck (hsSuper.hpgsql.override { crypton = hsSelf.crypton_1_1_2; }));
            hpgsql-tests = final.haskell.lib.compose.appendConfigureFlag "--ghc-options=-Werror" (maybeDisableThreaded (final.haskell.lib.dontCheck hsSuper.hpgsql-tests));
            hpgsql-benchmarks = maybeDisableThreaded (final.haskell.lib.dontCheck hsSuper.hpgsql-benchmarks);
            hpgsql-simple-compat = final.haskell.lib.dontCheck hsSuper.hpgsql-simple-compat;
            hpgsql-simple-compat-tests = maybeDisableThreaded (final.haskell.lib.dontCheck hsSuper.hpgsql-simple-compat-tests);
          };
      in {
        haskell = prev.haskell // {
          packages = builtins.mapAttrs (ghcVer: hpkgs:
            # Some fields in haskell.packages.* have the `extend` method, others do not;
            # we assume having it means it's a Haskell package set
            let canExtend = (builtins.tryEval (hpkgs ? extend)).value or false;
            in if canExtend then
              hpkgs.extend (prev.lib.composeExtensions
                sourceOverrides
                dontCheckOverrides)
            else hpkgs
          ) prev.haskell.packages;
        };
      };

    notReallyBrokenPkgsOverlay = final: prev:
      {
        haskell = prev.haskell // {
          packages = builtins.mapAttrs (ghcVer: hpkgs:
            let canOverride = (builtins.tryEval (hpkgs ? override)).value or false;
            in if canOverride then
              hpkgs.override {
                overrides = hsSelf: hsSuper: {
                  streaming-postgresql-simple = final.haskell.lib.doJailbreak (final.haskell.lib.markUnbroken hsSuper.streaming-postgresql-simple);
                };
              }
            else hpkgs
          ) prev.haskell.packages;
        };
      };

    # Profiling overlays taken from https://ryantm.github.io/nixpkgs/languages-frameworks/haskell/,
    # with package exclude-list from myself after build errors
    profilingPkgExcludeList = [ "th-abstraction" "inspection-testing" "th-lift" "wherefrom-compat" "th-compat" "th-expand-syns" "th-orphans" "haskell-src-meta" ];
    ghcName = "ghc9103";
    enableProfiling = true;
    enableProfilingOverlays = [
      # The first overlay modifies the GHC derivation so that it does or does not
      # build profiling versions of the core libraries bundled with it. It is
      # recommended to only use such an overlay if you are enabling profiling on a
      # platform that doesn't by default, because compiling GHC from scratch is
      # quite expensive.
      (final: prev:
      let
        inherit (final) lib;
      in

      {
        haskell = lib.recursiveUpdate prev.haskell {
          compiler.${ghcName} = prev.haskell.compiler.${ghcName}.override {
            # Unfortunately, the GHC setting is named differently for historical reasons
            enableProfiledLibs = enableProfiling;
          };
        };
      })

      (final: prev:
      let
        inherit (final) lib;
        haskellLib = final.haskell.lib.compose;
      in

      {
        haskell = lib.recursiveUpdate prev.haskell {
          packages.${ghcName} = prev.haskell.packages.${ghcName}.override {
            overrides = hfinal: hprev: {
              mkDerivation = args: hprev.mkDerivation (args //
                (if builtins.elem args.pname profilingPkgExcludeList then {} else
                {
                # Since we are forcing our ideas upon mkDerivation, this change will
                # affect every package in the package set.
                enableLibraryProfiling = enableProfiling;

                # To actually use profiling on an executable, executable profiling
                # needs to be enabled for the executable you want to profile. You
                # can either do this globally or…
                enableExecutableProfiling = enableProfiling;
              }));

              # …only for the package that contains an executable you want to profile.
              # That saves on unnecessary rebuilds for packages that you only depend
              # on for their library, but also contain executables (e.g. pandoc).
              # my-executable = haskellLib.enableExecutableProfiling hprev.my-executable;

              # If you are disabling profiling to save on build time, but want to
              # retain the ability to substitute from the binary cache. Drop the
              # override for mkDerivation above and instead have an override like
              # this for the specific packages you are building locally and want
              # to make cheaper to build.
              # my-library = haskellLib.disableLibraryProfiling hprev.my-library;
            };
          };
        };
      })

      # Some packages fail to build tests or whatnot with profiling enabled
      # (final: prev: 
      #   {
      #    haskellPackages = prev.haskellPackages // {
      #     th-abstraction = final.haskell.lib.dontCheck (prev.haskellPackages.th-abstraction.overrideAttrs (_: {
      #       # Building the test target fails for whatever reason
      #       enableLibraryProfiling = false;

      #       # To actually use profiling on an executable, executable profiling
      #       # needs to be enabled for the executable you want to profile. You
      #       # can either do this globally or…
      #       enableExecutableProfiling = false;
      #     }));
      #   };
      # })
    ];
in
    import (fetchTarball {
      url = "https://github.com/NixOS/nixpkgs/archive/1390f0e44d0976f422bc82d5c64cab542d851a2c.tar.gz";
      sha256 = "sha256-VIWLSnafdIqm+9fBBamh6kgd040kwSB/r+PZ9TNlQQM=";
    }) {
      inherit system;
      overlays = [ notReallyBrokenPkgsOverlay ourOwnHaskellPkgsOverlay ]
        # ++ enableProfilingOverlays
        ;
    }

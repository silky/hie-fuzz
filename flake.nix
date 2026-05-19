{
  description = "Type-aware Haskell mutation via HIE + Hoogle + QuickCheck";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs = { self, nixpkgs, flake-utils }:
    let
      # GHC matrix hie-fuzz is built for. Each label gets a
      #   packages.hie-fuzz-<label>     binary linked against that GHC
      #   apps.hie-fuzz-<label>         `nix run`-able entrypoint
      #   checks.hie-fuzz-<label>-build derivation that ensures the
      #                                 library compiles under that GHC
      # The HIE format is GHC-major-version-specific; users running
      # hie-fuzz against a project compiled with GHC X.Y must invoke
      # the matching binary or see a `HieVersionMismatch` error.
      ghcVersions = {
        ghc96  = "ghc967";
        ghc98  = "ghc984";
        ghc910 = "ghc9103";
        ghc912 = "ghc9124";
      };

      ghcLabels = builtins.attrNames ghcVersions;

      # Label used by `packages.default`, `packages.hie-fuzz`, `apps.default`,
      # and the dev shell. Pick the most recent stable.
      defaultGhc = "ghc910";

      # Source filter: keep build caches / git metadata out of the store path
      # so unrelated edits in those dirs don't invalidate the package.
      src = nixpkgs.lib.cleanSourceWith {
        src = ./.;
        name = "hie-fuzz-source";
        filter = path: type:
          let base = baseNameOf (toString path); in
          !(builtins.elem base [
            ".git"
            ".direnv"
            ".hie"
            ".cache"
            "dist-newstyle"
            "result"
          ]) && !(nixpkgs.lib.hasPrefix "result-" base);
      };

      # Overlay: inject hie-fuzz into every supported haskell.packages.<v>
      # so downstream consumers can pick whichever GHC they're targeting.
      # `dontCheck` because the tasty suite shells out to bash and wants a
      # writable cabal env the nix sandbox doesn't provide; tests are still
      # exercisable inside `nix develop` via `cabal test`. `doJailbreak`
      # ignores upper bounds in hie-fuzz.cabal at build time so the matrix
      # exercises newer bundled libraries (e.g. containers-0.8 on 9.12)
      # without waiting for a bound-bump release cycle.
      overlay = final: prev:
        let
          extendOne = label:
            prev.haskell.packages.${ghcVersions.${label}}.extend
              (hfinal: hprev: {
                hie-fuzz =
                  prev.haskell.lib.compose.dontCheck
                    (prev.haskell.lib.compose.doJailbreak
                      (hfinal.callCabal2nix "hie-fuzz" src { }));
              });
          extended = builtins.listToAttrs
            (map
              (label: {
                name = ghcVersions.${label};
                value = extendOne label;
              })
              ghcLabels);
        in
        {
          haskell = prev.haskell // {
            packages = prev.haskell.packages // extended;
          };
        };
    in
    {
      overlays.default = overlay;
    } // flake-utils.lib.eachDefaultSystem (system:
      let
        pkgs = import nixpkgs {
          inherit system;
          overlays = [ overlay ];
        };

        hieFuzzRawFor = label: pkgs.haskell.packages.${ghcVersions.${label}}.hie-fuzz;
        hsPkgsDefault = pkgs.haskell.packages.${ghcVersions.${defaultGhc}};

        # Each per-version binary needs a matching `ghc` on PATH at
        # runtime because hie-fuzz shells out to `ghc -fwrite-ide-info`
        # for the HIE-producing compile. We *suffix* PATH (rather than
        # prefix) so any project-provided `ghc` from a surrounding
        # nix-dev-shell wins. That is critical for projects like Hydra
        # whose `nix develop` injects a wrapped `ghc` carrying the
        # whole transitive package-db set — overriding it with our
        # bare bundled `ghc` would make every `package-id` reference
        # in the project's `.ghc.environment` unresolvable.
        #
        # The bundled `ghc` is still there as a fallback so the
        # binary works from a plain shell, and `HieVersionMismatch`
        # still fires cleanly if the surrounding shell's `ghc` is the
        # wrong major version.
        hieFuzzFor = label:
          let
            raw = hieFuzzRawFor label;
            ghc = pkgs.haskell.packages.${ghcVersions.${label}}.ghc;
          in
          pkgs.runCommand "hie-fuzz-${label}" {
            inherit (raw) meta;
            nativeBuildInputs = [ pkgs.makeWrapper ];
          } ''
            mkdir -p $out/bin
            makeWrapper ${raw}/bin/hie-fuzz $out/bin/hie-fuzz \
              --suffix PATH : ${pkgs.lib.makeBinPath [ ghc ]}
          '';

        # Per-label outputs derived once from the ghcLabels list.
        perLabel = f: builtins.listToAttrs (map
          (label: { name = "hie-fuzz-${label}"; value = f label; })
          ghcLabels);
      in
      {
        packages = {
          default  = hieFuzzFor defaultGhc;
          hie-fuzz = hieFuzzFor defaultGhc;
        } // perLabel hieFuzzFor;

        # `nix run .#hie-fuzz` uses defaultGhc; `nix run .#hie-fuzz-ghc96 --`
        # invokes the 9.6.7-linked binary, etc. All wrappers prepend the
        # matching ghc to PATH so the shell-out compile in hie-fuzz uses
        # the same GHC its linked library expects.
        apps = {
          default  = self.apps.${system}.hie-fuzz;
          hie-fuzz = {
            type = "app";
            program = "${hieFuzzFor defaultGhc}/bin/hie-fuzz";
          };
        } // perLabel (label: {
          type = "app";
          program = "${hieFuzzFor label}/bin/hie-fuzz";
        });

        devShells.default = hsPkgsDefault.shellFor {
          packages = ps: [ ps.hie-fuzz ];
          withHoogle = false;
          nativeBuildInputs = [
            pkgs.cabal-install
            hsPkgsDefault.hoogle
            pkgs.zlib
            pkgs.zlib.dev
            pkgs.pkg-config
          ];
        };

        # `nix flake check` builds the library + executable on every
        # supported GHC. (Test execution still needs the dev shell because
        # of the sandbox / writable cabal env story noted above.)
        checks = perLabel hieFuzzFor;
      });
}

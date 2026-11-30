{
  inputs.nixpkgs.url = "github:NixOS/nixpkgs";
  inputs.flake-utils.url = "github:numtide/flake-utils";
  inputs.pre-commit-hooks.url = "github:cachix/pre-commit-hooks.nix";
  inputs.pre-commit-hooks.inputs.nixpkgs.follows = "nixpkgs";

  outputs =
    {
      self,
      nixpkgs,
      flake-utils,
      pre-commit-hooks,
    }:

    flake-utils.lib.eachSystem
      [
        "x86_64-linux"
        "aarch64-linux"
      ]
      (
        system:
        let
          pkgs = nixpkgs.legacyPackages.${system};
          hpkgs = pkgs.haskell.packages.ghc912;

          ## We change the way 'blst' is built so that it takes into
          ## account the current architecture of the processor. This
          ## is due to a bug where older processors (>= 10 years)
          ## would not be supported. This should not change anything
          ## on newer machines. This could be revised in the future.
          blst-portable = pkgs.blst.overrideAttrs (
            _: _: {
              buildPhase = ''
                runHook preBuild
                ./build.sh -shared -D__BLST_PORTABLE__ ${pkgs.lib.optionalString pkgs.stdenv.hostPlatform.isWindows "flavour=mingw64"}
                runHook postBuild
              '';
            }
          );

          pre-commit = pre-commit-hooks.lib.${system}.run {
            src = ./.;
            hooks = {
              nixfmt.enable = true;
              ormolu.enable = true;
              hlint.enable = true;
              hpack.enable = true;
            };
            tools = {
              ## This setting specifies which tools to use in the `pre-commit`
              ## hooks. Since we take our tools (`nixfmt`, `ormolu`, `hpack`) from
              ## `nixpkgs`, then we can simply make sure that
              ## `pre-commit-hooks.nix`'s `nixpkgs` input follows ours, so there
              ## is nothing to see here.
              ##
              ## NOTE: Configuring `hpack` here would have no effect. See
              ## https://github.com/cachix/pre-commit-hooks.nix/issues/255
              ## for more information.
            };
          };
        in
        rec {
          formatter = pkgs.nixfmt;

          devShells =
            let
              ## The minimal dependency set to build the project with `cabal`.
              buildInputs = [
                blst-portable
                pkgs.pkg-config
                pkgs.curl
                pkgs.glibcLocales
                pkgs.zlib
                pkgs.libsodium
                pkgs.secp256k1
                pkgs.lmdb
                pkgs.liburing
                hpkgs.ghc
                hpkgs.cabal-install
                pkgs.scriv
              ];

              ## Folders in which to find ".so" files
              LD_LIBRARY_PATH = pkgs.lib.strings.makeLibraryPath [
                pkgs.xz
                pkgs.zlib
                pkgs.lmdb
                pkgs.openssl_4_1
                pkgs.postgresql # For cardano-node-emulator
              ];

              LANG = "C.UTF-8";

              ## The `curl` used by `cabal` to download packages does not find
              ## the system certificates on its own.
              CURL_CA_BUNDLE = "${pkgs.cacert}/etc/ssl/certs/ca-bundle.crt";

            in
            {
              ci = pkgs.mkShell {
                inherit buildInputs;
                inherit LD_LIBRARY_PATH;
                inherit LANG CURL_CA_BUNDLE;
              };

              default = pkgs.mkShell {
                buildInputs = buildInputs ++ [
                  pkgs.hpack
                  pkgs.hlint
                  hpkgs.ormolu
                  hpkgs.haskell-language-server
                ];

                inherit LD_LIBRARY_PATH;
                inherit LANG CURL_CA_BUNDLE;

                # In addition to the pre-commit hooks, this redefines a cabal
                # command that gets rid of annoying "Writing: .....*.html" output
                # when running cabal test.
                shellHook = pre-commit.shellHook + ''
                  function cabal() {
                        if [ "$1" != "test" ]; then
                          command cabal "$@"
                        else
                          command cabal --test-option=--color=always "$@" | grep -vE --color=never "^Writing:.*html$"
                        fi
                  }
                  export -f cabal
                '';
              };
            };

          checks = { inherit pre-commit; };

        }
      );

  nixConfig = {
    extra-trusted-substituters = [
      "https://tweag-cooked-validators.cachix.org/"
      "https://pre-commit-hooks.cachix.org/"
      "https://cache.iog.io"
    ];
    extra-trusted-public-keys = [
      "tweag-cooked-validators.cachix.org-1:g1TP7YtXjkBGXP/VbSTGBOGONSzdfzYwNJM27bn8pik="
      "pre-commit-hooks.cachix.org-1:Pkk3Panw5AW24TOv6kz3PvLhlH8puAsJTBbOPmBo7Rc="
    ];
    allow-import-from-derivation = true;
    accept-flake-config = true;
  };
}

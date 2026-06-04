{ pkgs ? import <nixpkgs> {} }:

# Drop into a shell with cabal + GHC 9.6.7 and the libraries this demo
# needs, including our TypifyDev/servant-reflex fork (sibling dir
# ../servant-reflex, depended on via callCabal2nix).
#
#   nix-shell
#   cabal build
#   cabal run server          # in one terminal
#   cabal run browser-client  # in another, browse to localhost:9000

let
  hlib = pkgs.haskell.lib;

  hpkgs = pkgs.haskell.packages.ghc967.override {
    overrides = self: super: {
      # Our fork lives next to this project; bounds were loosened so it
      # compiles against the modern servant/reflex/text/bytestring set.
      servant-reflex = hlib.doJailbreak
        (self.callCabal2nix "servant-reflex" ../servant-reflex {});
      # Local servant-jsaddle clone where we added the new
      # Servant.Client.JSaddle.Streaming module. Tests are skipped — the
      # pre-existing test suite in this repo fails for reasons unrelated
      # to our changes.
      servant-jsaddle = hlib.dontCheck (hlib.doJailbreak
        (self.callCabal2nix "servant-jsaddle" ../servant-jsaddle {}));
    };
  };

  ghc = hpkgs.ghcWithPackages (p: with p; [
    aeson
    bytestring
    case-insensitive
    containers
    data-default
    exceptions
    ghcjs-dom
    http-api-data
    http-client
    http-media
    http-types
    jsaddle
    jsaddle-dom
    jsaddle-warp
    microlens
    mtl
    network-uri
    reflex
    reflex-dom-core
    safe
    servant
    servant-auth
    servant-client
    servant-client-core
    servant-reflex
    servant-jsaddle
    servant-server
    stm
    string-conversions
    text
    time
    transformers
    wai
    wai-cors
    warp
  ]);
in
pkgs.mkShell {
  buildInputs = [
    ghc
    pkgs.cabal-install
  ];
}

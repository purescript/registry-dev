{ iris, pkgs }:
let
  # Use Iris's Rust version on all four Registry platforms, including Intel Macs.
  channel = (builtins.fromTOML (builtins.readFile "${iris}/rust-toolchain.toml")).toolchain.channel;
  rust = (iris.inputs.rust-overlay.lib.mkRustBin { } pkgs).stable.${channel}.minimal;
  compiler = pkgs.callPackage "${iris}/nix/package.nix" {
    rustPlatform = pkgs.makeRustPlatform {
      cargo = rust;
      rustc = rust;
    };
  };
in
compiler.overrideAttrs (old: {
  patches = [ ./iris-workspace-tests.patch ];
  meta = old.meta // {
    platforms = old.meta.platforms ++ [ "x86_64-darwin" ];
  };
})

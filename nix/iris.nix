{ stdenvNoCC, fetchurl }:
let
  inherit (stdenvNoCC.hostPlatform) isDarwin isAarch64;
  target =
    if isDarwin then
      "universal-apple-darwin"
    else if isAarch64 then
      "aarch64-unknown-linux-musl"
    else
      "x86_64-unknown-linux-musl";
  hashes = {
    universal-apple-darwin = "sha256-Tq6Oljrs7ZUCWv+S38Tj5XjjB82iHCmblWzRY5Tm8Q4=";
    aarch64-unknown-linux-musl = "sha256-aW5jNKwYM3yFiQGnsvO4OsL0FoFe5Koh5K66qnJ217Y=";
    x86_64-unknown-linux-musl = "sha256-SiWtJsAFzbz2Mp6qE/6yDBYSIOzL8lyTtStjm3jEQH8=";
  };
in
stdenvNoCC.mkDerivation rec {
  pname = "iris";
  version = "0.3.0-dev.b4f3e201bc50";
  src = fetchurl {
    url = "https://github.com/purefunctor/purescript-iris/releases/download/v${version}/iris-${target}.tar.gz";
    hash = hashes.${target};
  };
  installPhase = "install -Dm755 iris $out/bin/iris";
}

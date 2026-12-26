# orbit: terminal UI for browsing AWS (https://github.com/doughlass/orbit).
# Read-only unless started with --write. Built from the crates.io release; the
# crate is orbit-tui, the command is orbit.
{
  lib,
  rustPlatform,
  fetchurl,
}:

rustPlatform.buildRustPackage rec {
  pname = "orbit-tui";
  version = "1.8.3";

  src = fetchurl {
    name = "${pname}-${version}.tar.gz";
    url = "https://static.crates.io/crates/${pname}/${pname}-${version}.crate";
    sha256 = "2630335887f75fb3d68a8184e8ac6a22352c30d8f79a6179fd52a6cde00c2178";
  };

  cargoHash = "sha256-IRjlYQpqO4OeoRWUSXeHVEiUrV2tbeXFDbSqx2iH1aA=";

  meta = {
    description = "Terminal UI for browsing AWS resources";
    homepage = "https://github.com/doughlass/orbit";
    license = lib.licenses.mit;
    mainProgram = "orbit";
  };
}

# plannotator-tui: review an agent's plans and replies in the terminal and send
# the notes back to it (https://github.com/plannotator/plannotator-tui). The Rex
# module that `plannotator-tui rex install` would write is in share/, so init.lua
# can load it without running the installer.
{
  lib,
  rustPlatform,
  fetchFromGitHub,
  pkg-config,
  sqlite,
}:

rustPlatform.buildRustPackage rec {
  pname = "plannotator-tui";
  version = "0.27.1";

  src = fetchFromGitHub {
    owner = "plannotator";
    repo = "plannotator-tui";
    rev = "v${version}";
    hash = "sha256-cp/vTUIcffnRft5mkewzY8Eao9fNnXDcAOz1ucjzcHA=";
  };

  cargoHash = "sha256-6DyATBcjDhkLfbcaObza8eF/PlU4v2ipDo8G4NJY3HY=";

  nativeBuildInputs = [ pkg-config ];
  buildInputs = [ sqlite ];

  # diffs-rs compiles against the libgit2 source that libgit2-sys bundles, but
  # the cargo setup hook asks for the system library instead. Undo that.
  preBuild = ''
    export LIBGIT2_NO_VENDOR=0
  '';

  # Upstream's tests drive git, terminals and multiplexers.
  doCheck = false;

  postInstall = ''
    mkdir -p $out/share/plannotator-tui
    HOME=$TMPDIR $out/bin/plannotator-tui rex install --print > $out/share/plannotator-tui/annotate.lua
    grep -q 'annotate_last' $out/share/plannotator-tui/annotate.lua
  '';

  meta = {
    description = "Annotate agent plans, replies and diffs in the terminal";
    homepage = "https://github.com/plannotator/plannotator-tui";
    license = lib.licenses.mit;
    mainProgram = "plannotator-tui";
  };
}

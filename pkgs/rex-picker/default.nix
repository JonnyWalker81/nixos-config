# rex-picker: find any Rex pane by number, title or the text on it. See README.md.
{ lib, buildGoModule }:

buildGoModule {
  pname = "rex-picker";
  version = "0.1.0";
  src = lib.fileset.toSource {
    root = ./.;
    fileset = lib.fileset.unions [
      ./go.mod
      ./go.sum
      (lib.fileset.fileFilter (f: f.hasExt "go" || f.hasExt "lua") ./.)
    ];
  };
  vendorHash = "sha256-MG3MMHs6t8pa4L67+IBX8zi8isjjvAcSvvoOmWMai18=";
  env.CGO_ENABLED = 0;
  # The Lua module that goes next to Rex's init.lua.
  postInstall = ''
    install -Dm644 rexpicker.lua $out/share/rex-picker/rexpicker.lua
  '';
  meta.mainProgram = "rex-picker";
}

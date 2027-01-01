{
  config,
  lib,
  pkgs,
  inputs,
  ...
}:

let
  rex-mail = inputs.rex-mail.packages.${pkgs.stdenv.hostPlatform.system}.default;
  rex-scout = inputs.rex-scout.packages.${pkgs.stdenv.hostPlatform.system}.default;
  leaf = inputs.leaf.packages.${pkgs.stdenv.hostPlatform.system}.default;
in
{
  home.file.".doom.d" = {
    source = ../doom.d;
    recursive = true;
  };

  # Symlink .emacs.d to chemacs2 profile switcher
  home.file.".emacs.d" = {
    source = config.lib.file.mkOutOfStoreSymlink "${config.home.homeDirectory}/.config/chemacs";
  };

  home.file.".elisp" = {
    source = ../elisp;
    recursive = true;
  };

  home.file.".config/zls.json" = {
    source = ../zls.json;
  };

  home.file.".config/rainfrog/rainfrog_config.toml" = {
    source = ../rainfrog/rainfrog_config.toml;
  };

  home.file."scripts" = {
    source = ../scripts;
    recursive = true;
  };

  home.file.".psqlrc".text = ''
     --  set PROMPT1 '[%m] '
     -- set PROMPT2 '[%m:trx] '
    -- select split_part(:'HOST','.',1) = 'komodo' as is_prod gset
    -- if :is_prod
    --    SET SESSION CHARACTERISTICS AS TRANSACTION READ ONLY;
    --    echo '**************************************************************************************************'
    --    echo 'Connected to the PRODUCTION DB. UPDATE WITH CAUTION.'
    --    echo 'Session READ ONLY by default. Change with: SET SESSION CHARACTERISTICS AS TRANSACTION READ WRITE;'
    --    echo '**************************************************************************************************'
    -- endif
    -- 	iming
  '';

  # The colours diffbandit.nvim last saved, once Neovim has opened a diff.
  home.file.".config/diffbandit/config.toml".text = ''
    theme = "nvim"
  '';

  home.file.".config/gitui/key_bindings.ron" = {
    source = ../gitui/key_bindings.ron;
  };

  home.file.".config/dune/config" = {
    source = ../dune/config;
    recursive = true;
  };

  home.file.".config/nyxt/config.lisp" = {
    source = ../nyxt;
    recursive = true;
  };

  # Rex multiplexer config. Same file on both macOS and Linux; the Lua
  # discovers paths at load time and silently skips the SSH-tunnel
  # enumeration on hosts that don't maintain them (i.e. Linux servers).
  home.file.".config/rex/init.lua" = {
    source = ../rex/init.lua;
  };

  # rex-mail, at the paths init.lua looks for it: Rex starts plugins with a
  # bare PATH, so the plugin is named by absolute path, as slack-rex is.
  # Accounts stay outside this repo, in ~/.config/rex-mail/config.toml
  # (`rex-mailctl config init`, or `rex-mailctl import aerc`).
  home.file.".local/bin/rex-mail".source = "${rex-mail}/bin/rex-mail";
  home.file.".local/bin/rex-mailctl".source = "${rex-mail}/bin/rex-mailctl";
  home.file.".config/rex/rexmail.lua".source = "${rex-mail}/share/rex-mail/rexmail.lua";

  # rex-scout: find any Rex pane by number, title or text (alt+g in init.lua).
  home.file.".local/bin/rex-scout".source = "${rex-scout}/bin/rex-scout";
  home.file.".config/rex/rexscout.lua".source = "${rex-scout}/share/rex-scout/rexscout.lua";

  # leaf: document viewer (alt+o in Rex's file browser). Its Rex plugin comes
  # from the same source as the binary, so don't run `leaf rex install`.
  home.file.".local/bin/leaf".source = "${leaf}/bin/leaf";
  home.file.".config/rex/leaf.lua".source = "${inputs.leaf}/lua/leaf/init.lua";

  # plannotator-tui: comment on agent plans and replies (shift+cmd+o in Rex).
  home.file.".local/bin/plannotator-tui".source = "${pkgs.plannotator-tui}/bin/plannotator-tui";
  home.file.".config/rex/plannotator/annotate.lua".source =
    "${pkgs.plannotator-tui}/share/plannotator-tui/annotate.lua";

  # Claude Code skills. Scoped to the individual skill directory, NOT to
  # ~/.claude/skills -- that directory holds ~100 plugin- and marketplace-managed
  # skills that home-manager must not take ownership of. recursive = true so
  # each file is linked individually rather than replacing the directory.
  home.file.".claude/skills/reclaim-disk-space" = {
    source = ../claude-skills/reclaim-disk-space;
    recursive = true;
  };
}

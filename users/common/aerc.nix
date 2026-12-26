# aerc, a terminal mail client with vim keys, set up for Gmail. Imported by
# phantom.
#
# Accounts are NOT managed here: this repo is public, and aerc refuses to
# start if accounts.conf is readable by others, which a Nix store file always
# is. They live in ~/.config/aerc/accounts.conf (mode 600), one block per
# account, with each app password in the macOS Keychain.
{ pkgs, ... }:
let
  # Pictures in HTML mail. The first patch lets aerc draw ones taller than a few
  # pixels. The second keeps the preview off the network on macOS, where aerc's
  # own block doesn't work: otherwise selecting a message would load its
  # tracking images.
  aerc = pkgs.aerc.overrideAttrs (old: {
    patches = (old.patches or [ ]) ++ [
      ../../pkgs/patches/aerc-image-size.patch
      ../../pkgs/patches/aerc-html-no-network-macos.patch
    ];
  });

  # Shows an HTML message with the pictures it links to, for the I key. Unlike the
  # preview it goes online, so the sender can tell the message was opened. q
  # closes it.
  pictures = pkgs.writeShellScriptBin "aerc-pictures" ''
    export PATH=${pkgs.libsixel}/bin:$PATH
    exec ${pkgs.w3m}/bin/w3m -I UTF-8 -O UTF-8 -T text/html -s -graph -sixel \
      -o display_image=true -o auto_image=true -o display_link=true \
      -o fold_line=true -o decode_url=true -o display_borders=true \
      -o use_cookie=false -o no_cache=true -o confirm_qq=false
  '';

  # aerc's own defaults plus the changes below. --replace-fail makes the build
  # stop if an aerc update changes a line this depends on.
  conf = pkgs.runCommand "aerc-config" { } ''
    mkdir $out

    # A preview pane is always open, and marks a message read once selected.
    substitute ${aerc}/share/aerc/aerc.conf $out/aerc.conf \
      --replace-fail '#threading-enabled=false' 'threading-enabled=true' \
      --replace-fail '#message-list-split=' 'message-list-split=v 60' \
      --replace-fail '#auto-mark-read-split=false' 'auto-mark-read-split=true' \
      --replace-fail '#auto-mark-read-split-delay=3s' 'auto-mark-read-split-delay=0s' \
      --replace-fail '#alternatives=text/plain,text/html' 'alternatives=text/html,text/plain' \
      --replace-fail '#html-inline-images=false' 'html-inline-images=true' \
      --replace-fail 'text/html=! html' 'text/html=! PATH=${pkgs.libsixel}/bin:$PATH html -sixel'

    # Gmail only archives a message that is deleted over IMAP; moving it to
    # Trash is what deletes it. In Trash and Spam, d deletes for good.
    substitute ${aerc}/share/aerc/binds.conf $out/binds.conf \
      --replace-fail "d = :choose -o y 'Really delete this message' delete-message<Enter>" 'd = :move Trash<Enter>' \
      --replace-fail 'D = :delete<Enter>' 'D = :move Trash<Enter>' \
      --replace-fail "q = :prompt 'Quit?' quit<Enter>" 'q = :quit<Enter>'
    cat >> $out/binds.conf <<'BINDS'

    [messages]
    u = :unread<Enter>:next<Enter>

    [view]
    I = :pipe -ps aerc-pictures<Enter>

    [messages:folder=^(Trash|Spam)$]
    d = :choose -o y 'Permanently delete this message' delete-message<Enter>
    D = :choose -o y 'Permanently delete this message' delete-message<Enter>
    BINDS
  '';
in
{
  home.packages = [ aerc pictures ];

  xdg.configFile."aerc/aerc.conf".source = "${conf}/aerc.conf";
  xdg.configFile."aerc/binds.conf".source = "${conf}/binds.conf";

  # Short names for Gmail's system folders (folder-map in accounts.conf).
  xdg.configFile."aerc/gmail-folders".text = ''
    All Mail = [Gmail]/All Mail
    Drafts = [Gmail]/Drafts
    Important = [Gmail]/Important
    Sent = [Gmail]/Sent Mail
    Spam = [Gmail]/Spam
    Starred = [Gmail]/Starred
    Trash = [Gmail]/Trash
  '';
}

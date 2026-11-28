{ pkgs, ... }:
let
  nixFlakes = (pkgs.writeScriptBin "nixFlakes" ''
      exec ${pkgs.nixVersions.latest}/bin/nix --experimental-features "nix-command flakes" "$@"
    '');
in {
  imports = [
    ../common.nix
    ../common-linux.nix
    ../../programs/non-free.nix
  ];

  services.emacs.enable = true;
  services.picom.enable = true;

  programs.zsh.shellAliases.bat = "batcat";

  home.packages = with pkgs; [
    _1password-cli
    arandr
    autorandr
    blink1-tool
    byzanz
    dmenu
    dunst
    esbuild
    espeak
    flameshot
    adwaita-icon-theme
    libnotify
    mariadb
    nixFlakes
    pavucontrol
    picom
    sass
    spotify
    xmonad-with-packages
    xrectsel
    zlib
  ];

  home.file.".xsessionrc".text = ''
    export PATH=$HOME/.nix-profile/bin:/nix/var/nix/profiles/default/bin:$HOME/.local/bin:$PATH
    xset r rate 200 50
    '';
}

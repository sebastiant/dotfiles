{ pkgs, ... }:
{
  imports = [
    ../common.nix
    ../common-linux.nix
    ../../programs/non-free.nix
  ];
  home.username = "sebastian";
  home.homeDirectory = "/home/sebastian";

  services.emacs.enable = true;

  home.packages = with pkgs; [
    dmenu
    espeak
    blink1-tool
    flameshot
  ];

  home.file.".background-image/nixos-wallpaper.png".source = ./nixos-wallpaper.png;
  xdg.configFile."sway/config".source = ../../programs/sway/config;
  xdg.configFile."waybar/config".source = ../../programs/waybar/config;
}

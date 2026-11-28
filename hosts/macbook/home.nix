{ pkgs, ... }:
{
  imports = [
    ../common.nix
    ../../programs/non-free.nix
  ];

  home.packages = with pkgs; [
    google-cloud-sdk
  ];

  xdg.configFile."syncorate/config.yaml".source = ../../programs/syncorate/config.macos.yaml;
}

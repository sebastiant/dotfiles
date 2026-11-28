{ pkgs, ... }:
{
  imports = [
    ../../programs/non-free.nix
  ];

  environment.systemPackages = with pkgs; [
    alacritty
    coreutils
    docker
    ffmpeg
    fswatch
    nodejs
    tig
    wget
    yarn
  ];

  fonts.packages = with pkgs; [
    fira-code
    iosevka
    aileron
  ];

  programs.zsh.enable = true;

  system.primaryUser = "sebastian";
  system.stateVersion = 4;
  users.users.sebastian.home = "/Users/sebastian";

  nix = {
    package = pkgs.nixVersions.latest;
    settings.experimental-features = [ "nix-command" "flakes" ];
    distributedBuilds = true;
    buildMachines = [ {
      hostName = "nix-docker";
      sshUser = "root";
      sshKey = "/etc/nix/docker_rsa";
      systems = [ "x86_64-linux" ];
      maxJobs = 2;
    } ];
  };
}

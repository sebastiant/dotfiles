{ pkgs, ... }:
{
  home.file.".emacs.d/init.el".source = ./init.el;
  home.file.".emacs.d/early-init.el".source = ./early-init.el;

  home.packages = with pkgs; [
    (pyright.overrideAttrs (_: {
      postInstall = "rm -f $out/LICENSE $out/README.md";
    }))
    typescript
    typescript-language-server
    prettier
    nixd
    sqls
  ];
}

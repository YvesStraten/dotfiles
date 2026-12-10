{
  self,
  lib,
  inputs,
  ...
}:
{
  flake.nixosModules.kvantum = { pkgs, config, ... }: {
    environment.systemPackages = with pkgs; [
      qt6Packages.qt6ct
      qt6Packages.qtstyleplugin-kvantum
      libsForQt5.qtstyleplugin-kvantum
      rose-pine-kvantum
    ];

    qt = {
      enable = true;
      platformTheme = "qt5ct";
    };
  };
}

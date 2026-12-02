{
  self,
  lib,
  inputs,
  ...
}:
{
  flake.nixosModules.hyprland =
    { pkgs, config, ... }:
    let
      inherit (lib) mkIf;
    in
    {
      imports = [
        self.nixosModules.hyprmoncfg
        self.nixosModules.kvantum
        self.nixosModules.vicinae
      ];

      environment.systemPackages =
        with pkgs;
        [
          kdePackages.dolphin
          grim
          slurp
          satty
        ]
        ++ [
          inputs.noctalia.packages.${pkgs.stdenv.hostPlatform.system}.default
        ];

      xdg.portal.xdgOpenUsePortal = true;
      programs = {
        uwsm.enable = true;
        hyprland = {
          enable = true;
          xwayland.enable = true;
          withUWSM = true;
        };
      };

      services = {
        udisks2.enable = true;
        gnome.gnome-keyring.enable = true;

        displayManager.gdm = {
          enable = true;
        };
      };

      security.pam.services = {
        login.enableGnomeKeyring = true;
      };
    };
}

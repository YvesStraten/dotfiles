{ self, lib, ... }:
{
  flake.nixosModules.hyprmoncfg =
    { pkgs, config, ... }:
    {

      environment.systemPackages = with pkgs; [
        hyprmoncfg
      ];

      systemd.packages = with pkgs; [
        hyprmoncfg
      ];

      systemd.user.services.hyprmoncfgd = {
        enable = true;
        wantedBy = [ "graphical-session.target" ];
      };
    };
}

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

      systemd.user.targets.default.wants = [ "hyprmoncfgd.service" ];
    };
}

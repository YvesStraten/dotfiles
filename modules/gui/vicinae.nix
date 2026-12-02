{
  flake.nixosModules.vicinae =
    {
      lib,
      pkgs,
      config,
      ...
    }:
    let
      uwsmCfg = config.programs.uwsm;

      inherit (lib) mkIf;
    in
    {

      environment.systemPackages = with pkgs; [
        vicinae
      ];

      systemd.packages = with pkgs; [
        vicinae
      ];

      systemd.user.targets.graphical-session.wants = [ "vicinae.service" ];
    };
}

{
  flake.nixosModules.vicinae = { lib, pkgs, ... }: {

    environment.systemPackages = with pkgs; [
      vicinae
    ];

    systemd.packages = with pkgs; [
      vicinae
    ];

    systemd.user.services.vicinae = {
      enable = true;
      wantedBy = [ "graphical-session.target" ];
    };
  };
}

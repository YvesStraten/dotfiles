{ self, inputs, ... }:
{
  flake.nixosModules.deck =
    {
      pkgs,
      lib,
      user,
      config,
      ...
    }:
    {
      imports = [
        ../../../overlays/default.nix
        self.nixosModules.deckHardware
        inputs.jovian.nixosModules.default
      ];

      nixpkgs.config.allowUnfree = true;

      hardware.graphics = {
        enable = true;
        extraPackages = with pkgs; [
          libGL
        ];
      };

      jovian = {
        steam = {
          enable = true;
          autoStart = true;
          user = "bazzite";
          desktopSession = "plasma";
        };

        devices.steamdeck.enable = true;
      };

      programs = {
        xwayland.enable = true;

        steam = {
          enable = true;
          remotePlay.openFirewall = true; # Open ports in the firewall for Steam Remote Play
          dedicatedServer.openFirewall = true; # Open ports in the firewall for Source Dedicated Server
          localNetworkGameTransfers.openFirewall = true; # Open ports in the firewall for Steam Local Network Game Transfers

          extraPackages = with pkgs; [
            kdePackages.breeze
            mangohud
          ];
        };

        gamescope.enable = true;
      };

      boot = {
        plymouth = {
          enable = true;
          theme = "bgrt";
        };

        supportedFilesystems = [
          "ntfs"
          "btrfs"
        ];

        loader = {
          timeout = 0;
          grub = {
            useOSProber = true;

            mirroredBoots = [
              {
                devices = [ "nodev" ];
                path = "/boot";
              }
            ];
          };
        };
      };

      networking.networkmanager.enable = true;
      services = {
        desktopManager.plasma6.enable = true;
        flatpak.enable = true;
      };

      systemd.services.flatpak-repo = {
        wantedBy = [ "multi-user.target" ];
        path = [ pkgs.flatpak ];
        script = ''
          flatpak remote-add --if-not-exists flathub https://flathub.org/repo/flathub.flatpakrepo
        '';
      };

      environment.systemPackages = with pkgs; [
        lutris
        heroic
        steam-rom-manager
        mangohud
        mangojuice
        prismlauncher
        r2modman
      ];

      system.stateVersion = "25.05";
    };
}

{
  self,
  lib,
  ...
}:
{
  flake.nixosModules.vivobook =
    { pkgs, config, ... }:
    {
      imports = [
        ../../../overlays/default.nix
        self.nixosModules.vivobookHardware
        self.nixosModules.design
        self.nixosModules.hyprland
        self.nixosModules.fonts
        self.nixosModules.hardware_laptop
        self.nixosModules.virtualisation
        self.nixosModules.zfs
        self.nixosModules.tailscale
        self.nixosModules.hardware_nvidia

        self.nixosModules.zed
      ];

      services = {
        udisks2.enable = true;

        printing = {
          enable = true;
          drivers = [
            pkgs.gutenprintBin
            pkgs.gutenprint
          ];
        };

        flatpak.enable = true;

        gvfs.enable = true;
        samba = {
          enable = true;
          openFirewall = true;
          settings = {
            global = {
              "workgroup" = "WORKGROUP";
              "server string" = "Yvess laptop";
              "security" = "user";
              "guest account" = "nobody";
              "map to guest" = "bad user";
            };
            "home_share" = {
              "path" = "/home/yvess";
              "valid users" = "yvess";
              writeable = "yes";
            };
          };
        };
        avahi = {
          enable = true;
          nssmdns4 = true;
          publish.enable = true;
        };
      };

      fileSystems = {
        "/home/${config.custom.constants.user}/Projects" = {
          device = "zroot/home/projects";
          fsType = "zfs";
          neededForBoot = false;
        };
      };

      boot = {
        zswap = {
          enable = true;
          maxPoolPercent = 25;
        };
        plymouth = {
          enable = true;
          theme = "bgrt";
          themePackages = with pkgs; [
            # By default we would install all themes
            (adi1090x-plymouth-themes.override {
              selected_themes = [ "rings" ];
            })
          ];
        };

        supportedFilesystems = [
          "ntfs"
          "btrfs"
          "hpfs"
        ];
        loader = {
          timeout = 4;
          grub = {
            useOSProber = true;
          };
        };
      };

      specialisation.on-the-go.configuration = {
        system.nixos.tags = [ "on-the-go" ];
        hardware.nvidia = {
          powerManagement.enable = true;
          powerManagement.finegrained = true;
          dynamicBoost.enable = true;

          prime = {
            offload = {
              enable = lib.mkForce true;
              enableOffloadCmd = lib.mkForce true;
            };
            sync.enable = lib.mkForce false;
          };
        };
      };

      hardware = {
        xpadneo.enable = true;
        nvidia.prime = {
          sync.enable = true;

          intelBusId = "PCI:0:2:0";
          nvidiaBusId = "PCI:1:0:0";
        };
      };

      i18n =
        let
          defaultLocale = "sv_SE.UTF-8";
        in
        {
          # Select internationalisation properties.
          inherit defaultLocale;
          supportedLocales =
            let
              genLocale = locale: "${locale}.UTF-8/UTF-8";
            in
            map genLocale [
              "en_US"
              "de_DE"
              "sv_SE"
            ];

          extraLocaleSettings = {
            LC_ADDRESS = defaultLocale;
            LC_IDENTIFICATION = defaultLocale;
            LC_MEASUREMENT = defaultLocale;
            LC_MONETARY = defaultLocale;
            LC_NAME = defaultLocale;
            LC_NUMERIC = defaultLocale;
            LC_PAPER = defaultLocale;
            LC_TELEPHONE = defaultLocale;
            LC_TIME = defaultLocale;
          };
        };

      networking.hostId = "14b2792a";
      networking.hostName = "vivobook";

      fileSystems = {
        "/home/yvess/Emulation" = {
          device = "zroot/home/emulation";
          fsType = "zfs";
          options = [ "x-gvfs-hide" ];
          neededForBoot = false;
        };

        "/home/yvess/Games" = {
          device = "zroot/home/games";
          fsType = "zfs";
          options = [ "x-gvfs-hide" ];
          neededForBoot = false;
        };
      };

      programs = {
        solaar.enable = true;
        localsend.enable = true;
        nix-ld.enable = true;
        fuse.userAllowOther = true;
        gamemode.enable = true;
        steam = {
          enable = true;
          remotePlay.openFirewall = true;
          localNetworkGameTransfers.openFirewall = true;
        };

        gamescope.enable = true;
      };

      environment.systemPackages = [
        pkgs.wireguard-tools
        pkgs.mangohud
        pkgs.lutris
        pkgs.heroic
        pkgs.steam-rom-manager
        pkgs.mangohud
        pkgs.mangojuice
        pkgs.r2modman
        pkgs.prismlauncher
      ];

      # This value determines the NixOS release from which the default
      # settings for stateful data, like file locations and database versions
      # on your system were taken. It‘s perfectly fine and recommended to leave
      # this value at the release version of the first install of this system.
      # Before changing this value read the documentation for this option
      # (e.g. man configuration.nix or on https://nixos.org/nixos/options.html).
      system.stateVersion = "22.11";
    };

}

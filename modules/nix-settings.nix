{ inputs, lib, ... }:
{
  flake.nixosModules.core =
    {
      config,
      pkgs,
      ...
    }:
    let
      inherit (config.custom.constants) user;
      inherit (lib) mkMerge;
    in
    {
      config = mkMerge [
        {
          nix = {
            package = pkgs.lixPackageSets.stable.lix;

            settings = {
              experimental-features = [
                "nix-command"
                "flakes"
              ];
              substituters = [
                "https://nix-community.cachix.org"
                "https://cache.nixos-cuda.org"
                "https://noctalia.cachix.org"
              ];
              trusted-public-keys = [
                "nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs="
                "cache.nixos-cuda.org:74DUi4Ye579gUqzH4ziL9IyiJBlDpMRn9MBN8oNan9M="
                "noctalia.cachix.org-1:pCOR47nnMEo5thcxNDtzWpOxNFQsBRglJzxWPp3dkU4="
              ];

              trusted-users = [
                "root"
                user
              ];
            };
            nixPath = [ "nixpkgs=${inputs.nixpkgs}" ];

            # Allow unfree packages
          };

          nixpkgs.config = {
            allowUnfree = true;
            permittedInsecurePackages = [
              "firefox-esr-140-bin-unwrapped-140.17.0esr"
            ];
          };
        }
      ];
    };
}

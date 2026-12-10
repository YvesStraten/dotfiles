{
  flake.nixosModules.hardware_nvidia =
    { config, ... }:
    {
      services.xserver = {
        enable = true;
        xkb.layout = "us";
        videoDrivers = [ "nvidia" ];
      };

      environment.sessionVariables = {
        "__GL_SHADER_DISK_CACHE_SKIP_CLEANUP" = 1;
        "__GL_SHADER_DISK_CACHE_SIZE" = 10737418240;
      };

      hardware = {
        graphics.enable = true;

        nvidia = {
          package = config.boot.kernelPackages.nvidiaPackages.latest;
          modesetting.enable = true;
          open = true;
        };
      };
    };
}

{
  config,
  lib,
  pkgs,
  ...
}: let
  cfg = config.services.nvidiaPowerLimit;
  nvidiaSmi = lib.getExe' config.hardware.nvidia.package.bin "nvidia-smi";
in {
  options.services.nvidiaPowerLimit = {
    enable = lib.mkEnableOption "a persistent NVIDIA GPU power limit";
    wattage = lib.mkOption {
      type = lib.types.ints.between 100 390;
      default = 320;
      description = "Power ceiling in watts for each RTX 3090.";
    };
  };

  config = lib.mkMerge [
    (lib.mkIf cfg.enable {
      systemd.services.nvidia-power-limit = {
        description = "Apply NVIDIA RTX 3090 power limits";
        after = ["nvidia-persistenced.service"];
        wantedBy = ["multi-user.target"];
        serviceConfig = {
          Type = "oneshot";
          RemainAfterExit = true;
        };
        script = ''
          ${nvidiaSmi} --id 00000000:01:00.0 --power-limit ${toString cfg.wattage}
          ${nvidiaSmi} --id 00000000:02:00.0 --power-limit ${toString cfg.wattage}
        '';
      };
    })
    {
      services.xserver.videoDrivers = ["modesetting" "nvidia"];

      hardware.graphics = {
        enable = true;
        enable32Bit = true;
      };

      hardware.nvidia = {
        open = true;
        package = config.boot.kernelPackages.nvidiaPackages.stable;
        modesetting.enable = true;
        powerManagement.enable = true;
        nvidiaSettings = true;
      };

      nixpkgs.config = {
        allowUnfree = true;
        cudaSupport = true;
      };

      environment.systemPackages = with pkgs;
        [
          nvtopPackages.full
        ]
        ++ [
          (llama-cpp-from-input {
            blasSupport = true;
            cudaSupport = true;
            rocmSupport = false;
            metalSupport = false;
          })
        ];
    }
  ];
}

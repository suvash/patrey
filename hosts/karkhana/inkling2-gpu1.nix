{
  config,
  lib,
  pkgs,
  ...
}: let
  cfg = config.services.inkling2Gpu1;
  llamaCpp = pkgs.llama-cpp-from-input {
    blasSupport = true;
    cudaSupport = true;
    rocmSupport = false;
    metalSupport = false;
  };
  model = "/lab/cache/llama.cpp/models--unsloth--Inkling-2-Mini-GGUF/snapshots/8078d149286eec7193795413b9e0643da6d11fa1/Inkling-2-Mini-UD-Q4_K_XL.gguf";
in {
  options.services.inkling2Gpu1.enable = lib.mkEnableOption "the Inkling 2 Mini llama.cpp server on GPU 1";

  config = lib.mkIf cfg.enable {
    systemd.services.inkling2-gpu1 = {
      description = "Inkling 2 Mini llama.cpp server on GPU 1";
      after = ["network.target" "nvidia-power-limit.service"];
      wantedBy = ["multi-user.target"];
      unitConfig = {
        ConditionPathExists = model;
        RequiresMountsFor = "/lab/cache/llama.cpp";
      };

      serviceConfig = {
        User = "suvash";
        Environment = ["LLAMA_CACHE=/lab/cache/llama.cpp"];
        ExecStart = "${llamaCpp}/bin/llama-server --model ${model} --no-mmproj --device CUDA1 --n-gpu-layers 99 --ctx-size 32768 --parallel 1 --flash-attn on --cache-type-k q8_0 --cache-type-v q8_0 --host 127.0.0.1 --port 8081 --alias inkling-2-mini-ud-q4-xl --metrics";
        Restart = "on-failure";
        RestartSec = 5;
        TimeoutStopSec = 30;
      };
    };
  };
}

{
  config,
  lib,
  pkgs,
  ...
}: let
  cfg = config.services.qwen4Gpu0;
  llamaCpp = pkgs.llama-cpp-from-input {
    blasSupport = true;
    cudaSupport = true;
    rocmSupport = false;
    metalSupport = false;
  };
  model = "/lab/cache/llama.cpp/models--unsloth--Qwen4-35B-A3B-GGUF/snapshots/9bf175881f7277a5721b020e78d42b0983b07cb1/UD-IQ4_XS/Qwen4-35B-A3B-UD-IQ4_XS-00001-of-00002.gguf";
in {
  options.services.qwen4Gpu0.enable = lib.mkEnableOption "the Qwen4 35B-A3B llama.cpp server on GPU 0";

  config = lib.mkIf cfg.enable {
    systemd.services.qwen4-gpu0 = {
      description = "Qwen4 35B-A3B llama.cpp server on GPU 0";
      after = ["network.target" "nvidia-power-limit.service"];
      wantedBy = ["multi-user.target"];
      unitConfig = {
        ConditionPathExists = model;
        RequiresMountsFor = "/lab/cache/llama.cpp";
      };

      serviceConfig = {
        User = "suvash";
        Environment = ["LLAMA_CACHE=/lab/cache/llama.cpp"];
        ExecStart = "${llamaCpp}/bin/llama-server --model ${model} --no-mmproj --device CUDA0 --n-gpu-layers 99 --ctx-size 32768 --parallel 1 --flash-attn on --cache-type-k q8_0 --cache-type-v q8_0 --load-mode dio --lazy-mode off --override-tensor per_layer_token_embd=CPU --spec-type draft-mtp --spec-draft-n-max 2 --host 127.0.0.1 --port 8080 --alias qwen4-iq4-xs-mtp2 --metrics";
        Restart = "on-failure";
        RestartSec = 5;
        TimeoutStopSec = 30;
      };
    };
  };
}

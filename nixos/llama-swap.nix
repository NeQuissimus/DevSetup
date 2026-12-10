{
  config,
  lib,
  pkgs,
  ...
}:
let
  llama-cpp-cuda = pkgs.llama-cpp.override { cudaSupport = true; };
  llama-server = lib.getExe' llama-cpp-cuda "llama-server";
in
{
  services.llama-swap = {
    enable = true;
    listenAddress = "127.0.0.1";

    settings = {
      globalConcurrencyLimit = 1;
      globalTTL = 600;

      models = {
        "qwen4-ista" = {
          cmd = "${llama-server} --port \${PORT} --no-ui --no-mmproj -hf ISTA-DASLab/Qwen4-35B-A3B-GSQ-RCO-GGUF:IQ3_XXS --spec-type draft-mtp --spec-draft-n-max 3 --ctx-size 32768 --temperature 1.0";
        };
      };

      performance = {
        monitors = [
          { use = "sysmon"; }
          {
            use = "nvidia-smi";
            settings.path = "${lib.getBin config.boot.kernelPackages.nvidia_x11}/bin/nvidia-smi";
          }
        ];
      };
    };
  };

  systemd.services.qwen-ngram-seed = {
    description = "Fetch and link Qwen4 n-gram table for llama-swap";
    wantedBy = [ "multi-user.target" ];
    before = [ "llama-swap.service" ];
    after = [ "network-online.target" ];
    wants = [ "network-online.target" ];

    environment.HF_HOME = "/var/cache/llama-swap/huggingface";

    serviceConfig = {
      Type = "oneshot";
      RemainAfterExit = true;
      TimeoutStartSec = "3h"; # generous; only relevant on first download
    };

    script = with pkgs; ''
      set -eu
      ${huggingface-cli}/bin/hf download ISTA-DASLab/Qwen4-35B-A3B-GSQ-RCO-GGUF \
        'ngram/Qwen4-35B-A3B-ngram-Q8_0.gguf'

      SNAP=$(ls -d "$HF_HOME"/hub/models--ISTA-DASLab--Qwen4-35B-A3B-GSQ-RCO-GGUF/snapshots/*/)
      ln -sfn "$SNAP/ngram/Qwen4-35B-A3B-ngram-Q8_0.gguf" \
        "$SNAP/Qwen4-35B-A3B-GSQ-RCO-IQ3_XXS-00002-of-00002.gguf"
    '';
  };
}

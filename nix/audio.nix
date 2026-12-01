{
  config,
  lib,
  pkgs,
  ...
}:

{
  # Realtime scheduling for PipeWire (avoids crackling under CPU load)
  security.rtkit.enable = true;

  services.pipewire = {
    enable = true;
    alsa.enable = true;
    pulse.enable = true;

    # Virtual mic "Noise Canceling source": the default mic run through RNNoise.
    # Select it as the input device in calls/apps.
    extraConfig.pipewire."99-noise-suppress" = {
      "context.modules" = [
        {
          name = "libpipewire-module-filter-chain";
          args = {
            "node.description" = "Noise Canceling source";
            "media.name" = "Noise Canceling source";
            "filter.graph" = {
              nodes = [
                {
                  type = "ladspa";
                  name = "rnnoise";
                  plugin = "${pkgs.rnnoise-plugin.ladspa}/lib/ladspa/librnnoise_ladspa.so";
                  label = "noise_suppressor_mono";
                  control = {
                    "VAD Threshold (%)" = 50.0;
                  };
                }
              ];
            };
            "capture.props" = {
              "node.name" = "capture.rnnoise_source";
              "node.passive" = true;
              "audio.rate" = 48000;
            };
            "playback.props" = {
              "node.name" = "rnnoise_source";
              "media.class" = "Audio/Source";
              "audio.rate" = 48000;
            };
          };
        }
      ];
    };
  };

  # EasyEffects: EQ / bass enhancer / limiter for the laptop speakers
  environment.systemPackages = [ pkgs.easyeffects ];

  systemd.user.services.easyeffects = {
    description = "EasyEffects audio effects daemon";
    wantedBy = [ "graphical-session.target" ];
    partOf = [ "graphical-session.target" ];
    after = [
      "graphical-session.target"
      "pipewire.service"
    ];
    serviceConfig = {
      ExecStart = "${pkgs.easyeffects}/bin/easyeffects --service-mode";
      Restart = "on-failure";
    };
  };
}

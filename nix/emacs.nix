{ config, pkgs, ... }:

{
  # Run Emacs as a systemd user service (emacs --fg-daemon),
  # so emacsclient can always connect.
  services.emacs = {
    enable = true;
    package = pkgs.emacs-pgtk;   # Same Emacs as in packages.nix
    defaultEditor = true;        # EDITOR=emacsclient
    startWithGraphical = true;   # Start with the graphical session (needed for pgtk/Wayland frames)
  };

  # Package updates during init can take longer than the default 90s.
  # Type=notify waits for Emacs to finish init before the start counts as done.
  systemd.user.services.emacs.serviceConfig.TimeoutStartSec = "10min";
}

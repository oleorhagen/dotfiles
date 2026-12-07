{ config, pkgs, ... }:

{

  environment.systemPackages = with pkgs; [

    # Cursor theme
    phinger-cursors

    # Zsh plugins
    autoenv
    zsh-autoenv

    # Bluetooth
    bluetui

    # oil shell
    oils-for-unix

    # Man pages (Duh!)
    man-db
    linux-manual
    man-pages
    man-pages-posix

    # Browsers
    # firefox is managed via `programs.firefox` in gui.nix (needed to wire up
    # PassFF's native messaging host correctly)
    firefox-devedition
    google-chrome

    git

    # Code AI
    claude-code

    # Editor setup
    emacs-pgtk
    # Language server for the Nix layer
    nixd # https://github.com/nix-community/nixd
    # Prettify nix code
    nixfmt
    # Prettify html and js

    # docker
    docker

    # Utils
    zip
    unzip
    jq
    tree
    tree-sitter # Handy parser for source-code
    file
    bind # dig
    w3m # Text web-browser
    kdePackages.okular # pdf reader
    img2pdf # convert imgs to pdf
    btop # Better top
    usbutils # lsusb etc

    # tracing
    ltrace

    ## 4 kernel dev
    qemu # The quick emulator
    dracut

    # Debug
    wireshark

    # Hardware
    kicad

    # Graphics
    inkscape
    openscad-unstable
    openscad-lsp
    freecad

    # GTK conf
    lxappearance

    # Local directory setups
    direnv

    #
    # DevOps
    #

    # k8s
    kubectl
    kubectx
    kubernetes-helm

    # FluxCD
    fluxcd

    # Utils
    fzf # Fuzzy finder on the cli

    # Pass password manager
    pass
    # passff-host (PassFF's native messaging helper) is wired up via
    # `programs.firefox.nativeMessagingHosts.packages` in gui.nix instead of
    # here - Firefox only reads native messaging manifests from inside its
    # own package, not from /run/current-system/sw.

    # Backups
    restic

    # VPN
    tailscale # <3

    #
    ## Tools and Utils
    #

    # cutter # rev-ing -- broken against Qt 6.11.0 (SBK_CUTTERPLUGIN_IDX rename), uncomment when fixed upstream

    # AI
    # aider-chat

    # Python

    # Formatter
    black

    # CLI tools 4 openssl
    openssl

    # Markup transpiler
    pandoc

    # IRC reader
    irssi

    # Log viewer
    lnav

    # QR code creator
    qrencode

    gnucash # Accounting software

    # S3/MinIO client (minio-client was abandoned upstream)
    rclone

    #
    # Languages
    #
    # python313
    # python313Packages.pwntools
    pwntools

    # Rust
    rustc
    cargo
    rustfmt
    rust-analyzer
    clippy

    nodejs_24

    # Haskell
    ghc
    cabal-install
    hlint # Linter
    # haskellPackages.apply-refact  # Marked as broken
    stylish-haskell # Formatter
    haskellPackages.hasktags # Haskell ctags
    haskellPackages.hoogle # Haskell API search

    # NASM compiler (Assembler)
    nasm

    # Virtualenv manager
    pipenv

    # For formatting SQL files
    # python312Packages.sqlfmt
    sqlfluff

    # Golang
    go
    gopkgs
    gotools
    gopls

    # Yaml
    yaml-language-server
    yamlfmt
    # yamlfix # Another formatter
    yamllint
    yq # jq for yaml
    pup # Parse html

    #
    ## Tools
    #
    gnumake
    binutils
    gcc
    gdb
    clang
    clang-tools
    include-what-you-use
    parallel-full # Parallelize cli operations
    moreutils # growing collection of unix tools no-one thought to write in the beginning
    tldr # Community managed manpages
    inetutils # common network programs
    ncftp # FTP client
    restic # Backups
    graphviz # Visualize graphs

    cmake # build tools for C/C++

    # Shell format util
    shfmt

    # Terraform client
    terraform

    # Cracking
    dirbuster

    sshpass # Automatically feed passwords to ssh

    # Encryption
    sops

    # Search
    ripgrep
    silver-searcher-ng # Also known as ag
    postgresql # Really only need psql
    postgres-language-server
    # perl540Packages.TAPParserSourceHandlerpgTAP # postregresql unit testing using pg_prove
    pgformatter # Code formatter for postgresql

    # Network
    whois
    wireshark
    traceroute
    tcpdump
    nmap

    #
    # # NixOS Build
    #

    # NixOS build debugging tool
    cntr

    #
    ## Sway
    #
    swaylock

    # Screenshot
    sway-contrib.grimshot

    # Alacritty themes
    alacritty-theme

    # Video
    wf-recorder # Screen recording utility
    ffmpeg # Multimedia swiss army knife
    vlc # Video player

    # Devenv
    devenv

    # command-line email: fetch (mbsync) -> index (notmuch) -> read/write (neomutt) -> send (msmtp)
    isync
    msmtp
    neomutt
    notmuch
    gmailctl # Gmail filters as code (Jsonnet) -> ~/.gmailctl

    # lsusb pretty
    cyme

    # Bash bby
    bash

    # Wireguard
    wireguard-tools

    # Serial tools
    minicom
    picocom

    # 3D-printing
    prusa-slicer

    # Configuration management (built from source, see ~/projects/cfe-build-nixos)
    (pkgs.callPackage /home/oleorhagen/projects/cfe-build-nixos/nix/cfengine.nix { })

  ];

  # nixpkgs.config.allowUnfreePredicate =
  #   pkg:
  #   builtins.elem (lib.getName pkg) [
  #     "google-chrome"
  #   ];

  services.tailscale.enable = true;

}

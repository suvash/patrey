{
  pkgs,
  config,
  ...
}: {
  home.packages = with pkgs; [
    # Nix cache
    cachix

    # GNU bundles
    coreutils-full
    util-linux
    binutils
    findutils

    # GNU
    gawk
    gnused
    gnutar
    gnumake
    gnutls
    gnupg
    gnugrep

    # File & Directory tools
    fd
    which
    less
    rlwrap
    ripgrep
    tree
    ranger

    # Watchers followers etc
    watch

    # Compression
    gzip
    unzip
    pigz

    # System tools
    lsof
    pstree
    macmon

    # containers etc.
    unstable.colima
    docker
    docker-compose

    # Git family
    git
    tig

    # Disk tools
    dfc
    duf
    dust

    # Network tools
    curl
    wget
    whois
    ngrep
    gping
    nmap
    wakeonlan
    doggo
    magic-wormhole
    trippy
    stuntman

    # Development tools
    tokei
    pgcli
    static-web-server

    # inference
    (llama-cpp-from-input
      {
        blasSupport = true;
        cudaSupport = false;
        rocmSupport = false;
        metalSupport = true;
      })

    # agents harnesses
    llm-agents.pi
    llm-agents.amp
    llm-agents.opencode
    llm-agents.hermes-agent
    llm-agents.codex
    llm-agents.claude-code

    # hardware tools
    yubikey-manager

    # media tools
    imagemagick
    ffmpeg

    # Terminals / shells
    tmux
    zellij
    mosh

    # Format parsers
    jq
    yq

    # Linters & Checkers etc
    ispell
    yamllint
    shellcheck

    # Benchmark
    speedtest-cli

    # kube
    kubectl
    k9s

    # bling
    cmatrix
    fastfetch
  ];
}

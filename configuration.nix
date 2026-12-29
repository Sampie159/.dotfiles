{
  config,
  lib,
  pkgs,
  inputs,
  ...
}:

{
  imports = [
    ./hardware-configuration.nix
  ];

  nix.settings = {
    max-jobs = "auto";
    cores = 0;
  };

  boot.loader.systemd-boot.enable = true;
  boot.loader.systemd-boot.configurationLimit = 5;
  boot.loader.efi.canTouchEfiVariables = true;

  boot.kernelPackages = pkgs.linuxPackages_latest;

  boot.kernelParams = [ "zswap.enabled=0" ];

  fileSystems."/boot".options = [ "umask=0077" ];

  boot.kernelModules = [
    "v4l2loopback"
    "ntsync"
  ];
  boot.extraModulePackages = [ config.boot.kernelPackages.v4l2loopback ];

  boot.extraModprobeConfig = ''
    options v4l2loopback exclusive_caps=1 card_label="OBS Virtual Camera"
  '';

  services.udev.extraRules = ''
    KERNEL=="ntsync", MODE="0660", TAG+="uaccess"
  '';

  networking.hostName = "nixos";
  networking.networkmanager.enable = true;

  environment.sessionVariables.NIXOS_OZONE_WL = "1";
  # mesa panfrost ICD fails enumeration and breaks Vulkan for every app
  environment.sessionVariables.VK_LOADER_DRIVERS_DISABLE = "*panfrost_icd*";
  environment.variables.EDITOR = "nvim";

  zramSwap = {
    enable = true;
    algorithm = "zstd";
    memoryPercent = 50;
  };

  time.timeZone = "America/Sao_Paulo";
  i18n.defaultLocale = "en_US.UTF-8";
  console.keyMap = "us";

  services = {
    displayManager.ly = {
      enable = true;
      x11Support = false;
    };

    pipewire = {
      enable = true;
      alsa.enable = true;
      alsa.support32Bit = true;
      pulse.enable = true;
    };

    udisks2.enable = true;
    gvfs.enable = true;

    dbus.implementation = "broker";

    scx-loader = {
      enable = true;
      config.default_sched = "scx_lavd";
    };

    ananicy = {
      enable = true;
      package = pkgs.ananicy-cpp;
      rulesProvider = pkgs.ananicy-rules-cachyos;
    };

    lact.enable = true;

    nixseparatedebuginfod2.enable = true;
  };

  virtualisation.libvirtd = {
    enable = true;
    qemu.vhostUserPackages = [ pkgs.virtiofsd ];
  };

  users.users.sampie = {
    isNormalUser = true;
    extraGroups = [
      "wheel"
      "networkmanager"
      "libvirtd"
    ];
    shell = pkgs.fish;
    initialPassword = "changeme";
  };

  hardware.graphics = {
    enable = true;
    enable32Bit = true;
  };

  hardware.enableRedistributableFirmware = true;

  hardware.amdgpu.overdrive.enable = true;

  hardware.alsa.enablePersistence = true;

  fonts.packages = with pkgs; [
    noto-fonts
    noto-fonts-color-emoji
    noto-fonts-cjk-sans
    monaspace
    liberation_ttf
    google-fonts
    nerd-fonts.fira-code
    nerd-fonts.caskaydia-cove
    nerd-fonts.inconsolata
    nerd-fonts.jetbrains-mono
    nerd-fonts.symbols-only
  ];

  qt = {
    enable = true;
    platformTheme = "qt5ct";
    style = "kvantum";
  };

  environment.systemPackages = [ pkgs.git ];

  programs = {
    fish.enable = true;
    bash.enable = true;
    dconf.enable = true;
    nix-ld.enable = true;

    appimage = {
      enable = true;
      binfmt = true;
    };

    hyprland = {
      enable = true;
    };

    steam = {
      enable = true;
      remotePlay.openFirewall = true;
      extraCompatPackages = [ pkgs.proton-ge-bin ];
      protontricks.enable = true;
    };

    gamemode.enable = true;

    gamescope = {
      enable = true;
      capSysNice = true;
    };
  };

  documentation.dev.enable = true;

  security = {
    polkit.enable = true;
    rtkit.enable = true;
  };

  system.stateVersion = "26.05";
  nixpkgs.config.allowUnfree = true;

  # build fixes; drop each once nixpkgs catches up.
  nixpkgs.overlays = [
    (_: prev: {
      # devenv's nix 2.35 fork needs libgit2 1.x (fixed upstream in nixpkgs#607650).
      devenv = prev.devenv.override {
        nixVersions = prev.nixVersions // {
          nixComponents_git = prev.nixVersions.nixComponents_git.overrideScope (
            _: _: { inherit (prev) libgit2; }
          );
        };
      };
      # metadata name is "pywalfox", which fails nixpkgs' pname check.
      pywalfox-native = prev.pywalfox-native.overrideAttrs { dontCheckPythonMetadata = true; };
      # clang 23 dropped this builtin.
      skia-aseprite = prev.skia-aseprite.overrideAttrs (old: {
        postPatch = old.postPatch + ''
          substituteInPlace modules/skcms/src/Transform_inl.h \
            --replace-fail "__builtin_ia32_vcvtph2ps256((I16)half)" "(F)_mm256_cvtph_ps((__m128i)half)"
        '';
      });
    })
  ];

  nix = {
    settings = {
      experimental-features = [
        "nix-command"
        "flakes"
      ];
    };
    optimise.automatic = true;
    gc = {
      automatic = true;
      dates = "daily";
    };
  };

  # Drop system generations older than 7 days, always keeping the newest 5 and the current one.
  systemd.services.nix-gc.preStart = ''
    p=/nix/var/nix/profiles/system
    cutoff=$(date -d '7 days ago' +%s)
    old=$(${config.nix.package}/bin/nix-env -p $p --list-generations | grep -v current | head -n -5 |
      while read -r n d t; do [ "$(date -d "$d $t" +%s)" -lt "$cutoff" ] && echo "$n"; done || true)
    [ -z "$old" ] || ${config.nix.package}/bin/nix-env -p $p --delete-generations $old
  '';
}

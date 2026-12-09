{ pkgs, lib, ... }:

{
  # Base system configuration shared by all hosts

  # /tmp is not cleanup by default
  # https://github.com/NixOS/nixpkgs/pull/338181#issuecomment-2344510691
  boot = {
    tmp.useTmpfs = true;
  };
  # FIXME Probably not needed anymore https://github.com/NixOS/nix/commit/88b7db1ba455926868dd61f5ea39e454e5fb0433
  systemd.services.nix-daemon = {
    environment.TMPDIR = "/var/tmp";
  };

  # Bootloader
  boot.loader = {
    timeout = 1;
    efi.canTouchEfiVariables = true;
    systemd-boot = {
      enable = true;
      configurationLimit = 9;
    };
  };
  # Optional, but ensures rpc-statsd is running for on demand mounting
  boot.supportedFilesystems = [ "nfs" ];

  # Blank the virtual console after 1 hour
  boot.kernelParams = [
    "consoleblank=3600"
  ];

  # Set DNS
  networking.nameservers = [
    "1.1.1.1"
    "2606:4700:4700::1111"
    "8.8.8.8"
    "2001:4860:4860::8888"
  ];

  # Set your time zone
  time.timeZone = "Europe/Paris";

  # Internationalization
  i18n = {
    defaultLocale = "en_US.UTF-8";
    extraLocales = [
      "en_US.UTF-8/UTF-8"
      "en_GB.UTF-8/UTF-8"
      "fr_FR.UTF-8/UTF-8"
    ];
    extraLocaleSettings = {
      LANG = "en_US.UTF-8"; # default locale for all the LC_* variables that are not explicitly set
      # LANGUAGE = ""; # fallback locales
      # LC_ALL = ""; # override LANG and all the other LC_* variables
      LC_IDENTIFICATION = "en_US.UTF-8"; # Metadata for the locale
      LC_MESSAGES = "en_US.UTF-8"; # Sets the language in which messages are displayed
      LC_COLLATE = "en_US.UTF-8"; # Collation rules used for sorting and regular expressions
      LC_CTYPE = "en_US.UTF8"; # If change a text to uppercase

      LC_TIME = "fr_FR.UTF-8"; # Date and time format
      LC_ADDRESS = "fr_FR.UTF-8"; # Postal addresses format
      LC_MEASUREMENT = "fr_FR.UTF-8"; # Settings relating to the measurement system in the locale
      LC_MONETARY = "fr_FR.UTF-8"; # Formatting used for monetary-related numeric values
      LC_NAME = "fr_FR.UTF-8"; # Formats used to address persons, general salutation for men or women
      LC_NUMERIC = "fr_FR.UTF-8"; # Formatting rules used for nonmonetary numeric, like the thousands separator
      LC_PAPER = "fr_FR.UTF-8"; # Dimensions of the standard paper size
      LC_TELEPHONE = "fr_FR.UTF-8"; # Formats to be used with telephone services
    };
  };

  # Console font (shipped with kbd)
  # console = {
  #   font = "Lat2-Terminus16";
  #   earlySetup = true; # Apply it in initrd too
  # };

  # Console colour palette (Tango like), same as the dotfiles' TTY printf block
  console.colors = [
    "1a1a1a" # black
    "cc0000" # red
    "4e9a06" # green
    "c4a000" # yellow
    "3465a4" # blue
    "75507b" # magenta
    "06989a" # cyan
    "d3d7cf" # white
    "555753" # bright black
    "ef2929" # bright red
    "8ae234" # bright green
    "fce94f" # bright yellow
    "729fcf" # bright blue
    "ad7fa8" # bright magenta
    "34e2e2" # bright cyan
    "eeeeec" # bright white
  ];

  # Allow unfree packages
  nixpkgs.config.allowUnfree = true;

  # Nix configuration
  nix = {
    settings = {
      experimental-features = [
        "nix-command"
        "flakes"
      ];
      warn-dirty = false;
      auto-optimise-store = true;
      # Can be remote installed with sudo (group)
      trusted-users = [ "root" "@wheel" ];
      # 500 MiB
      download-buffer-size = 524288000;
      # Keep build deps of live derivations (no re-download after GC)
      keep-outputs = true;
    };

    # Garbage collection
    gc = {
      automatic = true;
      dates = "weekly";
      options = "--delete-older-than 30d";
    };
  };

  # Define user account
  users.users.silvus = {
    isNormalUser = true;
    description = "Silvus";
    extraGroups = [
      "wheel"
      "input"
      "audio"
      "video"
      "storage"
      "optical"
      "scanner"
      "lp"
    ];
    shell = pkgs.fish;
  };

  # Base system packages (minimal, essential only)
  environment.systemPackages = with pkgs; [
    # Editor
    vim
    # neovim
    helix
    # nano
    # emacs
    # emacsPackages.doom

    # Network
    wget
    curl
    mosh

    # Shell and terminal tools
    fish
    tmux

    # Basic utilities
    coreutils # Provides date command
    # clang # Compiler
    gnumake # Makefiles
    which
    most
    file
    tree
    fzf
    bat
    fd
    ripgrep
    jq
    gawk
    zip
    unzip
    unrar
    p7zip
    git
    lazygit
    yazi

    # Need for command-not-found package
    sqlite

    # Scripts
    python3
    uv # Runs scripts with inline dependencies (PEP 723)

    # Security
    gnupg
    age
    # For Yubikey
    # pinentry-curses
    # openssh
    # libfido2

    # System information
    ncdu
    dfc
    htop
    btop
  ];

  # Enable essential programs
  programs = {
    vim = {
      enable = true;
      defaultEditor = true;
    };
    fish.enable = true;
    git.enable = true;
    # Opens UDP ports 60000 ... 61000
    mosh.enable = true;
  };
  environment.variables.EDITOR = lib.mkForce "hx";

  # Set default shell
  environment.shells = with pkgs; [
    fish
    bash
  ];

  # Enable OpenSSH daemon
  services.openssh = {
    enable = true;
    # settings = {
    #   PasswordAuthentication = false;
    #   PermitRootLogin = "no";
    #   X11Forwarding = false;
    # };
    # openFirewall = true;
  };

  # Limit journald space
  # SystemMaxUse: absolute cap for persistent logs
  # SystemKeepFree: guarantees free disk space
  # SystemMaxFileSize: prevents large single files
  # MaxRetentionSec: time-based pruning
  # RuntimeMaxUse: cap for /run/log/journal
  services.journald.settings.Journal = {
    SystemMaxUse = "1G";
    SystemKeepFree = "500M";
    SystemMaxFileSize = "100M";
    MaxRetentionSec = "1month";
    RuntimeMaxUse = "200M";
  };

  # Limit logs space
  services.logrotate = {
    enable = true;
    settings = {
      "/var/log/*.log" = {
        rotate = 7;
        daily = true;
        compress = true;
        missingok = true;
        notifempty = true;
      };
    };
  };
}

{ pkgs, lib, mot, ... }:

{
  # Enable networking
  networking.networkmanager.enable = true;
  users.users.silvus.extraGroups = [ "networkmanager" ];

  # System packages — core userland tools and desktop utilities
  environment.systemPackages = with pkgs; [
    nfs-utils
    wireguard-tools
    borgbackup

    # Core user applications
    firefox # Web browser
    firefox-devedition
    chromium

    wezterm # Terminal emulator
    # rxvt-unicode         # Terminal emulator
    # ghostty # Terminal emulator

    thunar # File manager
    thunar-volman
    thunar-archive-plugin
    thunar-media-tags-plugin
    gvfs
    xfconf

    # Media and sound
    mpv # Media player
    unstable.yt-dlp # Media downloader
    unstable.deno # JS runtime required by yt-dlp
    # Music downloader, pinned to ytmusicapi 1.12.1 (newer versions return no results)
    # https://github.com/spotDL/spotify-downloader/issues/2779
    (unstable.spotdl.override {
      python3Packages =
        (unstable.python3.override {
          packageOverrides = pyfinal: pyprev: {
            ytmusicapi = pyprev.ytmusicapi.overridePythonAttrs (old: rec {
              version = "1.12.1";
              src = old.src.override {
                tag = version;
                hash = "sha256-9K61PJz+edCdLv8HiuASV4Bn3Tpw4JsCbIQNn24LjSU=";
              };
            });
          };
        }).pkgs;
    })
    alsa-utils # Sound utility
    pulseaudio # Sound server
    pavucontrol # Volume mixer GUI
    playerctl # MPRIS control interface
    # moc # Music player
    mot.packages.${pkgs.stdenv.hostPlatform.system}.default # music on terminal
    # termusic             # Music player
    # monolith # Website archiver
    eom # Image viewer

    # System utilities
    bc # Calculator
    rink # Calculator
    xdg-utils # Desktop integration
    gparted # Partition manager
    # gnome-disk-utility # Disk management
    file-roller # Archive manager
    # dconf-editor         # GTK configuration editor
    libnotify # Notifications
    # ksnip                  # Screenshots https://github.com/ksnip/ksnip/issues/1177
    lxqt.screengrab # Screenshots
    lxappearance # GTK theme switcher GUI
    keepassxc # Password manager
    usbutils # Provide lsusb

    # Code
    # emacs-gtk
    vscodium # Editor
    zed-editor
  ];

  # Make zed dynamically-linked Linux binary works
  programs.nix-ld.enable = true;

  # Mount, trash, and other functionalities
  services.gvfs.enable = true;
  # Thumbnail support for images
  services.tumbler.enable = true;

  # Reduce systemd timeout
  systemd.settings.Manager = {
    DefaultTimeoutStartSec = "10s";
    DefaultTimeoutStopSec = "10s";
  };
  systemd.user.settings.Manager = {
    DefaultTimeoutStartSec = "10s";
    DefaultTimeoutStopSec = "10s";
  };

  # Disable NetworkManager from starting at boot
  systemd.services.NetworkManager-wait-online.enable = false;

  # Copy /etc/hosts file instead of symlinking it
  # The goal is to edit the host file without rebuild
  # The file will still be cleared on each rebuild, use networking.hosts for persistent data
  environment.etc.hosts.mode = "0744";
  # Ensure hosts file has priority in DNS resolution
  system.nssDatabases.hosts = lib.mkForce [
    "mymachines"
    "files"
    "myhostname"
    "dns"
  ];

  # Audio
  # security.rtkit.enable = true;
  services.pipewire = {
    enable = true;
    alsa.enable = true;
    # alsa.support32Bit = true;
    pulse.enable = true;
    # Disable beep/bell
    # https://discourse.nixos.org/t/alert-sound-randomly-played-after-24-05-upgrade/46367
    extraConfig = {
      pipewire."99-silent-bell.conf" = {
        "context.properties" = {
          "module.x11.bell" = false;
        };
      };
    };
  };

  # Desktop support
  programs.dconf.enable = true;
  # services.udisks2.enable = true;

  # Bluetooth
  # hardware.bluetooth.enable = true;
  # services.blueman.enable = true;

  # Enable libinput for touchpad and input device support
  services.libinput.enable = true;

  # Hardware acceleration
  hardware.graphics.enable = true;

  # Enable D-Bus
  services.dbus.enable = true;

  # Fonts
  # https://nixos.wiki/wiki/Fonts
  fonts = {
    packages =
      with pkgs;
      [
        dejavu_fonts
        libertinus # For Typst
        # source-serif # For Typst
        noto-fonts
        noto-fonts-color-emoji
        # font-awesome
        terminus_font_ttf # For terminals
      ]
      ++ (with pkgs.nerd-fonts; [
        hack
        dejavu-sans-mono
        # inconsolata
        # jetbrains-mono
        # liberation
      ]);

    fontconfig.defaultFonts = {
      serif = [ "DejaVu Serif" ];
      sansSerif = [ "DejaVu Sans" ];
      monospace = [ "DejaVu Sans Mono" ];
      emoji = [ "Noto Color Emoji" ];
    };
  };

  # Yubikey
  hardware.gpgSmartcards.enable = true;
  services.pcscd.enable = true;
  services.udev.packages = [ pkgs.libfido2 ];
  # programs.ssh.startAgent = true;
}

# Niri + Noctalia, can be installed next to desktop_awesome.nix (pick the session in LightDM)
# Configs are in appdesktop/.config/{niri,noctalia}
{ pkgs, ... }:

{
  programs.niri = {
    enable = true;
    useNautilus = false; # GTK file chooser
  };

  # Bar, launcher, notifications, wallpaper
  programs.noctalia = {
    enable = true;
    systemd = {
      enable = true;
      # Not graphical-session.target, also reached by awesome
      target = "niri.service";
    };
  };

  # Only here: outside NixOS, the agent installed by nix can't check passwords
  environment.etc."xdg/noctalia/nixos.toml".text = ''
    [shell]
    polkit_agent = true
  '';

  environment.systemPackages = with pkgs; [
    xwayland-satellite # X11 programs, started by niri when needed
    swaylock # Screen locker (bin/lock-screen)
    wl-clipboard # Clipboard (bin/copy)
    wtype # Type text
    wev # xev for Wayland
    jq # niri config
    adwaita-icon-theme # Cursor and icons
  ];

  # On Wayland, GTK reads these and not gtk-3.0/settings.ini: without them the default
  # is "Adwaita Sans 11" and everything is bigger than in awesome (same values as settings.ini).
  # User-set values (dconf write) still take precedence
  programs.dconf.profiles.user.databases = [
    {
      settings."org/gnome/desktop/interface" = {
        font-name = "DejaVu Sans 10";
        document-font-name = "DejaVu Sans 10";
        color-scheme = "prefer-dark";
      };
    }
  ];

  # Let swaylock check the password
  security.pam.services.swaylock = { };

  # Battery and power profile widgets
  services.upower.enable = true;

  # LightDM also starts Wayland sessions
  services.xserver.enable = true;
  services.xserver.displayManager.lightdm.enable = true;

  security.polkit.enable = true;

  # Enabled by gnome-keyring (from the niri module), would replace the ssh agent
  services.gnome.gcr-ssh-agent.enable = false;
}

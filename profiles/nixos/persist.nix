# https://github.com/nix-community/impermanence#module-usage
{
  environment.persistence."/nix/persist" = {
    hideMounts = true;
    directories = [
      "/etc/NetworkManager/system-connections"
      "/etc/mullvad-vpn"
      "/var/cache/man"
      "/var/cache/mullvad-vpn"
      "/var/cache/tuigreet"
      "/var/lib/OpenRGB"
      "/var/lib/alsa"
      "/var/lib/docker"
      "/var/lib/lastlog"
      "/var/lib/logrotate"
      "/var/lib/nixos" # contains important state: https://github.com/nix-community/impermanence/issues/178
      "/var/lib/systemd"
      "/var/lib/tailscale"
      "/var/log"
    ];
    files = [
      # machine-id is used by systemd for the journal, if you don't persist this
      # file you won't be able to easily use journalctl to look at journals for
      # previous boots.
      "/etc/machine-id"
    ];
    users.will = {
      directories = [
        ".cache/dconf"
        ".cache/fish"
        ".cache/fontconfig"
        ".cache/gstreamer-1.0"
        ".cache/gtk-4.0"
        ".cache/mesa_shader_cache"
        ".cache/mozilla"
        ".cache/nix"
        ".cache/nvim"
        ".cache/org-persist"
        ".cache/radv_builtin_shaders"
        ".cache/spotify"
        ".cache/tealdeer"
        ".cache/thumbnails"
        ".cargo"
        ".config/Mullvad VPN"
        ".config/OpenRGB"
        ".config/Signal"
        ".config/Slack"
        ".config/WowUpCf"
        ".config/claude"
        ".config/dconf"
        ".config/duckstation"
        ".config/emacs.default/.cache"
        ".config/emacs.default/backups"
        ".config/emacs.default/eln-cache"
        ".config/emacs.default/transient"
        ".config/emacs.default/tree-sitter"
        ".config/emacs.default/var"
        ".config/enchant"
        ".config/ente"
        ".config/fish"
        ".config/glab-cli"
        ".config/libreoffice"
        ".config/obs-studio"
        ".config/pulse"
        ".config/qmk"
        ".config/spotify"
        ".config/syncthing"
        ".config/trader"
        ".config/transmission"
        ".config/vlc"
        ".local/share/Steam" # game installs, proton prefixes, shader caches
        ".local/share/direnv"
        ".local/share/fish"
        ".local/share/hyprland"
        ".local/share/keyrings"
        ".local/share/metric-dashboards"
        ".local/share/nautilus"
        ".local/share/nix"
        ".local/share/nvim"
        ".local/share/viewer"
        ".local/share/zoxide"
        ".local/state/lazygit"
        ".local/state/nix"
        ".local/state/nix-output-monitor"
        ".local/state/nvim"
        ".local/state/wireplumber"
        ".local/state/yazi"
        ".mozilla" # firefox
        ".steam" # steam symlinks + registry.vdf
        "code"
        "downloads"
        "images"
        "sync"
        "videos"
        {
          directory = ".aws";
          mode = "0700";
        }
        {
          directory = ".codex";
          mode = "0700";
        }
        {
          directory = ".gnupg";
          mode = "0700";
        }
        {
          directory = ".pki";
          mode = "0700";
        }
        {
          directory = ".secrets";
          mode = "0700";
        }
        {
          directory = ".ssh";
          mode = "0700";
        }
        {
          directory = ".cache/rbw";
          mode = "0700";
        }
        {
          directory = ".config/ForeverProfiteer";
          mode = "0700";
        }
        {
          directory = ".config/rbw";
          mode = "0700";
        }
        {
          # pairing certs and web UI login
          directory = ".config/sunshine";
          mode = "0700";
        }
        {
          directory = ".local/share/rbw";
          mode = "0700";
        }
      ];
      files = [
        ".bash_history"
        ".cache/tofi-drun"
        ".config/emacs.default/.org-id-locations" # org-roam
        ".config/emacs.default/bookmarks"
        ".config/emacs.default/history"
        ".config/emacs.default/org-roam.db"
        ".config/emacs.default/projects"
        ".config/emacs.default/recentf"
        ".config/ncpamixer.conf"
        ".local/state/tofi-drun-history"
      ];
    };
  };

  # logrotate renames over its state file, which fails on a bind-mounted file
  services.logrotate.extraArgs = [
    "--state"
    "/var/lib/logrotate/status"
  ];
}

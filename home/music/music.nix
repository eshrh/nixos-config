{
  config,
  pkgs,
  ...
}: let
  inori = pkgs.rustPlatform.buildRustPackage {
    pname = "inori";
    version = "0.4.1";

    src = pkgs.fetchCrate {
      pname = "inori";
      version = "0.4.1";
      hash = "sha256-tjzY3dIMM986yZU8tRmxWhDxDiT1YQldAtx8wKI+8hM=";
    };

    cargoHash = "sha256-aiSSDThNRZgSE5B36B+LsIbQdA/hoY86vTXkkZuG16I=";

    meta = pkgs.inori.meta;
  };
in {
  home.packages = [
    pkgs.mpc
    pkgs.playerctl
  ];
  programs.inori = {
    enable = true;
    package = inori;
    settings = {
      dvorak_keybindings = true;
      seek_seconds = 3;
      nucleo_prefer_prefix = false;
      keybindings = {
        seek = "f";
        seek_backwards = "b";
      };
    };
  };
  services.mpd = {
    enable = true;
    dataDir = "${config.xdg.configHome}/mpd";
    dbFile = "${config.xdg.configHome}/mpd/database";
    musicDirectory = "${config.home.homeDirectory}/muse";
    playlistDirectory = "${config.home.homeDirectory}/muse/playlists";
    network = {
      listenAddress = "127.0.0.1";
      port = 6600;
      startWhenNeeded = true;
    };
    extraConfig = ''
      audio_output {
          type      "httpd"
          name      "net_music"
          encoder   "vorbis"
          port      "8000"
          bitrate   "128"
          format    "44100:16:1"
          always_on "no"
          tags      "yes"
      }
      audio_output {
          type      "pulse"
          name      "pulse audio"
      }
      audio_output {
          type      "fifo"
          name      "my_fifo"
          path      "/tmp/mpd.fifo"
          format    "44100:16:2"
      }
    '';
  };
  programs.beets = {
    enable = true;
    mpdIntegration.port = 6600;
    settings = {
      plugins = ["edit" "musicbrainz" "fetchart"];
      import.copy = true;
      directory = "${config.home.homeDirectory}/muse";
      library = "${config.xdg.configHome}/mpd/BEETSdb";
    };
  };
  services.mpd-mpris.enable = true;
}

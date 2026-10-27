{pkgs, ...}: {
  imports = [
    ./caps_to_esc.nix
    ./fonts/fonts.nix
    ./ibus.nix
    ./mullvad.nix
    ./nonfree.nix
    ./steam.nix
  ];

  nixpkgs.overlays = [
    (final: prev: {
      # pywal16's combined wrapper argument breaks with structured attributes.
      pywal16 = prev.pywal16.overrideAttrs (old: {
        makeWrapperArgs = prev.lib.concatMap (prev.lib.splitString " ") old.makeWrapperArgs;
      });
    })
  ];

  services.xserver = {
    enable = true;
    windowManager.xmonad.enable = true;
    desktopManager.wallpaper.mode = "fill";
  };

  users.users.esrh.extraGroups = ["audio" "video" "cdrom" "dialout"];

  programs.gnupg.agent = {
    enable = true;
    pinentryPackage = pkgs.pinentry-gnome3;
  };

  services.hardware.bolt.enable = true;

  security.rtkit.enable = true;
  services.pipewire = {
    enable = true;
    alsa.enable = true;
    alsa.support32Bit = true;
    audio.enable = true;
    pulse.enable = true;
  };

  hardware.keyboard.qmk.enable = true;
}
